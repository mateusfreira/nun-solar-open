//! One poller per multi-switch. The buttons of a switch are separate NunSolar
//! devices that share one Tuya device: polling it once per button would cost
//! one cloud call each (six buttons = six calls every poll), or open several
//! connections to a device that accepts one. The hub polls the switch once and
//! gives every button its own `switch_state`.

use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, Weak};
use std::time::Duration;

use nunsolar_collector_common::{now_ms, send, Device, Reading, Sink};
use serde_json::Value;
use tokio::sync::Notify;
use tokio::task::JoinHandle;

use crate::collector::{OnStatus, TuyaCollector};
use crate::DpStatus;

/// Builds the poller of a switch from one of its button rows: every status
/// goes to the listener, and the poller restarts when the `Notify` fires.
/// Err is the reason the switch cannot be polled.
pub type PollerFactory = Arc<dyn Fn(&Device, OnStatus, Arc<Notify>) -> Result<TuyaCollector, String> + Send + Sync>;

struct Member {
    /// Which `join` this is: a restarted button joins before its old task has left.
    token: u64,
    switch_code: String,
    sink: Sink,
    warned: bool,
}

struct Group {
    /// How the switch is reached: the poller is rebuilt when a button says otherwise.
    signature: String,
    members: HashMap<String, Member>,
    /// What the switch last reported: which report it was (counted), when, and the status.
    last: Option<(u64, i64, Vec<DpStatus>)>,
    /// Device id → the last report it was given: a restarted button is not given the same one twice.
    delivered: HashMap<String, u64>,
    restart: Arc<Notify>,
    task: JoinHandle<()>,
}

#[derive(Default)]
pub struct SwitchHub {
    groups: Mutex<HashMap<String, Group>>,
    tokens: AtomicU64,
}

/// What a button holds while it is read: dropping it leaves the hub.
pub struct Membership {
    hub: Arc<SwitchHub>,
    tuya_id: String,
    device_id: String,
    token: u64,
}

impl Drop for Membership {
    fn drop(&mut self) {
        self.hub.leave(&self.tuya_id, &self.device_id, self.token);
    }
}

fn signature(d: &Device) -> String {
    ["type", "ip", "port", "localKey", "protocolVersion"].iter().map(|k| d.connection_info.get(*k).map(Value::to_string).unwrap_or_default()).collect::<Vec<_>>().join("|")
}

/// Poller restarts back off like the collector manager: 30 s → 10 min.
const FIRST_BACKOFF: Duration = Duration::from_secs(30);
const MAX_BACKOFF: Duration = Duration::from_secs(600);

async fn run_poller(first: TuyaCollector, device: Device, build: PollerFactory, on_status: OnStatus, restart: Arc<Notify>) {
    // The poller stores nothing itself; the channel only has to stay open.
    let (sink, _keep_open) = tokio::sync::mpsc::unbounded_channel();
    let mut next = Some(first);
    let mut backoff = FIRST_BACKOFF;
    loop {
        let poller = match next.take().map(Ok).unwrap_or_else(|| build(&device, on_status.clone(), restart.clone())) {
            Ok(p) => Some(p),
            Err(reason) => {
                tracing::warn!(device = %device.id, "Tuya multi-switch cannot be polled: {reason}; retrying in {backoff:?}");
                None
            }
        };
        if let Some(p) = poller {
            if let Err(e) = p.run(sink.clone()).await {
                tracing::warn!(device = %device.id, "Tuya multi-switch poller stopped: {e:#}; restarting in {backoff:?}");
            }
        }
        tokio::time::sleep(backoff).await;
        backoff = (backoff * 2).min(MAX_BACKOFF);
    }
}

impl SwitchHub {
    pub fn new() -> Arc<SwitchHub> {
        Arc::new(SwitchHub::default())
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, HashMap<String, Group>> {
        self.groups.lock().unwrap_or_else(|p| p.into_inner())
    }

    fn listener(self: &Arc<Self>, tuya_id: &str) -> OnStatus {
        let hub: Weak<SwitchHub> = Arc::downgrade(self);
        let tuya_id = tuya_id.to_string();
        Arc::new(move |status: &[DpStatus]| {
            if let Some(hub) = hub.upgrade() {
                hub.fan_out(&tuya_id, status);
            }
        })
    }

    /// Starts reading this button. Err (the reason) when its switch cannot be polled.
    /// Must be called inside a Tokio runtime: the first button starts the poller.
    pub fn join(self: &Arc<Self>, device: &Device, switch_code: &str, sink: Sink, build: &PollerFactory) -> Result<Membership, String> {
        let tuya_id = device.conn_str("deviceId").filter(|s| !s.is_empty()).ok_or("This Tuya device has no device id.")?.to_string();
        let sig = signature(device);
        let mut groups = self.lock();
        if groups.get(&tuya_id).map_or(true, |g| g.signature != sig) {
            let restart = Arc::new(Notify::new());
            let on_status = self.listener(&tuya_id);
            // Built before anything changes: a switch that cannot be polled leaves the hub as it was.
            let first = build(device, on_status.clone(), restart.clone())?;
            let task = tokio::spawn(run_poller(first, device.clone(), build.clone(), on_status, restart.clone()));
            match groups.get_mut(&tuya_id) {
                Some(g) => {
                    g.task.abort();
                    g.task = task;
                    g.signature = sig;
                    g.restart = restart;
                }
                None => {
                    groups.insert(tuya_id.clone(), Group { signature: sig, members: HashMap::new(), last: None, delivered: HashMap::new(), restart, task });
                }
            }
        }
        let token = self.tokens.fetch_add(1, Ordering::Relaxed) + 1;
        let g = groups.get_mut(&tuya_id).expect("group exists");
        let mut member = Member { token, switch_code: switch_code.to_string(), sink, warned: false };
        // A button added later gets what the switch last said at once, without another poll.
        if let Some((report, ts, status)) = g.last.clone() {
            deliver(&device.id, &mut member, report, ts, &status, &mut g.delivered);
        }
        g.members.insert(device.id.clone(), member);
        Ok(Membership { hub: self.clone(), tuya_id, device_id: device.id.clone(), token })
    }

    fn leave(&self, tuya_id: &str, device_id: &str, token: u64) {
        let mut groups = self.lock();
        let Some(g) = groups.get_mut(tuya_id) else { return };
        if g.members.get(device_id).map_or(false, |m| m.token == token) {
            g.members.remove(device_id);
        }
        if g.members.is_empty() {
            g.task.abort();
            groups.remove(tuya_id);
        }
    }

    fn fan_out(&self, tuya_id: &str, status: &[DpStatus]) {
        let mut groups = self.lock();
        let Some(g) = groups.get_mut(tuya_id) else { return };
        let ts = now_ms();
        let report = g.last.as_ref().map_or(1, |(n, _, _)| n + 1);
        g.last = Some((report, ts, status.to_vec()));
        for (id, m) in g.members.iter_mut() {
            deliver(id, m, report, ts, status, &mut g.delivered);
        }
    }

    /// How many buttons share the poller of this Tuya device (0 when it is not polled).
    pub fn size(&self, tuya_id: &str) -> usize {
        self.lock().get(tuya_id).map_or(0, |g| g.members.len())
    }

    /// Is this NunSolar device read through the shared poller of its switch?
    pub fn has(&self, device: &Device) -> bool {
        let tuya_id = device.conn_str("deviceId").unwrap_or("");
        self.lock().get(tuya_id).map_or(false, |g| g.members.contains_key(&device.id))
    }

    /// The rows of this switch changed (rediscovery found a new address): restart its poller.
    pub fn restart(&self, tuya_id: &str) {
        if let Some(g) = self.lock().get(tuya_id) {
            g.restart.notify_one();
        }
    }
}

fn deliver(device_id: &str, m: &mut Member, report: u64, ts: i64, status: &[DpStatus], delivered: &mut HashMap<String, u64>) {
    if delivered.get(device_id) == Some(&report) {
        return;
    }
    // A single-relay product may call its relay `switch`.
    let dp = status.iter().find(|s| s.code == m.switch_code).or_else(|| if m.switch_code == "switch_1" { status.iter().find(|s| s.code == "switch") } else { None });
    let Some(dp) = dp else {
        if !m.warned {
            m.warned = true;
            tracing::warn!(device = %device_id, button = %m.switch_code, "The Tuya switch does not report this button");
        }
        return;
    };
    let on = if dp.value == Value::Bool(true) { 1.0 } else { 0.0 };
    // A closed sink is a button being stopped: its task is about to leave.
    let _ = send(&m.sink, device_id, ts, vec![Reading::new("switch_state", on, Some(""))]);
    delivered.insert(device_id.to_string(), report);
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::TuyaClient;
    use futures_util::future::BoxFuture;
    use nunsolar_collector_common::ReadingBatch;
    use serde_json::json;
    use std::sync::atomic::AtomicU32;
    use tokio::sync::mpsc::{unbounded_channel, UnboundedReceiver};

    const HALF_HOUR: Duration = Duration::from_secs(30 * 60);

    struct Cloud {
        status: Option<Vec<DpStatus>>,
        calls: AtomicU32,
    }
    impl TuyaClient for Cloud {
        fn get_device_status<'a>(&'a self, _: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<DpStatus>>> {
            self.calls.fetch_add(1, Ordering::SeqCst);
            let r = self.status.clone().ok_or_else(|| anyhow::anyhow!("Tuya API error: function not support"));
            Box::pin(async move { r })
        }
        fn set_device_state<'a>(&'a self, _: &'a str, _: &'a [DpStatus]) -> BoxFuture<'a, anyhow::Result<()>> {
            Box::pin(async { Ok(()) })
        }
    }

    fn lab_lights() -> Vec<DpStatus> {
        let mut s = vec![DpStatus::new("countdown_1", json!(0)), DpStatus::new("child_lock", json!(false))];
        for n in 1..=6 {
            s.push(DpStatus::new(&format!("switch_1{n}"), json!(n == 2 || n == 6)));
        }
        s
    }

    fn button(n: u32) -> Device {
        serde_json::from_value(json!({
            "id": format!("lab-{n}"), "name": format!("Lab lights {n}"), "type": "tuya_switch", "enabled": true,
            "connectionInfo": {"type": "tuya_cloud", "deviceId": "eba09b", "switchCode": format!("switch_1{n}")},
        }))
        .unwrap()
    }

    /// A hub whose pollers are real cloud-mode collectors on a counted fake cloud.
    fn setup(status: Option<Vec<DpStatus>>) -> (Arc<SwitchHub>, Arc<Cloud>, PollerFactory, Arc<AtomicU32>) {
        let cloud = Arc::new(Cloud { status, calls: AtomicU32::new(0) });
        let built = Arc::new(AtomicU32::new(0));
        let (c, b) = (cloud.clone(), built.clone());
        let build: PollerFactory = Arc::new(move |d: &Device, on_status: OnStatus, restart: Arc<Notify>| {
            b.fetch_add(1, Ordering::SeqCst);
            Ok(TuyaCollector::new(&d.id, "eba09b", None, HALF_HOUR, c.clone(), None).with_cloud_mode().with_status_listener(on_status).with_restart(restart))
        });
        (SwitchHub::new(), cloud, build, built)
    }

    fn drain(rx: &mut UnboundedReceiver<ReadingBatch>) -> Vec<ReadingBatch> {
        let mut out = vec![];
        while let Ok(b) = rx.try_recv() {
            out.push(b);
        }
        out
    }

    fn code_of(d: &Device) -> String {
        d.conn_str("switchCode").unwrap().to_string()
    }

    #[tokio::test(start_paused = true)]
    async fn six_buttons_cost_one_cloud_call_per_poll_and_each_gets_its_own_state() {
        let (hub, cloud, build, built) = setup(Some(lab_lights()));
        let (tx, mut rx) = unbounded_channel();
        let members: Vec<Membership> = (1..=6).map(|n| hub.join(&button(n), &code_of(&button(n)), tx.clone(), &build).unwrap()).collect();
        tokio::time::sleep(Duration::from_secs(1)).await;

        assert_eq!(cloud.calls.load(Ordering::SeqCst), 1);
        assert_eq!(built.load(Ordering::SeqCst), 1);
        assert_eq!(hub.size("eba09b"), 6);
        let mut got = drain(&mut rx);
        got.sort_by(|a, b| a.device_id.cmp(&b.device_id));
        assert_eq!(got.len(), 6);
        for (i, b) in got.iter().enumerate() {
            let n = i + 1;
            assert_eq!(b.device_id, format!("lab-{n}"));
            // Only the button's own state: the countdowns and the child lock are not stored on every button.
            assert_eq!(b.readings, vec![Reading::new("switch_state", if n == 2 || n == 6 { 1.0 } else { 0.0 }, Some(""))]);
        }

        // Six hours: 0:00, 0:30 … 5:30 → 12 calls for the whole switch. One poller per button would be 72.
        tokio::time::sleep(Duration::from_secs(6 * 3600 - 2)).await;
        assert_eq!(cloud.calls.load(Ordering::SeqCst), 12);
        assert_eq!(drain(&mut rx).len(), 66);
        drop(members);
        assert_eq!(hub.size("eba09b"), 0);
    }

    #[tokio::test(start_paused = true)]
    async fn the_switch_is_polled_while_any_button_is_left_and_stops_with_the_last() {
        let (hub, cloud, build, _) = setup(Some(lab_lights()));
        let (tx, mut rx) = unbounded_channel();
        let a = hub.join(&button(1), "switch_11", tx.clone(), &build).unwrap();
        let b = hub.join(&button(2), "switch_12", tx.clone(), &build).unwrap();
        tokio::time::sleep(Duration::from_secs(1)).await;
        drop(a);
        drain(&mut rx);
        tokio::time::sleep(HALF_HOUR).await;
        assert_eq!(drain(&mut rx).iter().map(|b| b.device_id.as_str()).collect::<Vec<_>>(), ["lab-2"]);
        drop(b);
        assert_eq!(hub.size("eba09b"), 0);
        let before = cloud.calls.load(Ordering::SeqCst);
        tokio::time::sleep(HALF_HOUR * 2).await;
        assert_eq!(cloud.calls.load(Ordering::SeqCst), before);
    }

    #[tokio::test(start_paused = true)]
    async fn a_button_added_later_gets_the_last_status_at_once_and_never_twice() {
        let (hub, cloud, build, _) = setup(Some(lab_lights()));
        let (tx, mut rx) = unbounded_channel();
        let _first = hub.join(&button(1), "switch_11", tx.clone(), &build).unwrap();
        tokio::time::sleep(Duration::from_secs(1)).await;
        let first_at = drain(&mut rx)[0].timestamp;
        tokio::time::sleep(Duration::from_secs(600)).await;

        let late = hub.join(&button(6), "switch_16", tx.clone(), &build).unwrap();
        assert_eq!(cloud.calls.load(Ordering::SeqCst), 1);
        let got = drain(&mut rx);
        assert_eq!(got, vec![ReadingBatch { device_id: "lab-6".into(), timestamp: first_at, readings: vec![Reading::new("switch_state", 1.0, Some(""))] }]);

        // The manager restarting that button: the new task joins before the old one has left.
        let again = hub.join(&button(6), "switch_16", tx.clone(), &build).unwrap();
        drop(late);
        assert!(hub.has(&button(6)), "the old task leaving does not remove the new one");
        assert!(drain(&mut rx).is_empty(), "the same reading is not stored again");
        assert_eq!(cloud.calls.load(Ordering::SeqCst), 1);
        drop(again);
        assert!(!hub.has(&button(6)));
    }

    #[tokio::test(start_paused = true)]
    async fn a_failing_cloud_is_still_asked_once_per_poll_for_the_whole_switch() {
        let (hub, cloud, build, _) = setup(None);
        let (tx, mut rx) = unbounded_channel();
        let _members: Vec<Membership> = (1..=6).map(|n| hub.join(&button(n), &code_of(&button(n)), tx.clone(), &build).unwrap()).collect();
        tokio::time::sleep(Duration::from_secs(6 * 3600 - 1)).await;
        assert_eq!(cloud.calls.load(Ordering::SeqCst), 12);
        assert!(drain(&mut rx).is_empty());
    }

    #[tokio::test(start_paused = true)]
    async fn a_button_the_switch_does_not_report_gets_no_reading_and_an_old_row_is_the_first_button() {
        let two = vec![DpStatus::new("switch", json!(true)), DpStatus::new("switch_2", json!(false))];
        let (hub, cloud, build, _) = setup(Some(two));
        let (tx, mut rx) = unbounded_channel();
        // A row stored before its switch had other buttons has no code of its own: it is button `switch_1`.
        let mut plain = button(1);
        plain.connection_info.as_object_mut().unwrap().remove("switchCode");
        let _a = hub.join(&plain, "switch_1", tx.clone(), &build).unwrap();
        let _b = hub.join(&button(2), "switch_2", tx.clone(), &build).unwrap();
        let _c = hub.join(&button(3), "switch_3", tx.clone(), &build).unwrap();
        tokio::time::sleep(Duration::from_secs(1)).await;
        assert_eq!(cloud.calls.load(Ordering::SeqCst), 1);
        let mut got: Vec<(String, f64)> = drain(&mut rx).into_iter().map(|b| (b.device_id, b.readings[0].value)).collect();
        got.sort_by(|a, b| a.0.cmp(&b.0));
        assert_eq!(got, [("lab-1".to_string(), 1.0), ("lab-2".to_string(), 0.0)]);
    }

    #[tokio::test(start_paused = true)]
    async fn the_poller_is_rebuilt_when_the_way_the_switch_is_reached_changes() {
        let (hub, _cloud, build, built) = setup(Some(lab_lights()));
        let (tx, _rx) = unbounded_channel();
        let _a = hub.join(&button(1), "switch_11", tx.clone(), &build).unwrap();
        let _b = hub.join(&button(2), "switch_12", tx.clone(), &build).unwrap();
        assert_eq!(built.load(Ordering::SeqCst), 1);
        // Button 1 is edited to be read on the local network.
        let mut local = button(1);
        local.connection_info["type"] = json!("tuya_local");
        local.connection_info["ip"] = json!("192.168.86.40");
        let _a2 = hub.join(&local, "switch_11", tx.clone(), &build).unwrap();
        assert_eq!(built.load(Ordering::SeqCst), 2);
        assert_eq!(hub.size("eba09b"), 2);
    }

    #[tokio::test]
    async fn says_why_when_the_switch_cannot_be_polled() {
        let hub = SwitchHub::new();
        let build: PollerFactory = Arc::new(|_, _, _| Err("The Tuya cloud keys are not configured.".to_string()));
        let (tx, _rx) = unbounded_channel();
        let e = hub.join(&button(1), "switch_11", tx, &build).err().unwrap();
        assert_eq!(e, "The Tuya cloud keys are not configured.");
        assert_eq!(hub.size("eba09b"), 0);
    }
}

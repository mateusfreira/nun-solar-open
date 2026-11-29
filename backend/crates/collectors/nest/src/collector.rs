//! Nest camera collector: Pub/Sub events become `camera_motion` /
//! `camera_person` / `camera_chime` / `camera_sound` readings (1, reset to 0
//! after `event_reset`, repeated events extend the window), and a periodic
//! SDM Connectivity poll feeds `camera_online`.

use std::collections::HashMap;
use std::sync::Arc;
use std::time::Duration;

use nunsolar_collector_common::{now_ms, r, send, Sink};
use serde_json::Value;
use tokio::sync::mpsc;
use tokio::time::Instant;

use crate::event_map::{metric_for, CAMERA_ONLINE};
use crate::pubsub::{EventSource, SdmEventPayload};
use crate::sdm::DeviceGetter;

#[derive(Debug, Clone)]
pub struct Config {
    pub poll_interval: Duration,
    pub event_reset: Duration,
}

impl Default for Config {
    fn default() -> Self {
        Config { poll_interval: Duration::from_secs(300), event_reset: Duration::from_secs(60) }
    }
}

/// Called for every event of this camera (also ClipPreview-only payloads), for the activity log / media.
pub type OnCameraEvent = Arc<dyn Fn(&SdmEventPayload) + Send + Sync>;

struct State {
    device_id: String,
    sdm_name: String,
    sink: Sink,
    source: Arc<dyn EventSource>,
    resets: HashMap<String, Instant>,
}

impl Drop for State {
    fn drop(&mut self) {
        self.source.unregister(&self.sdm_name);
        for m in self.resets.keys() {
            let _ = send(&self.sink, &self.device_id, now_ms(), vec![r(m, 0.0, "bool")]);
        }
    }
}

/// `camera_online` from the Connectivity trait (online when the trait is absent).
pub fn online_of(device: &Value) -> bool {
    device
        .get("traits")
        .and_then(|t| t.get("sdm.devices.traits.Connectivity"))
        .and_then(|c| c.get("status"))
        .and_then(Value::as_str)
        .map_or(true, |s| s == "ONLINE")
}

async fn sleep_opt(at: Option<Instant>) {
    match at {
        Some(t) => tokio::time::sleep_until(t).await,
        None => std::future::pending().await,
    }
}

/// Runs until aborted.
pub async fn run(
    device_id: String,
    sdm_name: String,
    cfg: Config,
    source: Arc<dyn EventSource>,
    sdm: Arc<dyn DeviceGetter>,
    sink: Sink,
    on_event: Option<OnCameraEvent>,
) -> anyhow::Result<()> {
    let (tx, mut rx) = mpsc::unbounded_channel::<SdmEventPayload>();
    source.register(&sdm_name, Arc::new(move |p| {
        let _ = tx.send(p);
    }));
    let mut st = State { device_id, sdm_name, sink, source, resets: HashMap::new() };
    let mut poll = tokio::time::interval(cfg.poll_interval);
    loop {
        let next_reset = st.resets.values().min().copied();
        tokio::select! {
            Some(payload) = rx.recv() => {
                let mut readings = vec![];
                if let Some(events) = payload.get("resourceUpdate").and_then(|u| u.get("events")).and_then(Value::as_object) {
                    for name in events.keys() {
                        if let Some(m) = metric_for(name) {
                            readings.push(r(m, 1.0, "bool"));
                            st.resets.insert(m.to_string(), Instant::now() + cfg.event_reset);
                        }
                    }
                }
                send(&st.sink, &st.device_id, now_ms(), readings)?;
                if let Some(cb) = &on_event {
                    cb(&payload);
                }
            }
            _ = sleep_opt(next_reset) => {
                let now = Instant::now();
                let due: Vec<String> = st.resets.iter().filter(|(_, t)| **t <= now).map(|(m, _)| m.clone()).collect();
                for m in due {
                    st.resets.remove(&m);
                    send(&st.sink, &st.device_id, now_ms(), vec![r(&m, 0.0, "bool")])?;
                }
            }
            _ = poll.tick() => {
                match sdm.get_device(&st.sdm_name).await {
                    Ok(d) => send(&st.sink, &st.device_id, now_ms(), vec![r(CAMERA_ONLINE, if online_of(&d) { 1.0 } else { 0.0 }, "bool")])?,
                    Err(e) => tracing::warn!(device = %st.device_id, "Nest camera online poll failed: {e:#}"),
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use futures_util::future::BoxFuture;
    use nunsolar_core::ReadingBatch;
    use serde_json::json;
    use std::sync::Mutex;

    #[derive(Default)]
    struct FakeSource {
        handlers: Mutex<HashMap<String, crate::pubsub::SdmEventHandler>>,
    }
    impl EventSource for FakeSource {
        fn register(&self, n: &str, h: crate::pubsub::SdmEventHandler) {
            self.handlers.lock().unwrap().insert(n.into(), h);
        }
        fn unregister(&self, n: &str) {
            self.handlers.lock().unwrap().remove(n);
        }
    }
    impl FakeSource {
        fn fire(&self, p: Value) {
            let h = self.handlers.lock().unwrap().get("enterprises/p/devices/d1").cloned().unwrap();
            h(p);
        }
    }
    struct FakeSdm;
    impl DeviceGetter for FakeSdm {
        fn get_device<'a>(&'a self, _n: &'a str) -> BoxFuture<'a, anyhow::Result<Value>> {
            Box::pin(async {
                Ok(json!({"name":"enterprises/p/devices/d1","type":"sdm.devices.types.CAMERA","traits":{"sdm.devices.traits.Connectivity":{"status":"ONLINE"}}}))
            })
        }
    }

    fn person() -> Value {
        json!({"eventId":"ev-1","timestamp":"2026-01-01T00:00:00Z","resourceUpdate":{"name":"enterprises/p/devices/d1",
            "events":{"sdm.devices.events.CameraPerson.Person":{"eventSessionId":"s1","eventId":"img-1"}}}})
    }

    struct H {
        src: Arc<FakeSource>,
        rx: mpsc::UnboundedReceiver<ReadingBatch>,
        all: Vec<ReadingBatch>,
        task: tokio::task::JoinHandle<anyhow::Result<()>>,
        seen: Arc<Mutex<Vec<Value>>>,
    }
    impl H {
        fn values(&mut self, m: &str) -> Vec<f64> {
            while let Ok(b) = self.rx.try_recv() {
                self.all.push(b);
            }
            self.all.iter().flat_map(|b| b.readings.iter().filter(|r| r.metric_name == m).map(|r| r.value)).collect()
        }
    }
    fn start() -> H {
        let src = Arc::new(FakeSource::default());
        let (tx, rx) = mpsc::unbounded_channel();
        let seen: Arc<Mutex<Vec<Value>>> = Arc::default();
        let s2 = seen.clone();
        let task = tokio::spawn(run(
            "cam-1".into(),
            "enterprises/p/devices/d1".into(),
            Config::default(),
            src.clone(),
            Arc::new(FakeSdm),
            tx,
            Some(Arc::new(move |p: &Value| s2.lock().unwrap().push(p.clone()))),
        ));
        H { src, rx, all: vec![], task, seen }
    }
    async fn tick(ms: u64) {
        tokio::time::sleep(Duration::from_millis(ms)).await;
    }

    #[tokio::test(start_paused = true)]
    async fn emits_1_on_a_person_event_and_auto_resets_to_0_after_the_window() {
        let mut h = start();
        tick(1).await;
        h.src.fire(person());
        tick(1).await;
        assert_eq!(h.values("camera_person"), vec![1.0]);
        tick(60_000).await;
        assert_eq!(h.values("camera_person"), vec![1.0, 0.0]);
        h.task.abort();
    }

    #[tokio::test(start_paused = true)]
    async fn extends_the_active_window_when_events_repeat() {
        let mut h = start();
        tick(1).await;
        h.src.fire(person());
        tick(30_000).await;
        h.src.fire(person());
        tick(30_000).await;
        assert_eq!(h.values("camera_person"), vec![1.0, 1.0], "no reset yet");
        tick(30_001).await;
        assert_eq!(h.values("camera_person"), vec![1.0, 1.0, 0.0]);
        h.task.abort();
    }

    #[tokio::test(start_paused = true)]
    async fn invokes_on_camera_event_even_for_unmapped_clip_only_events() {
        let h = start();
        tick(1).await;
        h.src.fire(json!({"eventId":"ev-2","timestamp":"2026-01-01T00:00:00Z","resourceUpdate":{"name":"enterprises/p/devices/d1",
            "events":{"sdm.devices.events.CameraClipPreview.ClipPreview":{"previewUrl":"https://x/clip"}}}}));
        tick(1).await;
        assert_eq!(h.seen.lock().unwrap().len(), 1);
        h.task.abort();
    }

    #[tokio::test(start_paused = true)]
    async fn clears_pending_resets_and_emits_0_on_stop() {
        let mut h = start();
        tick(1).await;
        h.src.fire(person());
        tick(1).await;
        h.task.abort();
        let _ = (&mut h.task).await;
        assert_eq!(h.values("camera_person"), vec![1.0, 0.0]);
        assert!(h.src.handlers.lock().unwrap().is_empty());
    }

    #[tokio::test(start_paused = true)]
    async fn polls_connectivity_into_camera_online() {
        let mut h = start();
        tick(1).await;
        assert_eq!(h.values("camera_online"), vec![1.0]);
        assert!(!online_of(&json!({"traits":{"sdm.devices.traits.Connectivity":{"status":"OFFLINE"}}})));
        assert!(online_of(&json!({"traits":{}})));
        h.task.abort();
    }
}

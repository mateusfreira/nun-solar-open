//! Event-driven collector for ONVIF cameras: pull-point notifications become
//! `camera_motion` / `camera_person` readings (1 while active, back to 0 on
//! the camera's own "off" notification or after `event_reset`), a liveness
//! poll feeds `camera_online`. A camera that stops answering is reconnected
//! with exponential backoff.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{now_ms, r, send, Sink};
use serde_json::{json, Value};
use tokio::sync::mpsc;
use tokio::task::JoinHandle;
use tokio::time::Instant;

use crate::client::OnvifClient;
use crate::event_map::{parse_onvif_event, Notification, CAMERA_ONLINE, CAMERA_PERSON};

pub const ONVIF_EVENT_TYPE: &str = "onvif.motion";
pub const ONVIF_PERSON_EVENT_TYPE: &str = "onvif.person";

/// The slice of a camera the collector depends on (tests use a fake).
pub trait OnvifDevice: Send + Sync {
    fn connect(&self) -> BoxFuture<'_, anyhow::Result<()>>;
    /// Cheap liveness probe.
    fn system_date_and_time(&self) -> BoxFuture<'_, anyhow::Result<()>>;
    /// Starts the pull-point loop; every notification arrives on the receiver.
    fn events(&self) -> mpsc::UnboundedReceiver<Notification>;
    /// Stops pulling and unsubscribes (best effort).
    fn off_events(&self) -> BoxFuture<'_, ()>;
}

pub type DeviceFactory = Arc<dyn Fn() -> Arc<dyn OnvifDevice> + Send + Sync>;

#[derive(Debug, Clone, PartialEq)]
pub struct CameraEvent {
    pub event_type: String,
    pub label: String,
    /// Epoch ms.
    pub timestamp: i64,
    pub metadata: Value,
}

pub type CameraEventSink = Arc<dyn Fn(CameraEvent) + Send + Sync>;

#[derive(Debug, Clone)]
pub struct Config {
    pub poll_interval: Duration,
    pub event_reset: Duration,
    pub event_debounce: Duration,
    pub reconnect_base: Duration,
    pub reconnect_max: Duration,
    pub connect_timeout: Duration,
}

impl Default for Config {
    fn default() -> Self {
        Config {
            poll_interval: Duration::from_secs(300),
            event_reset: Duration::from_secs(60),
            event_debounce: Duration::from_secs(30),
            reconnect_base: Duration::from_secs(5),
            reconnect_max: Duration::from_secs(300),
            connect_timeout: Duration::from_secs(10),
        }
    }
}

/// Collector state; dropping it (the collector aborted) turns active metrics
/// back to 0 and unsubscribes in the background, never waiting on the camera.
struct State {
    device_id: String,
    sink: Sink,
    resets: HashMap<String, Instant>,
    current: Option<Arc<dyn OnvifDevice>>,
}

impl State {
    fn emit(&self, metric: &str, value: f64) -> anyhow::Result<()> {
        send(&self.sink, &self.device_id, now_ms(), vec![r(metric, value, "bool")])
    }
}

impl Drop for State {
    fn drop(&mut self) {
        for m in self.resets.keys() {
            let _ = send(&self.sink, &self.device_id, now_ms(), vec![r(m, 0.0, "bool")]);
        }
        if let Some(dev) = self.current.take() {
            if let Ok(h) = tokio::runtime::Handle::try_current() {
                h.spawn(async move {
                    let _ = tokio::time::timeout(Duration::from_secs(5), dev.off_events()).await;
                });
            }
        }
    }
}

async fn connect(factory: &DeviceFactory, timeout: Duration) -> anyhow::Result<(Arc<dyn OnvifDevice>, mpsc::UnboundedReceiver<Notification>)> {
    let dev = factory();
    tokio::time::timeout(timeout, dev.connect()).await.map_err(|_| anyhow::anyhow!("ONVIF connect timed out after {} ms", timeout.as_millis()))??;
    let rx = dev.events();
    Ok((dev, rx))
}

async fn recv_opt(rx: &mut Option<mpsc::UnboundedReceiver<Notification>>) -> Option<Notification> {
    match rx {
        Some(r) => match r.recv().await {
            Some(n) => Some(n),
            None => {
                *rx = None;
                std::future::pending().await
            }
        },
        None => std::future::pending().await,
    }
}

async fn sleep_opt(at: Option<Instant>) {
    match at {
        Some(t) => tokio::time::sleep_until(t).await,
        None => std::future::pending().await,
    }
}

/// Runs until aborted. Fails only when the first connection fails (the manager retries).
pub async fn run(device_id: String, cfg: Config, factory: DeviceFactory, sink: Sink, on_event: Option<CameraEventSink>) -> anyhow::Result<()> {
    let (dev, rx) = connect(&factory, cfg.connect_timeout).await?;
    let mut st = State { device_id, sink, resets: HashMap::new(), current: Some(dev) };
    let mut rx = Some(rx);
    st.emit(CAMERA_ONLINE, 1.0)?;
    let mut last_event: HashMap<String, Instant> = HashMap::new();
    let mut poll = tokio::time::interval_at(Instant::now() + cfg.poll_interval, cfg.poll_interval);
    let mut reconnect_at: Option<Instant> = None;
    let mut attempt: u32 = 0;
    let schedule = |reconnect_at: &mut Option<Instant>, attempt: &mut u32| {
        if reconnect_at.is_none() {
            let delay = cfg.reconnect_base.saturating_mul(2u32.saturating_pow(*attempt)).min(cfg.reconnect_max);
            *attempt += 1;
            *reconnect_at = Some(Instant::now() + delay);
        }
    };

    loop {
        let next_reset = st.resets.values().min().copied();
        tokio::select! {
            Some(n) = recv_opt(&mut rx) => {
                let Some(p) = parse_onvif_event(&n.topic, &n.data) else { continue };
                if p.active {
                    st.emit(p.metric_name, 1.0)?;
                    st.resets.insert(p.metric_name.to_string(), Instant::now() + cfg.event_reset);
                    let due = last_event.get(p.metric_name).map_or(true, |t| t.elapsed() >= cfg.event_debounce);
                    if due {
                        last_event.insert(p.metric_name.to_string(), Instant::now());
                        if let Some(cb) = &on_event {
                            cb(CameraEvent {
                                event_type: if p.metric_name == CAMERA_PERSON { ONVIF_PERSON_EVENT_TYPE } else { ONVIF_EVENT_TYPE }.into(),
                                label: p.label.into(),
                                timestamp: n.time,
                                metadata: json!({"topic": n.topic}),
                            });
                        }
                    }
                } else if st.resets.remove(p.metric_name).is_some() {
                    st.emit(p.metric_name, 0.0)?;
                }
            }
            _ = sleep_opt(next_reset) => {
                let now = Instant::now();
                let due: Vec<String> = st.resets.iter().filter(|(_, t)| **t <= now).map(|(m, _)| m.clone()).collect();
                for m in due {
                    st.resets.remove(&m);
                    st.emit(&m, 0.0)?;
                }
            }
            _ = poll.tick() => {
                match st.current.clone() {
                    None => {
                        st.emit(CAMERA_ONLINE, 0.0)?;
                        schedule(&mut reconnect_at, &mut attempt);
                    }
                    Some(dev) => {
                        let ok = matches!(tokio::time::timeout(cfg.connect_timeout, dev.system_date_and_time()).await, Ok(Ok(())));
                        if ok {
                            st.emit(CAMERA_ONLINE, 1.0)?;
                        } else {
                            tracing::warn!(device = %st.device_id, "ONVIF camera not answering");
                            st.emit(CAMERA_ONLINE, 0.0)?;
                            schedule(&mut reconnect_at, &mut attempt);
                        }
                    }
                }
            }
            _ = sleep_opt(reconnect_at) => {
                reconnect_at = None;
                if let Some(old) = st.current.take() {
                    // PullMessages can block for up to a minute; never wait on it.
                    let _ = tokio::time::timeout(Duration::from_secs(5), old.off_events()).await;
                }
                rx = None;
                match connect(&factory, cfg.connect_timeout).await {
                    Ok((dev, new_rx)) => {
                        st.current = Some(dev);
                        rx = Some(new_rx);
                        attempt = 0;
                        st.emit(CAMERA_ONLINE, 1.0)?;
                        tracing::info!(device = %st.device_id, "ONVIF camera reconnected");
                    }
                    Err(e) => {
                        tracing::warn!(device = %st.device_id, "ONVIF reconnect failed: {e:#}");
                        schedule(&mut reconnect_at, &mut attempt);
                    }
                }
            }
        }
    }
}

/// The real camera: [`OnvifClient`] plus a pull-point loop task.
pub struct LiveCamera {
    client: Arc<OnvifClient>,
    pull: Mutex<Option<(JoinHandle<()>, Arc<Mutex<Option<String>>>)>>,
}

impl LiveCamera {
    pub fn new(client: OnvifClient) -> Self {
        LiveCamera { client: Arc::new(client), pull: Mutex::new(None) }
    }
}

impl OnvifDevice for LiveCamera {
    fn connect(&self) -> BoxFuture<'_, anyhow::Result<()>> {
        Box::pin(self.client.connect())
    }
    fn system_date_and_time(&self) -> BoxFuture<'_, anyhow::Result<()>> {
        Box::pin(async { self.client.system_date_and_time().await.map(|_| ()) })
    }
    fn events(&self) -> mpsc::UnboundedReceiver<Notification> {
        let (tx, rx) = mpsc::unbounded_channel();
        let client = self.client.clone();
        let sub: Arc<Mutex<Option<String>>> = Arc::new(Mutex::new(None));
        let sub2 = sub.clone();
        let h = tokio::spawn(async move {
            loop {
                let addr = match client.create_pull_point().await {
                    Ok(a) => a,
                    Err(e) => {
                        tracing::warn!(host = %client.conn.host, "ONVIF event subscription failed: {e:#}");
                        tokio::time::sleep(Duration::from_secs(30)).await;
                        continue;
                    }
                };
                *sub2.lock().unwrap() = Some(addr.clone());
                let mut renewed = Instant::now();
                loop {
                    if renewed.elapsed() > Duration::from_secs(60) {
                        if client.renew(&addr).await.is_err() {
                            break;
                        }
                        renewed = Instant::now();
                    }
                    match client.pull_messages(&addr).await {
                        Ok(list) => {
                            for n in list {
                                if tx.send(n).is_err() {
                                    return;
                                }
                            }
                        }
                        Err(e) => {
                            tracing::warn!(host = %client.conn.host, "ONVIF event pull failed: {e:#}");
                            break;
                        }
                    }
                }
                *sub2.lock().unwrap() = None;
                tokio::time::sleep(Duration::from_secs(5)).await;
            }
        });
        if let Some((old, _)) = self.pull.lock().unwrap().replace((h, sub)) {
            old.abort();
        }
        rx
    }
    fn off_events(&self) -> BoxFuture<'_, ()> {
        Box::pin(async move {
            let taken = self.pull.lock().unwrap().take();
            if let Some((h, sub)) = taken {
                h.abort();
                let addr = sub.lock().unwrap().clone();
                if let Some(a) = addr {
                    let _ = tokio::time::timeout(Duration::from_secs(5), self.client.unsubscribe(&a)).await;
                }
            }
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use nunsolar_core::ReadingBatch;
    use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

    #[derive(Default)]
    struct Fake {
        tx: Mutex<Option<mpsc::UnboundedSender<Notification>>>,
        off_calls: AtomicUsize,
        fail_connect: AtomicBool,
        fail_time: AtomicBool,
        hang_off: AtomicBool,
    }

    impl Fake {
        fn motion(&self, on: bool) {
            let n = Notification {
                topic: "tns1:RuleEngine/CellMotionDetector/Motion".into(),
                data: vec![("IsMotion".into(), if on { "true" } else { "false" }.into())],
                time: now_ms(),
            };
            self.tx.lock().unwrap().as_ref().unwrap().send(n).unwrap();
        }
    }

    impl OnvifDevice for Fake {
        fn connect(&self) -> BoxFuture<'_, anyhow::Result<()>> {
            Box::pin(async move {
                if self.fail_connect.load(Ordering::SeqCst) {
                    anyhow::bail!("ECONNREFUSED")
                }
                Ok(())
            })
        }
        fn system_date_and_time(&self) -> BoxFuture<'_, anyhow::Result<()>> {
            Box::pin(async move {
                if self.fail_time.load(Ordering::SeqCst) {
                    anyhow::bail!("timeout")
                }
                Ok(())
            })
        }
        fn events(&self) -> mpsc::UnboundedReceiver<Notification> {
            let (tx, rx) = mpsc::unbounded_channel();
            *self.tx.lock().unwrap() = Some(tx);
            rx
        }
        fn off_events(&self) -> BoxFuture<'_, ()> {
            Box::pin(async move {
                self.off_calls.fetch_add(1, Ordering::SeqCst);
                if self.hang_off.load(Ordering::SeqCst) {
                    std::future::pending::<()>().await;
                }
            })
        }
    }

    struct Harness {
        fakes: Arc<Mutex<Vec<Arc<Fake>>>>,
        events: Arc<Mutex<Vec<CameraEvent>>>,
        rx: mpsc::UnboundedReceiver<ReadingBatch>,
        batches: Vec<ReadingBatch>,
        task: JoinHandle<anyhow::Result<()>>,
    }

    impl Harness {
        fn start(fail_first: bool) -> Harness {
            let fakes: Arc<Mutex<Vec<Arc<Fake>>>> = Arc::default();
            let f2 = fakes.clone();
            let factory: DeviceFactory = Arc::new(move || {
                let f = Arc::new(Fake::default());
                let mut v = f2.lock().unwrap();
                if fail_first && v.is_empty() {
                    f.fail_connect.store(true, Ordering::SeqCst);
                }
                v.push(f.clone());
                f as Arc<dyn OnvifDevice>
            });
            let events: Arc<Mutex<Vec<CameraEvent>>> = Arc::default();
            let e2 = events.clone();
            let (tx, rx) = mpsc::unbounded_channel();
            let cfg = Config { reconnect_base: Duration::from_secs(1), reconnect_max: Duration::from_secs(8), ..Config::default() };
            let task = tokio::spawn(run("cam-1".into(), cfg, factory, tx, Some(Arc::new(move |e| e2.lock().unwrap().push(e)))));
            Harness { fakes, events, rx, batches: vec![], task }
        }
        fn fake(&self, i: usize) -> Arc<Fake> {
            self.fakes.lock().unwrap()[i].clone()
        }
        fn values(&mut self, metric: &str) -> Vec<f64> {
            while let Ok(b) = self.rx.try_recv() {
                self.batches.push(b);
            }
            self.batches.iter().flat_map(|b| b.readings.iter().filter(|r| r.metric_name == metric).map(|r| r.value)).collect()
        }
    }

    async fn tick(ms: u64) {
        tokio::time::sleep(Duration::from_millis(ms)).await;
    }

    #[tokio::test(start_paused = true)]
    async fn connects_reports_online_turns_motion_into_readings_and_one_debounced_event() {
        let mut h = Harness::start(false);
        tick(1).await;
        assert_eq!(h.values("camera_online"), vec![1.0]);
        h.fake(0).motion(true);
        h.fake(0).motion(true); // inside the debounce window
        tick(1).await;
        assert_eq!(h.values("camera_motion"), vec![1.0, 1.0]);
        {
            let ev = h.events.lock().unwrap();
            assert_eq!(ev.len(), 1);
            assert_eq!((ev[0].event_type.as_str(), ev[0].label.as_str()), ("onvif.motion", "Motion"));
            assert_eq!(ev[0].metadata, json!({"topic": "tns1:RuleEngine/CellMotionDetector/Motion"}));
        }
        tick(60_000).await;
        assert_eq!(h.values("camera_motion"), vec![1.0, 1.0, 0.0]);
        h.task.abort();
        let _ = (&mut h.task).await;
        tick(1).await;
        assert_eq!(h.fake(0).off_calls.load(Ordering::SeqCst), 1);
    }

    #[tokio::test(start_paused = true)]
    async fn drops_motion_to_0_as_soon_as_the_camera_sends_is_motion_false() {
        let mut h = Harness::start(false);
        tick(1).await;
        h.fake(0).motion(true);
        tick(5_000).await;
        h.fake(0).motion(false);
        tick(1).await;
        assert_eq!(h.values("camera_motion"), vec![1.0, 0.0]);
        tick(60_000).await;
        assert_eq!(h.values("camera_motion"), vec![1.0, 0.0], "no second reset");
        h.task.abort();
    }

    #[tokio::test(start_paused = true)]
    async fn stop_resets_active_metrics_to_0_and_never_blocks_on_the_camera() {
        let mut h = Harness::start(false);
        tick(1).await;
        h.fake(0).motion(true);
        tick(1).await;
        h.fake(0).hang_off.store(true, Ordering::SeqCst);
        h.task.abort();
        assert!((&mut h.task).await.unwrap_err().is_cancelled());
        assert_eq!(h.values("camera_motion"), vec![1.0, 0.0]);
    }

    #[tokio::test(start_paused = true)]
    async fn goes_offline_when_the_liveness_poll_fails_and_reconnects_with_backoff() {
        let mut h = Harness::start(false);
        tick(1).await;
        h.fake(0).fail_time.store(true, Ordering::SeqCst);
        tick(300_000).await;
        assert_eq!(h.values("camera_online"), vec![1.0, 0.0]);
        tick(1_000).await;
        assert_eq!(h.fakes.lock().unwrap().len(), 2);
        assert_eq!(h.fake(0).off_calls.load(Ordering::SeqCst), 1);
        assert_eq!(h.values("camera_online"), vec![1.0, 0.0, 1.0]);
        h.task.abort();
    }

    #[tokio::test(start_paused = true)]
    async fn start_fails_when_the_camera_is_unreachable_so_the_manager_retries() {
        let h = Harness::start(true);
        let err = h.task.await.unwrap().unwrap_err();
        assert!(err.to_string().contains("ECONNREFUSED"));
    }
}

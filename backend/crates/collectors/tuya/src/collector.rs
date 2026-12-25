//! The Tuya collector: polls the primary client (LAN, or cloud for cloud-mode
//! devices); after repeated LAN failures falls back to the cloud (LAN retried
//! on every cloud poll); cloud polls, failed ones included, are never closer
//! than the cloud interval, because each one is a call of the daily budget;
//! recovers custom DPs from the cloud shadow; triggers LAN rediscovery and a
//! one-shot 0 W "offline" reading when the device becomes unreachable.

use std::collections::{BTreeMap, HashSet};
use std::sync::Arc;
use std::time::Duration;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{now_ms, send, Reading, Sink};
use tokio::sync::Notify;
use tokio::time::Instant;

use crate::cloud::{TransientError, TuyaQuotaError};
use crate::metrics::map_to_readings;
use crate::{DpStatus, TuyaClient};

const MAX_BACKOFF: Duration = Duration::from_secs(5 * 60);
/// Each shadow fetch is a billable call: refresh custom DPs at most hourly.
const SHADOW_MIN_INTERVAL: Duration = Duration::from_secs(60 * 60);
/// Faster retry when unreachable, to speed rediscovery.
const UNREACHABLE_RETRY: Duration = Duration::from_secs(30);
/// Consecutive primary failures before switching to the fallback client.
const FALLBACK_AFTER_ERRORS: u32 = 3;

/// Alternate (cloud) client polled when the LAN keeps failing.
#[derive(Clone)]
pub struct TuyaFallback {
    pub client: Arc<dyn TuyaClient>,
    pub poll_interval: Duration,
}

/// Called (device id, Tuya device id) when the device looks unreachable.
pub type OnIpStale = Arc<dyn Fn(String, String) -> BoxFuture<'static, ()> + Send + Sync>;

/// Called with every status the device reports: the shared poller of a
/// multi-switch gives each button its own reading from it (see `switch_hub`).
pub type OnStatus = Arc<dyn Fn(&[DpStatus]) + Send + Sync>;

pub struct TuyaCollector {
    device_id: String,
    tuya_device_id: String,
    dp_mapping: Option<BTreeMap<String, String>>,
    poll_interval: Duration,
    primary: Arc<dyn TuyaClient>,
    fallback: Option<TuyaFallback>,
    on_ip_stale: Option<OnIpStale>,
    /// Notified when this device's row changed under the collector (rediscovery
    /// found a new address, or its switch is now read once for all its buttons):
    /// the collector ends with an error so the manager restarts it.
    restart: Option<Arc<Notify>>,
    /// Set for the shared poller of a multi-switch: the status goes to the
    /// listener and the poller itself stores no reading.
    on_status: Option<OnStatus>,
    /// The device is read through the cloud by configuration (`tuya_cloud`): every poll costs a call.
    cloud_mode: bool,
    using_fallback: bool,
    consecutive_errors: u32,
    has_ever_succeeded: bool,
    offline_emitted: bool,
    last_cloud_poll: Option<Instant>,
    shadow_unsupported: bool,
    last_shadow: Option<Instant>,
}

/// Error text / io kinds that mean "the device's address is stale".
pub fn is_unreachable(err: &anyhow::Error) -> bool {
    for e in err.chain() {
        if let Some(io) = e.downcast_ref::<std::io::Error>() {
            if matches!(io.kind(), std::io::ErrorKind::HostUnreachable | std::io::ErrorKind::NetworkUnreachable | std::io::ErrorKind::TimedOut) {
                return true;
            }
        }
    }
    let msg = format!("{err:#}");
    ["EHOSTUNREACH", "ENETUNREACH", "ETIMEDOUT", "ENOTFOUND", "No route to host", "Network is unreachable", "failed to lookup address"]
        .iter()
        .any(|c| msg.contains(c))
}

fn is_transient(err: &anyhow::Error) -> bool {
    err.chain().any(|e| {
        e.downcast_ref::<TuyaQuotaError>().is_some()
            || e.downcast_ref::<TransientError>().is_some()
            || e.downcast_ref::<std::io::Error>().is_some()
            || e.downcast_ref::<reqwest::Error>().is_some()
    })
}

impl TuyaCollector {
    pub fn new(
        device_id: &str,
        tuya_device_id: &str,
        dp_mapping: Option<BTreeMap<String, String>>,
        poll_interval: Duration,
        primary: Arc<dyn TuyaClient>,
        fallback: Option<TuyaFallback>,
    ) -> Self {
        TuyaCollector {
            device_id: device_id.into(),
            tuya_device_id: tuya_device_id.into(),
            dp_mapping,
            poll_interval,
            primary,
            fallback,
            on_ip_stale: None,
            restart: None,
            on_status: None,
            cloud_mode: false,
            using_fallback: false,
            consecutive_errors: 0,
            has_ever_succeeded: false,
            offline_emitted: false,
            last_cloud_poll: None,
            shadow_unsupported: false,
            last_shadow: None,
        }
    }

    pub fn with_rediscovery(mut self, on_ip_stale: OnIpStale, restart: Arc<Notify>) -> Self {
        self.on_ip_stale = Some(on_ip_stale);
        self.restart = Some(restart);
        self
    }

    /// Ends the collector (to be restarted) when `restart` is notified.
    pub fn with_restart(mut self, restart: Arc<Notify>) -> Self {
        self.restart = Some(restart);
        self
    }

    /// Every status goes to `on_status` instead of being stored as this device's readings.
    pub fn with_status_listener(mut self, on_status: OnStatus) -> Self {
        self.on_status = Some(on_status);
        self
    }

    /// The primary client is the cloud (a `tuya_cloud` device): its polls are
    /// spaced like the fallback's, whatever the error retry asks for.
    pub fn with_cloud_mode(mut self) -> Self {
        self.cloud_mode = true;
        self
    }

    /// Every poll costs a cloud call: always for a cloud-mode device, in fallback for a local one.
    fn on_cloud(&self) -> bool {
        self.cloud_mode || self.using_fallback
    }

    fn client(&self) -> Arc<dyn TuyaClient> {
        match (&self.fallback, self.using_fallback) {
            (Some(f), true) => f.client.clone(),
            _ => self.primary.clone(),
        }
    }

    /// On the cloud, two polls are never closer than the cloud interval: the
    /// immediate poll on entering fallback, the 5-minute error retry and the
    /// 30 s "unreachable" retry are all stretched to it. A cloud device whose
    /// every poll fails ("function not support", DNS down) therefore spends
    /// one call per interval, not one every few minutes.
    fn cloud_spaced(&self, delay: Duration) -> Duration {
        if !self.on_cloud() {
            return delay;
        }
        let interval = if self.using_fallback { self.fallback.as_ref().map_or(Duration::ZERO, |f| f.poll_interval) } else { self.poll_interval };
        let earliest = match self.last_cloud_poll {
            Some(at) => (at + interval).saturating_duration_since(Instant::now()),
            None => Duration::ZERO,
        };
        delay.max(earliest)
    }

    /// In fallback mode the LAN gets one try per cloud poll.
    async fn poll_status(&mut self) -> anyhow::Result<Vec<DpStatus>> {
        if self.using_fallback {
            match self.primary.get_device_status(&self.tuya_device_id).await {
                Ok(s) => {
                    self.using_fallback = false;
                    tracing::info!(device = %self.device_id, "Tuya local polling is back — leaving cloud fallback");
                    return Ok(s);
                }
                Err(e) => tracing::debug!(device = %self.device_id, "Tuya local still unreachable, polling through the cloud: {e:#}"),
            }
        }
        if self.on_cloud() {
            self.last_cloud_poll = Some(Instant::now());
        }
        let c = self.client();
        c.get_device_status(&self.tuya_device_id).await
    }

    /// Cloud /status omits custom DPs; fetch the shadow properties (hourly at
    /// most) when mapped codes are missing.
    async fn augment_with_shadow(&mut self, mut status: Vec<DpStatus>) -> Vec<DpStatus> {
        let client = self.client();
        let Some(map) = self.dp_mapping.clone() else { return status };
        if !client.supports_shadow() || self.shadow_unsupported {
            return status;
        }
        let mut present: HashSet<String> = status.iter().map(|d| d.code.clone()).collect();
        if map.values().all(|c| present.contains(c)) {
            return status;
        }
        if self.last_shadow.map_or(false, |t| t.elapsed() < SHADOW_MIN_INTERVAL) {
            return status;
        }
        match client.get_shadow_properties(&self.tuya_device_id).await {
            Ok(props) => {
                self.last_shadow = Some(Instant::now());
                for p in props {
                    // The cloud's own code wins over a stale dpMapping.
                    let code = p.code.clone().or_else(|| p.dp_id.and_then(|id| map.get(&id.to_string()).cloned()));
                    let Some(code) = code else { continue };
                    if present.contains(&code) {
                        continue;
                    }
                    present.insert(code.clone());
                    status.push(DpStatus { code, value: p.value });
                }
            }
            Err(e) => {
                if is_transient(&e) {
                    tracing::debug!(device = %self.device_id, "Tuya shadow-properties fetch failed, will retry: {e:#}");
                } else {
                    self.shadow_unsupported = true;
                    tracing::warn!(device = %self.device_id, "Tuya shadow-properties endpoint unavailable — custom DPs will be missing in cloud mode: {e:#}");
                }
            }
        }
        status
    }

    /// One poll; returns the delay before the next one.
    async fn poll(&mut self, sink: &Sink) -> anyhow::Result<Duration> {
        let res = match self.poll_status().await {
            Ok(s) => Ok(self.augment_with_shadow(s).await),
            Err(e) => Err(e),
        };
        match res {
            Ok(status) => {
                let readings = map_to_readings(&status);
                if !self.has_ever_succeeded {
                    tracing::info!(device = %self.device_id, codes = ?status.iter().map(|d| d.code.as_str()).collect::<Vec<_>>(), "Tuya first-poll DP snapshot");
                }
                match &self.on_status {
                    Some(on_status) => on_status(&status),
                    None => send(sink, &self.device_id, now_ms(), readings)?,
                }
                self.consecutive_errors = 0;
                self.has_ever_succeeded = true;
                self.offline_emitted = false;
                Ok(match (&self.fallback, self.using_fallback) {
                    (Some(f), true) => f.poll_interval,
                    _ => self.poll_interval,
                })
            }
            Err(err) => {
                self.consecutive_errors += 1;
                if self.fallback.is_some() && !self.using_fallback && self.consecutive_errors >= FALLBACK_AFTER_ERRORS {
                    self.using_fallback = true;
                    self.consecutive_errors = 0;
                    tracing::warn!(device = %self.device_id, "Tuya local polling keeps failing — falling back to cloud polling");
                    return Ok(Duration::ZERO);
                }
                let unreachable = is_unreachable(&err);
                let backoff = if unreachable {
                    UNREACHABLE_RETRY
                } else {
                    self.poll_interval.saturating_mul(2u32.saturating_pow(self.consecutive_errors)).min(MAX_BACKOFF)
                };
                tracing::error!(device = %self.device_id, errors = self.consecutive_errors, unreachable, "Tuya poll failed: {err:#}");
                if unreachable && self.consecutive_errors >= 2 && self.has_ever_succeeded && !self.offline_emitted {
                    if self.on_status.is_none() {
                        send(sink, &self.device_id, now_ms(), vec![Reading::new("power_consumption", 0.0, Some("W"))])?;
                    }
                    self.offline_emitted = true;
                }
                if unreachable && self.consecutive_errors >= 2 {
                    if let Some(cb) = &self.on_ip_stale {
                        tokio::spawn(cb(self.device_id.clone(), self.tuya_device_id.clone()));
                    }
                }
                Ok(backoff)
            }
        }
    }

    /// Runs until aborted (or until rediscovery moved the device).
    pub async fn run(mut self, sink: Sink) -> anyhow::Result<()> {
        tracing::info!(device = %self.device_id, tuya = %self.tuya_device_id, "Tuya collector started");
        let restart = self.restart.clone().unwrap_or_else(|| Arc::new(Notify::new()));
        let mut delay = Duration::ZERO;
        loop {
            let wait = self.cloud_spaced(delay);
            tokio::select! {
                _ = tokio::time::sleep(wait) => {}
                _ = restart.notified() => anyhow::bail!("Tuya device changed (a new address, or its switch is now read once for all its buttons); restarting its collector"),
            }
            delay = self.poll(&sink).await?;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ShadowProperty;
    use nunsolar_collector_common::ReadingBatch;
    use serde_json::{json, Value};
    use std::sync::atomic::{AtomicU32, Ordering};
    use std::sync::Mutex;
    use tokio::sync::mpsc;

    type StatusFn = Box<dyn Fn(u32) -> anyhow::Result<Vec<DpStatus>> + Send + Sync>;
    type ShadowFn = Box<dyn Fn(u32) -> anyhow::Result<Vec<ShadowProperty>> + Send + Sync>;

    struct Fake {
        status: StatusFn,
        shadow: Option<ShadowFn>,
        calls: AtomicU32,
        shadow_calls: AtomicU32,
    }

    impl Fake {
        fn new(status: StatusFn) -> Arc<Fake> {
            Arc::new(Fake { status, shadow: None, calls: AtomicU32::new(0), shadow_calls: AtomicU32::new(0) })
        }
        fn with_shadow(status: StatusFn, shadow: ShadowFn) -> Arc<Fake> {
            Arc::new(Fake { status, shadow: Some(shadow), calls: AtomicU32::new(0), shadow_calls: AtomicU32::new(0) })
        }
        fn calls(&self) -> u32 {
            self.calls.load(Ordering::SeqCst)
        }
    }

    impl TuyaClient for Fake {
        fn get_device_status<'a>(&'a self, _id: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<DpStatus>>> {
            let n = self.calls.fetch_add(1, Ordering::SeqCst) + 1;
            let r = (self.status)(n);
            Box::pin(async move { r })
        }
        fn set_device_state<'a>(&'a self, _id: &'a str, _c: &'a [DpStatus]) -> BoxFuture<'a, anyhow::Result<()>> {
            Box::pin(async { Ok(()) })
        }
        fn supports_shadow(&self) -> bool {
            self.shadow.is_some()
        }
        fn get_shadow_properties<'a>(&'a self, _id: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<ShadowProperty>>> {
            let n = self.shadow_calls.fetch_add(1, Ordering::SeqCst) + 1;
            let r = (self.shadow.as_ref().unwrap())(n);
            Box::pin(async move { r })
        }
    }

    fn sw(v: bool) -> Vec<DpStatus> {
        vec![DpStatus::new("switch_1", json!(v))]
    }

    fn last_switch(batches: &Mutex<Vec<ReadingBatch>>) -> Option<f64> {
        batches.lock().unwrap().last().and_then(|b| b.readings.iter().find(|r| r.metric_name == "switch_state").map(|r| r.value))
    }

    /// Runs the collector for `ms`, collecting its batches.
    async fn run_for(c: TuyaCollector, ms: u64) -> Vec<ReadingBatch> {
        let (tx, mut rx) = mpsc::unbounded_channel();
        let h = tokio::spawn(c.run(tx));
        tokio::time::sleep(Duration::from_millis(ms)).await;
        h.abort();
        let mut out = vec![];
        while let Ok(b) = rx.try_recv() {
            out.push(b);
        }
        out
    }

    fn ms(n: u64) -> Duration {
        Duration::from_millis(n)
    }

    #[tokio::test]
    async fn switches_to_the_cloud_after_repeated_local_failures_and_comes_back() {
        let lan_up = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let up = lan_up.clone();
        let local = Fake::new(Box::new(move |_| {
            if up.load(Ordering::SeqCst) {
                Ok(sw(true))
            } else {
                Err(anyhow::anyhow!("Tuya local connection timeout"))
            }
        }));
        let cloud = Fake::new(Box::new(|_| Ok(sw(false))));
        let c = TuyaCollector::new("refletor", "eb1195", None, ms(1), local.clone(), Some(TuyaFallback { client: cloud.clone(), poll_interval: ms(1) }));
        let (tx, mut rx) = mpsc::unbounded_channel();
        let h = tokio::spawn(c.run(tx));
        let batches = Arc::new(Mutex::new(vec![]));
        let b2 = batches.clone();
        tokio::spawn(async move {
            while let Some(b) = rx.recv().await {
                b2.lock().unwrap().push(b);
            }
        });
        for _ in 0..40 {
            if cloud.calls() > 0 {
                break;
            }
            tokio::time::sleep(ms(5)).await;
        }
        assert!(local.calls() >= 3);
        assert!(cloud.calls() > 0);
        tokio::time::sleep(ms(10)).await;
        assert_eq!(last_switch(&batches), Some(0.0));

        let local_before = local.calls();
        tokio::time::sleep(ms(50)).await;
        assert!(local.calls() > local_before, "every cloud poll retries the LAN first");

        lan_up.store(true, Ordering::SeqCst);
        for _ in 0..40 {
            if last_switch(&batches) == Some(1.0) {
                break;
            }
            tokio::time::sleep(ms(5)).await;
        }
        assert_eq!(last_switch(&batches), Some(1.0));
        let cloud_at_return = cloud.calls();
        tokio::time::sleep(ms(50)).await;
        assert_eq!(cloud.calls(), cloud_at_return, "it stays local");
        h.abort();
    }

    #[tokio::test]
    async fn flapping_device_never_polls_the_cloud_more_often_than_the_fallback_interval() {
        let local = Fake::new(Box::new(|n| if n % 6 == 1 { Ok(sw(true)) } else { Err(anyhow::anyhow!("Tuya local connection timeout")) }));
        let cloud = Fake::new(Box::new(|_| Ok(sw(false))));
        let c = TuyaCollector::new("refletor", "eb1195", None, ms(1), local.clone(), Some(TuyaFallback { client: cloud.clone(), poll_interval: ms(150) }));
        run_for(c, 500).await;
        let cc = cloud.calls();
        assert!(cc >= 1);
        assert!(cc <= 500u32.div_ceil(150) + 1, "cloud calls {cc}");
        assert!(local.calls() > cc);
    }

    #[tokio::test]
    async fn cloud_error_in_fallback_mode_retries_no_sooner_than_the_interval() {
        let local = Fake::new(Box::new(|_| Err(anyhow::anyhow!("Tuya local connection timeout"))));
        let cloud = Fake::new(Box::new(|_| Err(anyhow::anyhow!("Tuya API error: something"))));
        let c = TuyaCollector::new("refletor", "eb1195", None, ms(1), local, Some(TuyaFallback { client: cloud.clone(), poll_interval: ms(150) }));
        run_for(c, 400).await;
        let cc = cloud.calls();
        assert!(cc >= 1);
        assert!(cc <= 400u32.div_ceil(150) + 1, "cloud calls {cc}");
    }

    const HALF_HOUR: Duration = Duration::from_secs(30 * 60);

    /// How many times a cloud-mode device polled every 30 min calls the cloud in (just under) six hours.
    async fn cloud_calls_in_six_hours(status: StatusFn) -> u32 {
        let cloud = Fake::new(status);
        let c = TuyaCollector::new("medidor", "eb0e85", None, HALF_HOUR, cloud.clone(), None).with_cloud_mode();
        run_for(c, 6 * 60 * 60 * 1000 - 1000).await;
        cloud.calls()
    }

    // A meter whose every poll failed with "function not support" was retried
    // every 5 minutes (the error backoff is capped there), each try one call of
    // the daily budget. 0:00, 0:30 … 5:30 → 12; the 5-minute retry made 72.
    #[tokio::test(start_paused = true)]
    async fn failing_cloud_device_is_retried_once_per_poll_interval() {
        assert_eq!(cloud_calls_in_six_hours(Box::new(|_| Err(anyhow::anyhow!("Tuya API error: function not support")))).await, 12);
    }

    // The 30 s "unreachable" retry would have made 720.
    #[tokio::test(start_paused = true)]
    async fn cloud_device_behind_a_dns_outage_is_not_retried_every_30_seconds() {
        assert_eq!(cloud_calls_in_six_hours(Box::new(|_| Err(anyhow::anyhow!("getaddrinfo ENOTFOUND openapi.tuyaus.com")))).await, 12);
    }

    #[tokio::test(start_paused = true)]
    async fn healthy_cloud_device_keeps_its_poll_interval() {
        assert_eq!(cloud_calls_in_six_hours(Box::new(|_| Ok(sw(true)))).await, 12);
    }

    fn tester_map() -> BTreeMap<String, String> {
        [("8", "temp_current"), ("102", "ph_current"), ("103", "tds_current"), ("104", "ec_current"), ("105", "salinity_current"), ("106", "orp_current"), ("107", "pro_current")]
            .iter()
            .map(|(a, b)| (a.to_string(), b.to_string()))
            .collect()
    }

    fn by_metric(b: &ReadingBatch) -> BTreeMap<String, f64> {
        b.readings.iter().map(|r| (r.metric_name.clone(), r.value)).collect()
    }

    fn sp(code: Option<&str>, dp: i64, v: Value) -> ShadowProperty {
        ShadowProperty { code: code.map(str::to_string), dp_id: Some(dp), value: v }
    }

    #[tokio::test]
    async fn recovers_custom_dps_missing_from_the_status_response() {
        let client = Fake::with_shadow(
            Box::new(|_| Ok(vec![DpStatus::new("temp_current", json!(177))])),
            Box::new(|_| {
                Ok(vec![
                    sp(Some("temp_current"), 8, json!(177)),
                    sp(Some("ph_current"), 102, json!(734)),
                    sp(None, 103, json!(250)),
                    sp(Some("ec_current"), 104, json!(500)),
                ])
            }),
        );
        let b = run_for(TuyaCollector::new("tester-1", "eb31a8b0", Some(tester_map()), ms(60_000), client, None), 30).await;
        assert_eq!(b.len(), 1);
        let m = by_metric(&b[0]);
        assert_eq!(m["water_temperature"], 17.7);
        assert_eq!(m["water_ph"], 7.34);
        assert_eq!(m["water_tds"], 250.0);
        assert_eq!(m["water_ec"], 500.0);
    }

    #[tokio::test]
    async fn no_shadow_call_when_status_has_every_mapped_dp() {
        let client = Fake::with_shadow(
            Box::new(|_| {
                Ok(["temp_current", "ph_current", "tds_current", "ec_current", "salinity_current", "orp_current", "pro_current"]
                    .iter()
                    .map(|c| DpStatus::new(c, json!(100)))
                    .collect())
            }),
            Box::new(|_| Ok(vec![])),
        );
        run_for(TuyaCollector::new("tester-1", "eb31a8b0", Some(tester_map()), ms(60_000), client.clone(), None), 30).await;
        assert_eq!(client.shadow_calls.load(Ordering::SeqCst), 0);
    }

    #[tokio::test]
    async fn no_shadow_call_without_a_dp_mapping() {
        let client = Fake::with_shadow(Box::new(|_| Ok(vec![DpStatus::new("cur_power", json!(1500))])), Box::new(|_| Ok(vec![])));
        run_for(TuyaCollector::new("tester-1", "eb31a8b0", None, ms(60_000), client.clone(), None), 30).await;
        assert_eq!(client.shadow_calls.load(Ordering::SeqCst), 0);
    }

    #[tokio::test]
    async fn status_still_emitted_when_shadow_fails_and_permanent_errors_disable_it() {
        let client = Fake::with_shadow(
            Box::new(|_| Ok(vec![DpStatus::new("temp_current", json!(177))])),
            Box::new(|_| Err(anyhow::anyhow!("Tuya shadow properties error: permission deny"))),
        );
        let b = run_for(TuyaCollector::new("tester-1", "eb31a8b0", Some(tester_map()), ms(5), client.clone(), None), 60).await;
        assert!(b.len() >= 2);
        assert_eq!((b[0].readings[0].metric_name.as_str(), b[0].readings[0].value), ("water_temperature", 17.7));
        assert_eq!(client.shadow_calls.load(Ordering::SeqCst), 1);
    }

    #[tokio::test]
    async fn drops_threshold_and_config_dps() {
        let client = Fake::with_shadow(
            Box::new(|_| Ok(vec![DpStatus::new("temp_current", json!(177))])),
            Box::new(|_| {
                Ok(vec![
                    sp(Some("ph_current"), 102, json!(734)),
                    sp(Some("tds_warn_max"), 110, json!(0)),
                    sp(Some("salinity_warn_min"), 113, json!(0)),
                    sp(Some("sensor_list"), 101, json!("AwEC")),
                    sp(Some("cf_current"), 118, json!(12)),
                ])
            }),
        );
        let map: BTreeMap<String, String> = [("8", "temp_current"), ("102", "ph_current")].iter().map(|(a, b)| (a.to_string(), b.to_string())).collect();
        let b = run_for(TuyaCollector::new("tester-1", "eb31a8b0", Some(map), ms(60_000), client, None), 30).await;
        let m = by_metric(&b[0]);
        assert!(m.contains_key("water_ph"));
        assert!(m.contains_key("tuya_cf_current"));
        assert!(!m.keys().any(|k| k.contains("warn")));
        assert!(!m.contains_key("tuya_sensor_list"));
    }

    #[tokio::test]
    async fn prefers_shadow_codes_over_a_stale_dp_mapping() {
        let client = Fake::with_shadow(
            Box::new(|_| Ok(vec![DpStatus::new("temp_current", json!(177))])),
            Box::new(|_| {
                Ok(vec![
                    sp(Some("tds_current"), 107, json!(1830)),
                    sp(Some("ec_current"), 110, json!(3660)),
                    sp(Some("salinity_current"), 113, json!(1830)),
                    sp(Some("pro_current"), 116, json!(1000)),
                    sp(Some("ph_warn_max"), 103, json!(0)),
                ])
            }),
        );
        let b = run_for(TuyaCollector::new("tester-1", "eb31a8b0", Some(tester_map()), ms(60_000), client, None), 30).await;
        let m = by_metric(&b[0]);
        assert_eq!(m["water_tds"], 1830.0);
        assert_eq!(m["water_ec"], 3660.0);
        assert_eq!(m["water_salinity"], 1830.0);
        assert_eq!(m["water_specific_gravity"], 1.0);
        assert!(!m.keys().any(|k| k.contains("warn")));
    }

    #[tokio::test]
    async fn keeps_retrying_the_shadow_after_transient_network_errors() {
        let client = Fake::with_shadow(
            Box::new(|_| Ok(vec![DpStatus::new("temp_current", json!(177))])),
            Box::new(|_| Err(anyhow::Error::new(TransientError("fetch failed (ETIMEDOUT)".into())))),
        );
        run_for(TuyaCollector::new("tester-1", "eb31a8b0", Some(tester_map()), ms(5), client.clone(), None), 60).await;
        assert!(client.shadow_calls.load(Ordering::SeqCst) >= 2);
    }

    #[tokio::test]
    async fn unreachable_device_emits_one_offline_reading_and_asks_for_rediscovery() {
        let local = Fake::new(Box::new(|n| {
            if n == 1 {
                Ok(vec![DpStatus::new("cur_power", json!(1500))])
            } else {
                Err(anyhow::Error::new(std::io::Error::new(std::io::ErrorKind::HostUnreachable, "No route to host")))
            }
        }));
        let asked = Arc::new(AtomicU32::new(0));
        let a2 = asked.clone();
        let cb: OnIpStale = Arc::new(move |_d, t| {
            assert_eq!(t, "eb1195");
            a2.fetch_add(1, Ordering::SeqCst);
            Box::pin(async {})
        });
        let restart = Arc::new(Notify::new());
        let c = TuyaCollector::new("plug", "eb1195", None, ms(1), local, None).with_rediscovery(cb, restart.clone());
        let mut c = c;
        let (tx, mut rx) = mpsc::unbounded_channel();
        // Drive polls directly (the unreachable retry is 30 s).
        for _ in 0..4 {
            c.poll(&tx).await.unwrap();
        }
        tokio::time::sleep(ms(10)).await;
        let mut batches = vec![];
        while let Ok(b) = rx.try_recv() {
            batches.push(b);
        }
        assert_eq!(batches.len(), 2, "one real reading, one offline reading");
        assert_eq!((batches[1].readings[0].metric_name.as_str(), batches[1].readings[0].value), ("power_consumption", 0.0));
        assert!(asked.load(Ordering::SeqCst) >= 1);

        // Rediscovery moved the device: the collector ends so the manager restarts it.
        let (tx, _rx) = mpsc::unbounded_channel();
        let h = tokio::spawn(c.run(tx));
        tokio::time::sleep(ms(20)).await;
        restart.notify_one();
        let r = h.await.unwrap();
        assert!(r.unwrap_err().to_string().contains("new address"));
    }

    #[test]
    fn unreachable_classification() {
        assert!(is_unreachable(&anyhow::anyhow!("connect EHOSTUNREACH 192.168.1.9:6668")));
        assert!(is_unreachable(&anyhow::Error::new(std::io::Error::new(std::io::ErrorKind::TimedOut, "t"))));
        assert!(!is_unreachable(&anyhow::anyhow!("Tuya local connection timeout")));
    }
}

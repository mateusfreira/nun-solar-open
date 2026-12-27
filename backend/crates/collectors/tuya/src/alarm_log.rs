//! Smoke (category `ywbj`) and gas (category `rqbj`) detectors, read through
//! the cloud event log instead of their status.
//!
//! Polling /status would miss an alarm that started and stopped between two
//! polls, and the rule engine only compares the latest values. So every poll
//! reads the log since the newest event already seen (minus a 10-minute
//! overlap: the cloud may log an event a little late), stores each event at the
//! time the detector sent it, and moves `<alarm>_last_alarm_at` forward once
//! per alarm: a `change` rule on it fires for every alarm, even one that was
//! over before the poll. A poll that fails (network, budget) leaves the cursor
//! where it was, and the next one catches up. A restart resumes from the newest
//! stored event, without storing or counting anything twice. Gas detectors are
//! mains-powered and always connected: the cloud's online flag is also stored,
//! hourly, as `gas_online`.

use std::collections::{BTreeMap, HashSet};
use std::sync::Arc;
use std::time::Duration;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{now_ms, r, send, Reading, Sink};
use serde_json::Value;

use crate::cloud::ReportLog;
use crate::{DpStatus, TuyaCloudClient};

/// Tuya category of smoke alarms.
pub const SMOKE_CATEGORY: &str = "ywbj";
/// Tuya category of gas (LPG / natural gas, some with CO) detectors.
pub const GAS_CATEGORY: &str = "rqbj";

/// Categories read through the cloud event log, so no alarm is skipped between polls.
pub fn is_alarm_category(category: &str) -> bool {
    category == SMOKE_CATEGORY || category == GAS_CATEGORY
}

/// How far back the first read looks when nothing was stored yet.
pub const FIRST_LOOKBACK_MS: i64 = 7 * 24 * 60 * 60 * 1000;
/// Every read starts this much before the newest event seen.
pub const OVERLAP_MS: i64 = 10 * 60 * 1000;
/// Mains-powered detectors: how often to ask the cloud whether they are still online.
pub const ONLINE_EVERY_MS: i64 = 60 * 60 * 1000;
/// Default poll interval (one log read, 144 calls a day); env TUYA_SMOKE_POLL_INTERVAL / TUYA_GAS_POLL_INTERVAL (ms).
pub const DEFAULT_POLL_MS: u64 = 10 * 60 * 1000;
/// Pages of 100 events read per poll at most.
const MAX_PAGES: u32 = 5;

/// One DP as a reading.
#[derive(Debug, Clone, PartialEq)]
pub struct Mapped {
    pub metric: &'static str,
    pub value: f64,
    pub unit: &'static str,
}

fn m(metric: &'static str, value: f64, unit: &'static str) -> Option<Mapped> {
    Some(Mapped { metric, value, unit })
}

/// The log sends every value as text ("0", "normal"); /status sends numbers.
fn num(v: &Value) -> Option<f64> {
    let n = match v {
        Value::Number(n) => n.as_f64(),
        Value::String(s) if !s.trim().is_empty() => s.trim().parse::<f64>().ok(),
        _ => None,
    };
    n.filter(|n| n.is_finite())
}

fn is_alarm(v: &Value) -> bool {
    v.as_str().map_or(false, |s| s == "alarm" || s == "1") || v.as_f64() == Some(1.0)
}

fn is_true(v: &Value) -> bool {
    v.as_bool() == Some(true) || v.as_str() == Some("true")
}

/// One Tuya smoke DP as a reading, or None for a code that is not stored.
pub fn map_smoke_dp(code: &str, v: &Value) -> Option<Mapped> {
    match code {
        // 'alarm' / 'normal' on most firmware; '1' = alarm, '2' = normal on some
        "smoke_sensor_status" | "smoke_sensor_state" => m("smoke_alarm", if is_alarm(v) { 1.0 } else { 0.0 }, ""),
        "temper_alarm" => m("smoke_tamper", if is_true(v) { 1.0 } else { 0.0 }, ""),
        "fault" => m("smoke_fault", num(v)?, ""),
        "battery_state" => match v.as_str()? {
            "low" => m("smoke_battery", 1.0, ""),
            "middle" => m("smoke_battery", 2.0, ""),
            "high" => m("smoke_battery", 3.0, ""),
            _ => None,
        },
        "battery_percentage" => {
            let n = num(v)?;
            m("smoke_battery", if n <= 20.0 { 1.0 } else if n <= 60.0 { 2.0 } else { 3.0 }, "")
        }
        _ => None,
    }
}

/// One Tuya gas-detector DP as a reading, or None for a code that is not stored.
pub fn map_gas_dp(code: &str, v: &Value) -> Option<Mapped> {
    match code {
        "gas_sensor_status" | "gas_sensor_state" => m("gas_alarm", if is_alarm(v) { 1.0 } else { 0.0 }, ""),
        "gas_sensor_value" => m("gas_level", num(v)?, "%LEL"),
        "co_state" | "co_status" => m("co_alarm", if is_alarm(v) { 1.0 } else { 0.0 }, ""),
        "co_value" => m("co_value", num(v)?, ""),
        "fault" => m("gas_fault", num(v)?, ""),
        "checking_result" => match v.as_str()? {
            "check_success" => m("gas_self_test", 1.0, ""),
            "check_failure" => m("gas_self_test", 0.0, ""),
            "checking" => m("gas_self_test", 0.5, ""),
            _ => None,
        },
        "preheat" => m("gas_preheat", if is_true(v) { 1.0 } else { 0.0 }, ""),
        _ => None,
    }
}

/// One kind of alarm of a detector.
#[derive(Debug)]
pub struct AlarmKind {
    /// The alarm metric (1 = alarm).
    pub metric: &'static str,
    /// The metric that records when its newest alarm began (ms since epoch).
    pub last_at_metric: &'static str,
    pub label: &'static str,
}

/// What differs between kinds of alarm detectors.
pub struct AlarmProfile {
    /// For logs: "smoke", "gas".
    pub kind: &'static str,
    pub codes: &'static [&'static str],
    pub map: fn(&str, &Value) -> Option<Mapped>,
    pub alarms: &'static [AlarmKind],
    /// Metrics stored at the detector's own event time: a restart resumes from the newest of them.
    pub event_metrics: &'static [&'static str],
    /// Mains-powered detectors: the cloud's online flag is stored as this metric, hourly.
    pub online_metric: Option<&'static str>,
}

/// The DP codes smoke alarms use (the XSAF-101 sends smoke_sensor_status, temper_alarm, fault, battery_state).
pub static SMOKE_PROFILE: AlarmProfile = AlarmProfile {
    kind: "smoke",
    codes: &["smoke_sensor_status", "smoke_sensor_state", "temper_alarm", "fault", "battery_state", "battery_percentage"],
    map: map_smoke_dp,
    alarms: &[AlarmKind { metric: "smoke_alarm", last_at_metric: "smoke_last_alarm_at", label: "Smoke alarm" }],
    event_metrics: &["smoke_alarm", "smoke_tamper", "smoke_battery", "smoke_fault"],
    online_metric: None,
};

/// The DP codes gas detectors use (the "Wi-Fi Gas Detector Pro" sends all of these).
pub static GAS_PROFILE: AlarmProfile = AlarmProfile {
    kind: "gas",
    codes: &["gas_sensor_status", "gas_sensor_state", "gas_sensor_value", "co_state", "co_status", "co_value", "fault", "checking_result", "preheat"],
    map: map_gas_dp,
    alarms: &[
        AlarmKind { metric: "gas_alarm", last_at_metric: "gas_last_alarm_at", label: "Gas alarm" },
        AlarmKind { metric: "co_alarm", last_at_metric: "co_last_alarm_at", label: "Carbon monoxide alarm" },
    ],
    event_metrics: &["gas_alarm", "gas_level", "co_alarm", "co_value", "gas_fault", "gas_self_test", "gas_preheat"],
    online_metric: Some("gas_online"),
};

pub fn profile_for(category: &str) -> Option<&'static AlarmProfile> {
    match category {
        SMOKE_CATEGORY => Some(&SMOKE_PROFILE),
        GAS_CATEGORY => Some(&GAS_PROFILE),
        _ => None,
    }
}

/// Where the last run stopped, read from stored readings.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct AlarmResume {
    /// Time of the newest stored event reading.
    pub last_event_at: Option<i64>,
    /// Stored value of each `<alarm>_last_alarm_at`, by alarm metric.
    pub last_alarm_at: BTreeMap<String, i64>,
}

impl AlarmResume {
    /// From the latest stored reading of each metric: (metric, value, timestamp).
    pub fn from_stored(profile: &AlarmProfile, latest: &[(String, f64, i64)]) -> Self {
        let last_event_at = latest.iter().filter(|(m, _, _)| profile.event_metrics.contains(&m.as_str())).map(|(_, _, ts)| *ts).max();
        let last_alarm_at = profile
            .alarms
            .iter()
            .filter_map(|a| latest.iter().find(|(m, _, _)| m == a.last_at_metric).map(|(_, v, _)| (a.metric.to_string(), *v as i64)))
            .collect();
        AlarmResume { last_event_at, last_alarm_at }
    }
}

/// What the collector needs from the Tuya cloud (a stub in tests).
pub trait AlarmSource: Send + Sync {
    fn report_logs<'a>(&'a self, tuya_id: &'a str, codes: &'a [&'a str], start: i64, end: i64) -> BoxFuture<'a, anyhow::Result<Vec<ReportLog>>>;
    fn status<'a>(&'a self, tuya_id: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<DpStatus>>>;
    fn online<'a>(&'a self, tuya_id: &'a str) -> BoxFuture<'a, anyhow::Result<bool>>;
}

impl AlarmSource for TuyaCloudClient {
    fn report_logs<'a>(&'a self, tuya_id: &'a str, codes: &'a [&'a str], start: i64, end: i64) -> BoxFuture<'a, anyhow::Result<Vec<ReportLog>>> {
        Box::pin(TuyaCloudClient::report_logs(self, tuya_id, codes, start, end, MAX_PAGES))
    }
    fn status<'a>(&'a self, tuya_id: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<DpStatus>>> {
        Box::pin(self.device_status(tuya_id))
    }
    fn online<'a>(&'a self, tuya_id: &'a str) -> BoxFuture<'a, anyhow::Result<bool>> {
        Box::pin(self.device_online(tuya_id))
    }
}

/// The state of one detector between polls.
pub struct AlarmLog {
    profile: &'static AlarmProfile,
    /// Newest event time seen; the next read starts a little before it.
    last_event_at: Option<i64>,
    last_alarm_at: BTreeMap<String, i64>,
    /// Events already stored, by code@time, so the overlap never stores one twice.
    seen: HashSet<String>,
    /// False until the first poll with nothing stored has also read /status.
    seeded: bool,
    /// Newest event stored before this run started: anything up to it is already in the database.
    resume_floor: Option<i64>,
    online_checked_at: Option<i64>,
    /// `<alarm>_last_alarm_at` metrics given their 0 baseline in this run.
    baselined: HashSet<&'static str>,
}

impl AlarmLog {
    pub fn new(profile: &'static AlarmProfile, resume: AlarmResume) -> Self {
        AlarmLog {
            profile,
            last_event_at: resume.last_event_at,
            resume_floor: resume.last_event_at,
            seeded: resume.last_event_at.is_some(),
            last_alarm_at: resume.last_alarm_at,
            seen: HashSet::new(),
            online_checked_at: None,
            baselined: HashSet::new(),
        }
    }

    pub fn profile(&self) -> &'static AlarmProfile {
        self.profile
    }

    /// Where the next read starts.
    pub fn cursor(&self, now: i64) -> i64 {
        let floor = now - FIRST_LOOKBACK_MS;
        self.last_event_at.map_or(floor, |t| (t - OVERLAP_MS).max(floor))
    }

    /// One poll: reads the log since the cursor and hands every new reading to
    /// `emit` (timestamp, readings). An error leaves the cursor where it was;
    /// what was read before it is kept.
    pub async fn poll(&mut self, src: &dyn AlarmSource, tuya_id: &str, now: i64, emit: &mut (dyn FnMut(i64, Vec<Reading>) + Send)) -> anyhow::Result<()> {
        let logs = src.report_logs(tuya_id, self.profile.codes, self.cursor(now), now).await?;
        self.baseline(now, emit);
        self.store(&logs, now, emit);
        if !self.seeded {
            // Nothing stored yet: also the current status, in case the last report is older than the log window.
            self.seeded = true;
            let status = src.status(tuya_id).await?;
            let readings: Vec<Reading> = status.iter().filter_map(|dp| (self.profile.map)(&dp.code, &dp.value)).map(|x| r(x.metric, x.value, x.unit)).collect();
            if !readings.is_empty() {
                emit(now, readings);
            }
            if self.last_event_at.is_none() {
                self.last_event_at = Some(now);
            }
        }
        if let Some(metric) = self.profile.online_metric {
            if self.online_checked_at.map_or(true, |t| now - t >= ONLINE_EVERY_MS) {
                self.online_checked_at = Some(now);
                let online = src.online(tuya_id).await?;
                emit(now, vec![r(metric, if online { 1.0 } else { 0.0 }, "")]);
            }
        }
        Ok(())
    }

    /// A `change` rule needs a previous value. A detector that never alarmed has no
    /// `<alarm>_last_alarm_at`, so its very first alarm would go unnoticed: store 0 once for each
    /// such alarm, and the first real one is a rise from 0.
    fn baseline(&mut self, now: i64, emit: &mut (dyn FnMut(i64, Vec<Reading>) + Send)) {
        let missing: Vec<&'static str> = self
            .profile
            .alarms
            .iter()
            .filter(|a| !self.last_alarm_at.contains_key(a.metric) && !self.baselined.contains(a.last_at_metric))
            .map(|a| a.last_at_metric)
            .collect();
        if missing.is_empty() {
            return;
        }
        self.baselined.extend(missing.iter().copied());
        emit(now, missing.into_iter().map(|m| r(m, 0.0, "ms")).collect());
    }

    fn store(&mut self, logs: &[ReportLog], now: i64, emit: &mut (dyn FnMut(i64, Vec<Reading>) + Send)) {
        // (last_at_metric, label, alarm time), one per kind of alarm.
        let mut new_alarms: Vec<(&'static str, &'static str, i64)> = vec![];
        for log in logs {
            let key = format!("{}@{}", log.code, log.event_time);
            if self.seen.contains(&key) {
                continue;
            }
            // Already stored before a restart (the overlap re-reads the last minutes).
            if self.resume_floor.map_or(false, |f| log.event_time <= f) {
                continue;
            }
            self.seen.insert(key);
            let Some(x) = (self.profile.map)(&log.code, &log.value) else { continue };
            emit(log.event_time, vec![r(x.metric, x.value, x.unit)]);
            if let Some(alarm) = self.profile.alarms.iter().find(|a| a.metric == x.metric) {
                if x.value == 1.0 && self.last_alarm_at.get(alarm.metric).map_or(true, |last| log.event_time > *last) {
                    self.last_alarm_at.insert(alarm.metric.to_string(), log.event_time);
                    match new_alarms.iter_mut().find(|a| a.0 == alarm.last_at_metric) {
                        Some(a) => a.2 = log.event_time,
                        None => new_alarms.push((alarm.last_at_metric, alarm.label, log.event_time)),
                    }
                }
            }
            if self.last_event_at.map_or(true, |t| log.event_time > t) {
                self.last_event_at = Some(log.event_time);
            }
        }
        for (metric, label, at) in new_alarms {
            tracing::warn!(kind = self.profile.kind, alarm_at = at, "{label}");
            // Stored at the time it was learned, so the rule engine sees it as new even when the alarm itself is minutes old.
            emit(now.max(at), vec![r(metric, at as f64, "ms")]);
        }
        // Keep the dedupe set small: only keys inside the overlap matter.
        if self.seen.len() > 500 {
            let floor = self.last_event_at.unwrap_or(0) - OVERLAP_MS;
            self.seen.retain(|k| k.rsplit('@').next().and_then(|t| t.parse::<i64>().ok()).map_or(false, |t| t >= floor));
        }
    }
}

/// Poll interval from the environment (ms), default 10 minutes.
pub fn poll_interval(profile: &AlarmProfile) -> Duration {
    let var = if profile.kind == "gas" { "TUYA_GAS_POLL_INTERVAL" } else { "TUYA_SMOKE_POLL_INTERVAL" };
    let ms = std::env::var(var).ok().and_then(|v| v.trim().parse::<u64>().ok()).filter(|n| *n > 0).unwrap_or(DEFAULT_POLL_MS);
    Duration::from_millis(ms)
}

/// Reads one detector until aborted.
pub struct AlarmLogCollector {
    pub device_id: String,
    pub tuya_id: String,
    pub interval: Duration,
    pub source: Arc<dyn AlarmSource>,
    pub log: AlarmLog,
}

impl AlarmLogCollector {
    pub async fn run(mut self, sink: Sink) -> anyhow::Result<()> {
        tracing::info!(device = %self.device_id, tuya = %self.tuya_id, kind = self.log.profile().kind, "Tuya alarm detector collector started");
        loop {
            let mut closed = false;
            let (device_id, sink_ref) = (self.device_id.clone(), &sink);
            let mut emit = |ts: i64, readings: Vec<Reading>| {
                if send(sink_ref, &device_id, ts, readings).is_err() {
                    closed = true;
                }
            };
            let res = self.log.poll(self.source.as_ref(), &self.tuya_id, now_ms(), &mut emit).await;
            if closed {
                anyhow::bail!("reading sink closed");
            }
            if let Err(e) = res {
                tracing::error!(device = %self.device_id, "Tuya {} log read failed; the next poll catches up: {e:#}", self.log.profile().kind);
            }
            tokio::time::sleep(self.interval).await;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::sync::Mutex;

    const NOW: i64 = 1_800_000_000_000;
    const MIN: i64 = 60_000;

    #[derive(Default)]
    struct Stub {
        logs: Mutex<Vec<ReportLog>>,
        status: Mutex<Vec<DpStatus>>,
        online: Mutex<bool>,
        fail_logs: Mutex<bool>,
        asked: Mutex<Vec<(i64, i64)>>,
        status_calls: Mutex<u32>,
        online_calls: Mutex<u32>,
    }

    impl AlarmSource for Stub {
        fn report_logs<'a>(&'a self, _: &'a str, _: &'a [&'a str], start: i64, end: i64) -> BoxFuture<'a, anyhow::Result<Vec<ReportLog>>> {
            Box::pin(async move {
                self.asked.lock().unwrap().push((start, end));
                if *self.fail_logs.lock().unwrap() {
                    anyhow::bail!("Tuya daily API budget spent");
                }
                Ok(self.logs.lock().unwrap().iter().filter(|l| l.event_time >= start && l.event_time <= end).cloned().collect())
            })
        }
        fn status<'a>(&'a self, _: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<DpStatus>>> {
            *self.status_calls.lock().unwrap() += 1;
            Box::pin(async move { Ok(self.status.lock().unwrap().clone()) })
        }
        fn online<'a>(&'a self, _: &'a str) -> BoxFuture<'a, anyhow::Result<bool>> {
            *self.online_calls.lock().unwrap() += 1;
            Box::pin(async move { Ok(*self.online.lock().unwrap()) })
        }
    }

    fn log(code: &str, value: Value, at: i64) -> ReportLog {
        ReportLog { code: code.into(), value, event_time: at }
    }

    type Out = Vec<(i64, String, f64)>;

    async fn poll(l: &mut AlarmLog, s: &Stub, now: i64) -> (Out, anyhow::Result<()>) {
        let mut out: Out = vec![];
        let mut emit = |ts: i64, rs: Vec<Reading>| out.extend(rs.into_iter().map(|r| (ts, r.metric_name, r.value)));
        let res = l.poll(s, "tuya1", now, &mut emit).await;
        (out, res)
    }

    fn metric<'a>(out: &'a Out, name: &str) -> Vec<&'a (i64, String, f64)> {
        out.iter().filter(|x| x.1 == name).collect()
    }

    #[test]
    fn maps_log_text_and_status_numbers() {
        assert_eq!(map_smoke_dp("smoke_sensor_status", &json!("alarm")).unwrap().value, 1.0);
        assert_eq!(map_smoke_dp("smoke_sensor_state", &json!("1")).unwrap().value, 1.0);
        assert_eq!(map_smoke_dp("smoke_sensor_state", &json!("2")).unwrap().value, 0.0);
        assert_eq!(map_smoke_dp("smoke_sensor_status", &json!("normal")).unwrap().value, 0.0);
        assert_eq!(map_smoke_dp("temper_alarm", &json!("true")).unwrap().value, 1.0);
        assert_eq!(map_smoke_dp("temper_alarm", &json!(false)).unwrap().value, 0.0);
        // The log sends numbers as text.
        assert_eq!(map_smoke_dp("fault", &json!("2")).unwrap(), Mapped { metric: "smoke_fault", value: 2.0, unit: "" });
        assert_eq!(map_smoke_dp("fault", &json!(0)).unwrap().value, 0.0);
        assert_eq!(map_smoke_dp("fault", &json!("")), None);
        assert_eq!(map_smoke_dp("battery_state", &json!("middle")).unwrap().value, 2.0);
        assert_eq!(map_smoke_dp("battery_percentage", &json!("15")).unwrap().value, 1.0);
        assert_eq!(map_smoke_dp("battery_percentage", &json!(80)).unwrap().value, 3.0);
        assert_eq!(map_smoke_dp("muffling", &json!(true)), None);

        assert_eq!(map_gas_dp("gas_sensor_status", &json!("alarm")).unwrap().metric, "gas_alarm");
        assert_eq!(map_gas_dp("gas_sensor_value", &json!("22")).unwrap(), Mapped { metric: "gas_level", value: 22.0, unit: "%LEL" });
        assert_eq!(map_gas_dp("co_state", &json!("alarm")).unwrap(), Mapped { metric: "co_alarm", value: 1.0, unit: "" });
        assert_eq!(map_gas_dp("co_value", &json!("31")).unwrap().value, 31.0);
        assert_eq!(map_gas_dp("fault", &json!("4")).unwrap().metric, "gas_fault");
        assert_eq!(map_gas_dp("checking_result", &json!("check_failure")).unwrap().value, 0.0);
        assert_eq!(map_gas_dp("checking_result", &json!("checking")).unwrap().value, 0.5);
        assert_eq!(map_gas_dp("checking_result", &json!("check_success")).unwrap().value, 1.0);
        assert_eq!(map_gas_dp("preheat", &json!(true)).unwrap().value, 1.0);
        assert!(is_alarm_category("ywbj") && is_alarm_category("rqbj") && !is_alarm_category("kg"));
        assert_eq!(profile_for("rqbj").unwrap().kind, "gas");
    }

    #[tokio::test]
    async fn first_read_goes_back_7_days_reads_status_once_and_stores_events_at_their_own_time() {
        let s = Stub::default();
        *s.logs.lock().unwrap() = vec![
            log("smoke_sensor_status", json!("alarm"), NOW - 30 * MIN),
            log("smoke_sensor_status", json!("normal"), NOW - 29 * MIN),
            log("battery_state", json!("high"), NOW - 20 * MIN),
        ];
        *s.status.lock().unwrap() = vec![DpStatus::new("battery_state", json!("high")), DpStatus::new("smoke_sensor_status", json!("normal"))];
        let mut l = AlarmLog::new(&SMOKE_PROFILE, AlarmResume::default());
        let (out, res) = poll(&mut l, &s, NOW).await;
        res.unwrap();
        assert_eq!(s.asked.lock().unwrap()[0], (NOW - FIRST_LOOKBACK_MS, NOW));
        // The short alarm is kept, at the time the detector sent it.
        assert_eq!(metric(&out, "smoke_alarm")[0], &(NOW - 30 * MIN, "smoke_alarm".to_string(), 1.0));
        assert_eq!(metric(&out, "smoke_alarm")[1].0, NOW - 29 * MIN);
        // last_alarm_at moves once, stored at the time it was learned.
        // A 0 baseline first (no alarm stored yet), then the alarm.
        assert_eq!(metric(&out, "smoke_last_alarm_at"), [&(NOW, "smoke_last_alarm_at".to_string(), 0.0), &(NOW, "smoke_last_alarm_at".to_string(), (NOW - 30 * MIN) as f64)]);
        assert_eq!(*s.status_calls.lock().unwrap(), 1);
        // A smoke detector has no online check.
        assert_eq!(*s.online_calls.lock().unwrap(), 0);

        // Next poll: from the newest event minus the overlap; the overlap is not stored twice, status not read again.
        let (out, _) = poll(&mut l, &s, NOW + 10 * MIN).await;
        assert_eq!(s.asked.lock().unwrap()[1].0, NOW - 20 * MIN - OVERLAP_MS);
        assert!(out.is_empty(), "{out:?}");
        assert_eq!(*s.status_calls.lock().unwrap(), 1);

        // A new alarm: stored and counted once.
        s.logs.lock().unwrap().push(log("smoke_sensor_status", json!("alarm"), NOW + 12 * MIN));
        let (out, _) = poll(&mut l, &s, NOW + 20 * MIN).await;
        assert_eq!(metric(&out, "smoke_last_alarm_at").len(), 1);
        assert_eq!(metric(&out, "smoke_last_alarm_at")[0].2, (NOW + 12 * MIN) as f64);
        let (out, _) = poll(&mut l, &s, NOW + 25 * MIN).await;
        assert!(out.is_empty());
    }

    #[tokio::test]
    async fn a_restart_resumes_from_the_newest_stored_event_without_storing_or_counting_again() {
        let s = Stub::default();
        *s.logs.lock().unwrap() = vec![log("smoke_sensor_status", json!("alarm"), NOW - 5 * MIN), log("battery_state", json!("low"), NOW - 2 * MIN)];
        let stored = vec![
            ("smoke_alarm".to_string(), 1.0, NOW - 5 * MIN),
            ("smoke_last_alarm_at".to_string(), (NOW - 5 * MIN) as f64, NOW - 4 * MIN),
            ("battery_voltage".to_string(), 3.0, NOW),
        ];
        let resume = AlarmResume::from_stored(&SMOKE_PROFILE, &stored);
        assert_eq!(resume.last_event_at, Some(NOW - 5 * MIN));
        assert_eq!(resume.last_alarm_at.get("smoke_alarm"), Some(&(NOW - 5 * MIN)));
        let mut l = AlarmLog::new(&SMOKE_PROFILE, resume);
        let (out, res) = poll(&mut l, &s, NOW).await;
        res.unwrap();
        assert_eq!(s.asked.lock().unwrap()[0].0, NOW - 5 * MIN - OVERLAP_MS);
        // Only the battery report is new; no status read, no alarm counted again.
        assert_eq!(out, vec![(NOW - 2 * MIN, "smoke_battery".to_string(), 1.0)]);
        assert_eq!(*s.status_calls.lock().unwrap(), 0);
    }

    #[tokio::test]
    async fn a_failed_poll_keeps_the_cursor_and_the_next_one_catches_up() {
        let s = Stub::default();
        let mut l = AlarmLog::new(&SMOKE_PROFILE, AlarmResume { last_event_at: Some(NOW - 60 * MIN), last_alarm_at: BTreeMap::new() });
        *s.fail_logs.lock().unwrap() = true;
        let (_, res) = poll(&mut l, &s, NOW).await;
        assert!(res.is_err());
        assert_eq!(l.cursor(NOW + 10 * MIN), NOW - 60 * MIN - OVERLAP_MS);
        *s.fail_logs.lock().unwrap() = false;
        s.logs.lock().unwrap().push(log("smoke_sensor_status", json!("alarm"), NOW - 3 * MIN));
        let (out, res) = poll(&mut l, &s, NOW + 10 * MIN).await;
        res.unwrap();
        assert_eq!(s.asked.lock().unwrap()[1].0, NOW - 60 * MIN - OVERLAP_MS);
        assert_eq!(metric(&out, "smoke_last_alarm_at").iter().filter(|x| x.2 != 0.0).count(), 1);
    }

    #[tokio::test]
    async fn gas_and_co_alarms_each_bump_their_own_time_and_online_is_checked_hourly() {
        let s = Stub::default();
        *s.online.lock().unwrap() = true;
        *s.logs.lock().unwrap() = vec![
            log("gas_sensor_status", json!("alarm"), NOW - 9 * MIN),
            log("gas_sensor_value", json!("22"), NOW - 9 * MIN),
            log("gas_sensor_status", json!("alarm"), NOW - 6 * MIN),
            log("co_state", json!("alarm"), NOW - 4 * MIN),
            log("fault", json!("0"), NOW - 4 * MIN),
        ];
        let mut l = AlarmLog::new(&GAS_PROFILE, AlarmResume { last_event_at: Some(NOW - 60 * MIN), last_alarm_at: BTreeMap::new() });
        let (out, res) = poll(&mut l, &s, NOW).await;
        res.unwrap();
        assert_eq!(metric(&out, "gas_level")[0].2, 22.0);
        assert_eq!(metric(&out, "gas_fault")[0].2, 0.0);
        // One bump per kind of alarm, with the newest alarm's time.
        assert_eq!(metric(&out, "gas_last_alarm_at"), [&(NOW, "gas_last_alarm_at".to_string(), 0.0), &(NOW, "gas_last_alarm_at".to_string(), (NOW - 6 * MIN) as f64)]);
        assert_eq!(metric(&out, "co_last_alarm_at")[1].2, (NOW - 4 * MIN) as f64);
        assert_eq!(metric(&out, "gas_online"), [&(NOW, "gas_online".to_string(), 1.0)]);
        // Within the hour: no online call; after it: one, offline this time.
        poll(&mut l, &s, NOW + 30 * MIN).await.1.unwrap();
        assert_eq!(*s.online_calls.lock().unwrap(), 1);
        *s.online.lock().unwrap() = false;
        let (out, _) = poll(&mut l, &s, NOW + 61 * MIN).await;
        assert_eq!(*s.online_calls.lock().unwrap(), 2);
        assert_eq!(metric(&out, "gas_online")[0].2, 0.0);
    }

    #[tokio::test]
    async fn a_detector_that_never_alarmed_gets_a_0_baseline_once_so_a_change_rule_sees_its_first_alarm() {
        let s = Stub::default();
        let mut l = AlarmLog::new(&GAS_PROFILE, AlarmResume { last_event_at: Some(NOW - 60 * MIN), last_alarm_at: BTreeMap::new() });
        let (out, _) = poll(&mut l, &s, NOW).await;
        assert_eq!(metric(&out, "gas_last_alarm_at"), [&(NOW, "gas_last_alarm_at".to_string(), 0.0)]);
        assert_eq!(metric(&out, "co_last_alarm_at"), [&(NOW, "co_last_alarm_at".to_string(), 0.0)]);
        let (out, _) = poll(&mut l, &s, NOW + 10 * MIN).await;
        assert!(metric(&out, "gas_last_alarm_at").is_empty());
        // With an alarm already stored, no baseline.
        let known = BTreeMap::from([("gas_alarm".to_string(), NOW - MIN), ("co_alarm".to_string(), NOW - MIN)]);
        let mut l = AlarmLog::new(&GAS_PROFILE, AlarmResume { last_event_at: Some(NOW - 60 * MIN), last_alarm_at: known });
        let (out, _) = poll(&mut l, &s, NOW).await;
        assert!(metric(&out, "gas_last_alarm_at").is_empty() && metric(&out, "co_last_alarm_at").is_empty());
    }

    #[test]
    fn the_cursor_never_goes_back_more_than_7_days() {
        let l = AlarmLog::new(&GAS_PROFILE, AlarmResume { last_event_at: Some(NOW - 30 * 24 * 60 * MIN), last_alarm_at: BTreeMap::new() });
        assert_eq!(l.cursor(NOW), NOW - FIRST_LOOKBACK_MS);
    }
}

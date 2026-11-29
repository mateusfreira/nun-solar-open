//! FSolar cloud collector: polls a plant's energy flow plus one snapshot per
//! inverter, and publishes one batch per poll.

use std::collections::BTreeMap;
use std::time::Duration;

use chrono::{Datelike, Offset, TimeZone};
use chrono_tz::Tz;
use nunsolar_collector_common::{now_ms, r, send, Reading, Sink};
use serde_json::Value;

use crate::cloud::CloudApi;

/// Refresh the plant's inverter list this often (a new inverter is rare).
const DEVICE_LIST_TTL_MS: i64 = 6 * 60 * 60 * 1000;

fn tz(name: &str) -> Tz {
    name.parse().unwrap_or(chrono_tz::America::Sao_Paulo)
}

/// YYYY-MM-DD of `epoch_ms` in `timezone` (the snapshot endpoint wants the plant's local date).
pub fn local_date_str(epoch_ms: i64, timezone: &str) -> String {
    let t = tz(timezone).timestamp_millis_opt(epoch_ms).single().unwrap_or_else(|| tz(timezone).timestamp_millis_opt(0).unwrap());
    format!("{:04}-{:02}-{:02}", t.year(), t.month(), t.day())
}

fn utc_offset_ms(timezone: &str, epoch_ms: i64) -> i64 {
    let z = tz(timezone);
    z.timestamp_millis_opt(epoch_ms).single().map_or(0, |t| t.offset().fix().local_minus_utc() as i64 * 1000)
}

/// The cloud's `dataTime` is the plant's wall-clock time encoded as if it were
/// in Asia/Shanghai; this rebuilds the real epoch for the plant timezone.
pub fn reinterpret_timestamp(epoch_ms: i64, from_tz: &str, to_tz: &str) -> i64 {
    epoch_ms + (utc_offset_ms(from_tz, epoch_ms) - utc_offset_ms(to_tz, epoch_ms))
}

/// `parseFloat(String(v))`, None for null/empty/non-numeric.
fn num(v: Option<&Value>) -> Option<f64> {
    let s = match v? {
        Value::Null => return None,
        Value::Number(n) => return n.as_f64(),
        Value::String(s) => s.clone(),
        other => other.to_string(),
    };
    let s = s.trim();
    let end = s
        .char_indices()
        .find(|(i, c)| !(c.is_ascii_digit() || *c == '.' || (*i == 0 && (*c == '-' || *c == '+')) || *c == 'e' || *c == 'E'))
        .map_or(s.len(), |(i, _)| i);
    let mut t = &s[..end];
    while !t.is_empty() {
        if let Ok(x) = t.parse::<f64>() {
            return x.is_finite().then_some(x);
        }
        t = &t[..t.len() - 1];
    }
    None
}

/// Per-inverter metrics (suffix `_<n>` in sorted serial order) plus plant
/// aggregates: max of temperatures and load, sum of battery current.
pub fn snapshot_readings(snapshots: &[Option<Value>]) -> Vec<Reading> {
    let mut out = vec![];
    let mut agg: BTreeMap<&str, Vec<f64>> = BTreeMap::new();
    for (i, s) in snapshots.iter().enumerate() {
        let Some(s) = s else { continue };
        for (metric, field, unit) in [
            ("inverter_temperature", "devTempMax", "C"),
            ("inverter_stage_temperature", "tempMax", "C"),
            ("battery_current", "emsCurrent", "A"),
            ("load_percent", "loadPercent", "%"),
        ] {
            if let Some(v) = num(s.get(field)) {
                out.push(r(&format!("{metric}_{}", i + 1), v, unit));
                agg.entry(metric).or_default().push(v);
            }
        }
    }
    let max = |m: &str| agg.get(m).map(|v| v.iter().cloned().fold(f64::NEG_INFINITY, f64::max));
    let sum = |m: &str| agg.get(m).map(|v| v.iter().sum::<f64>());
    for (metric, value, unit) in [
        ("inverter_temperature", max("inverter_temperature"), "C"),
        ("inverter_stage_temperature", max("inverter_stage_temperature"), "C"),
        ("battery_current", sum("battery_current"), "A"),
        ("load_percent", max("load_percent"), "%"),
    ] {
        if let Some(v) = value {
            out.push(r(metric, v, unit));
        }
    }
    out
}

/// Plant readings from the energy flow (`parseFloat(v ?? '0') || 0`).
pub fn energy_flow_readings(d: &Value) -> Vec<Reading> {
    let n = |k: &str| num(d.get(k)).unwrap_or(0.0);
    let total_voltage = n("emsVoltage");
    // emsVoltage is the bus of two packs in series: report per-pack voltage.
    let battery_voltage = if total_voltage > 80.0 { total_voltage / 2.0 } else { total_voltage };
    let ems_power = n("emsPower");
    vec![
        r("pv_power", n("pvTotalPower"), "W"),
        r("battery_soc", n("emsSoc"), "%"),
        r("battery_voltage", battery_voltage, "V"),
        r("battery_power", ems_power, "W"),
        r("battery_charge_power", if ems_power > 0.0 { ems_power } else { 0.0 }, "W"),
        r("battery_discharge_power", if ems_power < 0.0 { ems_power.abs() } else { 0.0 }, "W"),
        // Felicity reports this one in W (negative = discharging), kept as-is.
        r("battery_charge_current", n("batteryCharging"), "W"),
        r("ac_output_power", n("acTotalOutActPower"), "W"),
        r("grid_input_power", n("acTtlInPower"), "W"),
        r("grid_meter_power", n("meterPower"), "W"),
        r("gen_power", n("genPower"), "W"),
        r("smart_load_power", n("smartLoadTotalPower"), "W"),
        r("total_output_power", n("totalOutPutPower"), "W"),
        r("ct_power", n("ctPower"), "W"),
    ]
}

/// The timestamp of an energy-flow sample: seconds or ms, Shanghai-encoded,
/// reinterpreted to the plant timezone, never in the future.
pub fn sample_timestamp(data: &Value, timezone: &str, now: i64) -> i64 {
    let raw = data.get("dataTime").and_then(Value::as_f64).filter(|t| *t != 0.0);
    let ts = match raw {
        Some(t) => {
            let ms = if t < 10_000_000_000.0 { t * 1000.0 } else { t } as i64;
            reinterpret_timestamp(ms, "Asia/Shanghai", timezone)
        }
        None => now,
    };
    if ts > now {
        tracing::warn!(computed = ts, now, "FSolar timestamp in the future, clamping to now");
        now
    } else {
        ts
    }
}

pub struct CloudCollector<C: CloudApi> {
    pub client: C,
    pub device_id: String,
    pub plant_id: String,
    pub poll_interval: Duration,
    pub timezone: String,
    device_sns: Vec<String>,
    device_sns_at: i64,
    snapshot_warned: bool,
    consecutive_errors: u32,
}

impl<C: CloudApi> CloudCollector<C> {
    pub fn new(client: C, device_id: &str, plant_id: &str, poll_interval: Duration, timezone: &str) -> Self {
        CloudCollector {
            client,
            device_id: device_id.into(),
            plant_id: plant_id.into(),
            poll_interval,
            timezone: timezone.into(),
            device_sns: vec![],
            device_sns_at: i64::MIN / 2,
            snapshot_warned: false,
            consecutive_errors: 0,
        }
    }

    /// Every inverter's snapshot; a failing inverter is skipped (None).
    async fn collect_snapshots(&mut self, now: i64) -> Vec<Reading> {
        if now - self.device_sns_at > DEVICE_LIST_TTL_MS {
            match self.client.get_plant_device_sns(&self.plant_id).await {
                Ok(sns) => {
                    tracing::info!(device = %self.device_id, inverters = sns.len(), "FSolar plant inverters");
                    self.device_sns = sns;
                    self.device_sns_at = now;
                }
                Err(e) => {
                    tracing::warn!(device = %self.device_id, "FSolar plant device list failed; temperatures skipped this poll: {e:#}");
                    return vec![];
                }
            }
        }
        if self.device_sns.is_empty() {
            return vec![];
        }
        let date = local_date_str(now, &self.timezone);
        let client = &self.client;
        let results = futures_util::future::join_all(self.device_sns.iter().map(|sn| client.get_device_snapshot(sn, &date))).await;
        let mut snapshots = vec![];
        for (sn, res) in self.device_sns.iter().zip(results) {
            match res {
                Ok(v) => snapshots.push(Some(v)),
                Err(e) => {
                    if !self.snapshot_warned {
                        self.snapshot_warned = true;
                        tracing::warn!(device = %self.device_id, sn, "FSolar device snapshot failed (temperatures unavailable): {e:#}");
                    }
                    snapshots.push(None);
                }
            }
        }
        if snapshots.iter().any(Option::is_some) {
            self.snapshot_warned = false;
        }
        snapshot_readings(&snapshots)
    }

    /// One poll: the batch to publish, or the error.
    pub async fn poll(&mut self) -> anyhow::Result<(i64, Vec<Reading>)> {
        let data = self.client.get_energy_flow(&self.plant_id).await?;
        let now = now_ms();
        let ts = sample_timestamp(&data, &self.timezone, now);
        if now - ts > 600_000 {
            tracing::warn!(device = %self.device_id, age_min = (now - ts) / 60_000, "FSolar data is stale (inverter may be offline)");
        }
        let mut readings = energy_flow_readings(&data);
        readings.extend(self.collect_snapshots(now).await);
        Ok((ts, readings))
    }

    /// Delay before the next poll after an error (rate limits, code 996, back off harder).
    fn backoff(&self, err: &anyhow::Error) -> Duration {
        if format!("{err:#}").contains("996") {
            let ms = self.poll_interval.as_millis() as f64 * 2f64.powi(self.consecutive_errors as i32);
            Duration::from_millis(ms.min(300_000.0) as u64)
        } else {
            self.poll_interval
        }
    }

    pub async fn run(mut self, sink: Sink) -> anyhow::Result<()> {
        self.client.ensure_authenticated().await?;
        tracing::info!(device = %self.device_id, plant = %self.plant_id, "FSolar cloud collector started");
        loop {
            let delay = match self.poll().await {
                Ok((ts, readings)) => {
                    send(&sink, &self.device_id, ts, readings)?;
                    self.consecutive_errors = 0;
                    self.poll_interval
                }
                Err(e) => {
                    self.consecutive_errors += 1;
                    let d = self.backoff(&e);
                    tracing::error!(device = %self.device_id, next_retry_ms = d.as_millis() as u64, "FSolar cloud poll failed: {e:#}");
                    d
                }
            };
            tokio::time::sleep(delay).await;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::Mutex;

    fn snap(dev: Option<&str>, stage: Option<&str>, cur: Option<&str>, load: Option<&str>) -> Value {
        json!({"dataTime": 0, "devTempMax": dev, "tempMax": stage, "emsCurrent": cur, "loadPercent": load})
    }

    fn by_name(rs: &[Reading]) -> BTreeMap<String, (f64, Option<String>)> {
        rs.iter().map(|r| (r.metric_name.clone(), (r.value, r.unit.clone()))).collect()
    }

    #[test]
    fn per_inverter_values_and_aggregates() {
        let r = snapshot_readings(&[
            Some(snap(Some("43"), Some("62"), Some("-44"), Some("52"))),
            Some(snap(Some("37"), Some("35"), Some("-2"), Some("3"))),
        ]);
        let b = by_name(&r);
        assert_eq!(b["inverter_temperature_1"], (43.0, Some("C".into())));
        assert_eq!(b["inverter_temperature_2"].0, 37.0);
        assert_eq!(b["inverter_stage_temperature_1"].0, 62.0);
        assert_eq!(b["inverter_stage_temperature_2"].0, 35.0);
        assert_eq!(b["battery_current_1"].0, -44.0);
        assert_eq!(b["load_percent_2"].0, 3.0);
        assert_eq!(b["inverter_temperature"], (43.0, Some("C".into())));
        assert_eq!(b["inverter_stage_temperature"].0, 62.0);
        assert_eq!(b["battery_current"], (-46.0, Some("A".into())));
        assert_eq!(b["load_percent"].0, 52.0);
    }

    #[test]
    fn skips_nulls_and_failed_inverters_keeping_indexes() {
        let r = snapshot_readings(&[None, Some(snap(Some("40"), None, Some("abc"), None))]);
        assert_eq!(r, vec![r_("inverter_temperature_2", 40.0, "C"), r_("inverter_temperature", 40.0, "C")]);
        assert!(snapshot_readings(&[None, None]).is_empty());
    }

    fn r_(m: &str, v: f64, u: &str) -> Reading {
        r(m, v, u)
    }

    #[test]
    fn local_date() {
        // 2026-11-04T02:30Z is still 2026-11-03 in São Paulo (UTC-3)
        let t = chrono::Utc.with_ymd_and_hms(2026, 11, 4, 2, 30, 0).unwrap().timestamp_millis();
        assert_eq!(local_date_str(t, "America/Sao_Paulo"), "2026-11-03");
        assert_eq!(local_date_str(t, "UTC"), "2026-11-04");
    }

    #[test]
    fn shanghai_encoded_time_is_reinterpreted() {
        // 06:55 at a São Paulo plant arrives as 06:55 Shanghai (22:55 UTC the day before);
        // the real instant is 09:55 UTC.
        let encoded = chrono::Utc.with_ymd_and_hms(2026, 3, 9, 22, 55, 0).unwrap().timestamp_millis();
        let real = chrono::Utc.with_ymd_and_hms(2026, 3, 10, 9, 55, 0).unwrap().timestamp_millis();
        assert_eq!(reinterpret_timestamp(encoded, "Asia/Shanghai", "America/Sao_Paulo"), real);
        // seconds are accepted, and future times are clamped
        let d = json!({"dataTime": encoded / 1000});
        assert_eq!(sample_timestamp(&d, "America/Sao_Paulo", real + 60_000), real);
        assert_eq!(sample_timestamp(&d, "America/Sao_Paulo", real - 1), real - 1);
        assert_eq!(sample_timestamp(&json!({}), "UTC", 5), 5);
    }

    #[test]
    fn energy_flow_mapping() {
        let b = by_name(&energy_flow_readings(&flow()));
        assert_eq!(b["pv_power"].0, 900.0);
        assert_eq!(b["battery_soc"], (65.0, Some("%".into())));
        assert_eq!(b["battery_voltage"].0, 49.0);
        assert_eq!(b["battery_power"].0, -2000.0);
        assert_eq!(b["battery_charge_power"].0, 0.0);
        assert_eq!(b["battery_discharge_power"].0, 2000.0);
        assert_eq!(b["battery_charge_current"], (-2000.0, Some("W".into())));
        assert_eq!(b["ac_output_power"].0, 2600.0);
        assert_eq!(b.len(), 14);
        let dual = by_name(&energy_flow_readings(&json!({"emsVoltage": "104.2", "emsPower": "300"})));
        assert_eq!(dual["battery_voltage"].0, 52.1);
        assert_eq!(dual["battery_charge_power"].0, 300.0);
        assert_eq!(dual["pv_power"].0, 0.0);
    }

    fn flow() -> Value {
        json!({"plantId":"p","pvTotalPower":"900","emsSoc":"65","emsSoc2":"0","battSoc":"0","bmsState":null,"emsVoltage":"49","emsVoltage2":"0",
            "emsPower":"-2000","bmsPower":"0","batteryCharging":"-2000","batteryCharging2":"0","batteryDischarge":"-2000","batteryDischarge2":"0",
            "acTotalOutActPower":"2600","acTtlInPower":"0","genPower":"0","meterPower":"0","smartLoadTotalPower":"0","deviceStatus":"NM",
            "faultStatus":0,"dataTime": now_ms() - 60_000,"totalOutPutPower":"0","ctPower":"0"})
    }

    #[derive(Default)]
    struct Fake {
        sns: Vec<String>,
        fail_snapshots: bool,
        sns_calls: AtomicUsize,
        snap_calls: Mutex<Vec<(String, String)>>,
    }

    impl CloudApi for Fake {
        async fn ensure_authenticated(&self) -> anyhow::Result<()> {
            Ok(())
        }
        async fn get_energy_flow(&self, _p: &str) -> anyhow::Result<Value> {
            Ok(flow())
        }
        async fn get_plant_device_sns(&self, _p: &str) -> anyhow::Result<Vec<String>> {
            self.sns_calls.fetch_add(1, Ordering::SeqCst);
            Ok(self.sns.clone())
        }
        async fn get_device_snapshot(&self, sn: &str, date: &str) -> anyhow::Result<Value> {
            self.snap_calls.lock().unwrap().push((sn.into(), date.into()));
            if self.fail_snapshots {
                anyhow::bail!("996 rate limited");
            }
            Ok(if sn == "SN-A" { snap(Some("43"), Some("62"), Some("-44"), None) } else { snap(Some("37"), Some("35"), Some("-2"), None) })
        }
    }

    fn collector(f: Fake) -> CloudCollector<Fake> {
        CloudCollector::new(f, "dev-1", "plant-1", Duration::from_secs(60), "America/Sao_Paulo")
    }

    #[tokio::test]
    async fn merges_flow_and_snapshots_fetching_the_inverter_list_once() {
        let mut c = collector(Fake { sns: vec!["SN-A".into(), "SN-B".into()], ..Default::default() });
        let (_, first) = c.poll().await.unwrap();
        let (_, second) = c.poll().await.unwrap();
        assert!(!second.is_empty());
        let b = by_name(&first);
        for m in ["pv_power", "battery_soc", "inverter_temperature", "inverter_temperature_1", "inverter_temperature_2", "inverter_stage_temperature", "battery_current"] {
            assert!(b.contains_key(m), "{m}");
        }
        assert_eq!(b["inverter_temperature"].0, 43.0);
        assert_eq!(b["battery_current"].0, -46.0);
        assert_eq!(c.client.sns_calls.load(Ordering::SeqCst), 1);
        let calls = c.client.snap_calls.lock().unwrap().clone();
        assert_eq!(calls.len(), 4);
        let d = &calls[0].1;
        assert!(d.len() == 10 && d.as_bytes()[4] == b'-' && d.as_bytes()[7] == b'-', "{d}");
    }

    #[tokio::test]
    async fn plant_readings_survive_failing_snapshots() {
        let mut c = collector(Fake { sns: vec!["SN-A".into()], fail_snapshots: true, ..Default::default() });
        let (_, rs) = c.poll().await.unwrap();
        assert!(rs.iter().any(|r| r.metric_name == "pv_power"));
        assert!(!rs.iter().any(|r| r.metric_name.starts_with("inverter_temperature")));
    }

    #[tokio::test]
    async fn plant_without_listed_inverters() {
        let mut c = collector(Fake::default());
        let (_, rs) = c.poll().await.unwrap();
        assert!(!rs.iter().any(|r| r.metric_name == "inverter_temperature"));
        assert!(c.client.snap_calls.lock().unwrap().is_empty());
    }

    #[test]
    fn rate_limit_backoff() {
        let mut c = collector(Fake::default());
        c.consecutive_errors = 2;
        assert_eq!(c.backoff(&anyhow::anyhow!("FSolar API error: 996 too fast")), Duration::from_secs(240));
        c.consecutive_errors = 5;
        assert_eq!(c.backoff(&anyhow::anyhow!("FSolar API error: 996 too fast")), Duration::from_secs(300));
        assert_eq!(c.backoff(&anyhow::anyhow!("other")), Duration::from_secs(60));
    }
}

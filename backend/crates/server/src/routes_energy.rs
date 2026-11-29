//! Energy Flow page: /api/devices/{id}/soc-estimate (+ /calibrate).
//!
//! Main-bank SOC by counting energy since the last moment the pack was at a
//! known state. The Felicity cloud gives whole volts only, no BMS link, and its
//! own "SOC" is a voltage guess; what it does report usefully is battery power
//! (W, + = charging). So we take the most recent "known point" — the pack
//! reaching its full voltage (100%), sagging to its floor voltage under a light
//! load (the table % for that voltage), or a % read off the batteries' own
//! displays — and integrate charge/discharge energy from there. Charging is
//! derated by `chargeEfficiency` (the inverter's charge figure includes losses
//! that never reach the cells).

use std::collections::HashMap;
use std::sync::Arc;

use axum::extract::{Path, Query};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::routing::{get, post};
use axum::{Extension, Json, Router};
use nunsolar_core::{now_ms, Device};
use nunsolar_store::Store;
use serde::Serialize;
use serde_json::{json, Map, Value};

use crate::app::App;

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
        .route("/api/devices/{id}/soc-estimate", get(soc_estimate))
        .route("/api/devices/{id}/soc-estimate/calibrate", post(calibrate))
}

// ── Configuration ────────────────────────────────────────────────────────

/// LiFePO4 per-cell voltages the anchors default to: 3.6 V = charger
/// absorption (full), 3.2 V = the knee where the flat plateau ends (~20%).
const FULL_V_PER_CELL: f64 = 3.6;
const LOW_V_PER_CELL: f64 = 3.2;
const DEFAULT_LOW_SOC: f64 = 20.0;
pub const DEFAULT_CHARGE_EFFICIENCY: f64 = 0.9;
pub const DEFAULT_LOOKBACK_MS: i64 = 30 * 24 * 3_600_000;
pub const DEFAULT_MAX_GAP_MS: i64 = 30 * 60_000;
/// Light load for the floor anchor: 0.1C, as a fraction of capacity (Wh) per hour.
pub const DEFAULT_LOW_ANCHOR_C_RATE: f64 = 0.1;

#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Manual {
    #[serde(rename = "socPct")]
    pub soc_pct: f64,
    pub timestamp: i64,
}

#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct SocEstimateConfig {
    pub capacity_wh: f64,
    /// Voltage at/above which the pack counts as full.
    pub full_voltage: f64,
    /// Voltage at/below which, while discharging, the pack is at `low_soc`.
    pub low_voltage: f64,
    pub low_soc: f64,
    /// The floor voltage is only a known point under a light load: samples
    /// discharging harder than this (W) are ignored.
    pub low_anchor_max_discharge_w: f64,
    /// Fraction of reported charge energy that lands in the cells (0–1).
    pub charge_efficiency: f64,
    /// A % read off the batteries' own displays, as a known point.
    pub manual: Option<Manual>,
    /// How far back to look for an anchor.
    pub lookback_ms: i64,
    /// A sample is held at most this long when integrating.
    pub max_gap_ms: i64,
}

fn num(v: Option<&Value>) -> Option<f64> {
    match v? {
        Value::Number(n) => n.as_f64(),
        Value::String(s) => s.trim().parse::<f64>().ok(),
        _ => None,
    }
    .filter(|x| x.is_finite())
}

/// `metadata.storage.manualSoc = { socPct, at }`.
fn manual_from(v: Option<&Value>) -> Option<Manual> {
    let o = v?.as_object()?;
    let soc_pct = num(o.get("socPct"))?;
    let timestamp = num(o.get("at"))?;
    ((0.0..=100.0).contains(&soc_pct) && timestamp > 0.0).then_some(Manual { soc_pct, timestamp: timestamp as i64 })
}

fn round2(x: f64) -> f64 {
    (x * 100.0).round() / 100.0
}

/// Anchor/efficiency settings read from the battery device's `metadata.storage`.
pub fn soc_estimate_config_for(storage: &Map<String, Value>) -> Option<SocEstimateConfig> {
    let capacity_wh = num(storage.get("capacityWh")).unwrap_or(0.0);
    if capacity_wh <= 0.0 {
        return None;
    }
    let cells = num(storage.get("cellsSeries")).unwrap_or(0.0);
    let nominal = num(storage.get("nominalVoltage")).filter(|n| *n != 0.0).unwrap_or(48.0);
    let full_default = if cells != 0.0 { round2(cells * FULL_V_PER_CELL) } else { nominal * 1.125 };
    let low_default = if cells != 0.0 { round2(cells * LOW_V_PER_CELL) } else { nominal };
    let get = |k: &str, d: f64| num(storage.get(k)).unwrap_or(d);
    Some(SocEstimateConfig {
        capacity_wh,
        full_voltage: get("fullVoltage", full_default),
        low_voltage: get("lowVoltage", low_default),
        low_soc: get("lowSoc", DEFAULT_LOW_SOC),
        low_anchor_max_discharge_w: get("lowAnchorMaxDischargeW", (capacity_wh * DEFAULT_LOW_ANCHOR_C_RATE).round()).max(0.0),
        charge_efficiency: get("chargeEfficiency", DEFAULT_CHARGE_EFFICIENCY).clamp(0.5, 1.0),
        manual: manual_from(storage.get("manualSoc")),
        lookback_ms: DEFAULT_LOOKBACK_MS,
        max_gap_ms: DEFAULT_MAX_GAP_MS,
    })
}

// ── Maths ────────────────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct SocAnchor {
    /// "full" | "low" | "manual"
    pub kind: &'static str,
    pub timestamp: i64,
    pub voltage: f64,
    pub soc_pct: f64,
}

#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct SocEstimate {
    pub soc_pct: Option<f64>,
    /// "counted" | "none"
    pub source: &'static str,
    pub anchor: Option<SocAnchor>,
    pub charge_wh: f64,
    pub discharge_wh: f64,
    pub charge_efficiency: f64,
    pub capacity_wh: f64,
    pub samples: i64,
    pub last_reading_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub reason: Option<&'static str>,
}

/// Anchor % plus net energy since it, as a % of capacity.
pub fn count_soc(anchor_soc: f64, charge_wh: f64, discharge_wh: f64, capacity_wh: f64, charge_efficiency: f64) -> f64 {
    let net_wh = charge_wh * charge_efficiency - discharge_wh;
    (anchor_soc + (net_wh / capacity_wh) * 100.0).clamp(0.0, 100.0)
}

/// The most recent known point wins (full voltage, floor voltage under light
/// load, or a reading off the battery displays — which wins a tie).
pub fn pick_anchor(full: Option<(i64, f64)>, low: Option<(i64, f64)>, low_soc: f64, manual: Option<&Manual>) -> Option<SocAnchor> {
    let mut candidates = Vec::new();
    if let Some(m) = manual {
        candidates.push(SocAnchor { kind: "manual", timestamp: m.timestamp, voltage: 0.0, soc_pct: m.soc_pct.clamp(0.0, 100.0) });
    }
    if let Some((t, v)) = full {
        candidates.push(SocAnchor { kind: "full", timestamp: t, voltage: v, soc_pct: 100.0 });
    }
    if let Some((t, v)) = low {
        candidates.push(SocAnchor { kind: "low", timestamp: t, voltage: v, soc_pct: low_soc });
    }
    candidates.into_iter().fold(None, |best: Option<SocAnchor>, c| match best {
        Some(b) if c.timestamp <= b.timestamp => Some(b),
        _ => Some(c),
    })
}

// ── Queries (readings table) ─────────────────────────────────────────────

/// Most recent sample of `metric` at or above `min` in [since, until].
pub fn find_last_at_least(store: &Store, device: &str, metric: &str, min: f64, since: i64, until: i64) -> Option<(i64, f64)> {
    store.with_conn(|c| {
        c.query_row(
            "SELECT timestamp, value FROM readings
             WHERE device_id = ?1 AND metric_name = ?2 AND timestamp >= ?3 AND timestamp <= ?4 AND value >= ?5
             ORDER BY timestamp DESC LIMIT 1",
            (device, metric, since, until, min),
            |r| Ok((r.get::<_, i64>(0)?, r.get::<_, f64>(1)?)),
        )
        .ok()
    })
}

/// Most recent sample of `metric` at or below `max` taken while `power_metric`
/// (same batch timestamp) was negative but no harder than `max_discharge_w`:
/// the battery voltage sagging to its floor under a light discharge.
#[allow(clippy::too_many_arguments)]
pub fn find_last_at_most_while_discharging(
    store: &Store,
    device: &str,
    metric: &str,
    max: f64,
    power_metric: &str,
    since: i64,
    until: i64,
    max_discharge_w: f64,
) -> Option<(i64, f64)> {
    store.with_conn(|c| {
        c.query_row(
            "SELECT v.timestamp, v.value FROM readings v
             JOIN readings p ON p.device_id = v.device_id AND p.timestamp = v.timestamp AND p.metric_name = ?1
             WHERE v.device_id = ?2 AND v.metric_name = ?3 AND v.timestamp >= ?4 AND v.timestamp <= ?5 AND v.value > 0 AND v.value <= ?6
               AND p.value < 0 AND p.value >= ?7
             ORDER BY v.timestamp DESC LIMIT 1",
            (power_metric, device, metric, since, until, max, -max_discharge_w),
            |r| Ok((r.get::<_, i64>(0)?, r.get::<_, f64>(1)?)),
        )
        .ok()
    })
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Energy {
    pub charge_wh: f64,
    pub discharge_wh: f64,
    pub samples: i64,
    pub last_timestamp: Option<i64>,
}

/// Energy moved since `since` from a signed power metric (W, + = charging):
/// sample-and-hold, each sample held until the next one but never longer than
/// `max_gap_ms` (a data outage does not count as hours of charging).
pub fn sum_energy_since(store: &Store, device: &str, power_metric: &str, since: i64, max_gap_ms: i64, until: i64) -> Energy {
    store.with_conn(|c| {
        c.query_row(
            "WITH s AS (
               SELECT value, timestamp,
                 MIN(LEAD(timestamp) OVER (ORDER BY timestamp) - timestamp, ?1) / 3600000.0 AS dt
               FROM readings
               WHERE device_id = ?2 AND metric_name = ?3 AND timestamp >= ?4 AND timestamp <= ?5
             )
             SELECT
               COALESCE(SUM(CASE WHEN value > 0 THEN value * dt END), 0),
               COALESCE(SUM(CASE WHEN value < 0 THEN -value * dt END), 0),
               COUNT(*),
               MAX(timestamp)
             FROM s",
            (max_gap_ms, device, power_metric, since, until),
            |r| {
                Ok(Energy {
                    charge_wh: r.get::<_, f64>(0)?,
                    discharge_wh: r.get::<_, f64>(1)?,
                    samples: r.get::<_, i64>(2)?,
                    last_timestamp: r.get::<_, Option<i64>>(3)?,
                })
            },
        )
        .unwrap_or(Energy { charge_wh: 0.0, discharge_wh: 0.0, samples: 0, last_timestamp: None })
    })
}

/// The estimate as of `now` (a replayed moment never sees anchors or energy from its future).
pub fn estimate_battery_soc(store: &Store, inverter_id: &str, cfg: &SocEstimateConfig, now: i64) -> SocEstimate {
    let since = now - cfg.lookback_ms;
    let full = find_last_at_least(store, inverter_id, "battery_voltage", cfg.full_voltage, since, now);
    let low = find_last_at_most_while_discharging(
        store,
        inverter_id,
        "battery_voltage",
        cfg.low_voltage,
        "battery_power",
        since,
        now,
        cfg.low_anchor_max_discharge_w,
    );
    let manual = cfg.manual.as_ref().filter(|m| m.timestamp >= since && m.timestamp <= now);
    let anchor = pick_anchor(full, low, cfg.low_soc, manual);
    let base = |anchor: Option<SocAnchor>| SocEstimate {
        soc_pct: None,
        source: "none",
        anchor,
        charge_wh: 0.0,
        discharge_wh: 0.0,
        charge_efficiency: cfg.charge_efficiency,
        capacity_wh: cfg.capacity_wh,
        samples: 0,
        last_reading_at: None,
        reason: None,
    };
    let Some(a) = anchor else {
        return SocEstimate { reason: Some("no-anchor"), ..base(None) };
    };
    let e = sum_energy_since(store, inverter_id, "battery_power", a.timestamp, cfg.max_gap_ms, now);
    if e.samples == 0 {
        // A reading off the battery displays is a value in itself until the next sample arrives.
        if a.kind == "manual" {
            return SocEstimate { soc_pct: Some(a.soc_pct), source: "counted", ..base(Some(a)) };
        }
        return SocEstimate { reason: Some("no-readings"), ..base(Some(a)) };
    }
    SocEstimate {
        soc_pct: Some(count_soc(a.soc_pct, e.charge_wh, e.discharge_wh, cfg.capacity_wh, cfg.charge_efficiency)),
        source: "counted",
        charge_wh: e.charge_wh,
        discharge_wh: e.discharge_wh,
        samples: e.samples,
        last_reading_at: e.last_timestamp,
        ..base(Some(a))
    }
}

// ── Handlers ─────────────────────────────────────────────────────────────

fn error(status: u16, msg: &str) -> Response {
    (StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), Json(json!({ "error": msg }))).into_response()
}

fn internal(e: impl std::fmt::Display) -> Response {
    tracing::error!("soc-estimate failed: {e}");
    error(500, "Internal server error")
}

fn metadata_of(device: &Device) -> Map<String, Value> {
    device.metadata.as_ref().and_then(Value::as_object).cloned().unwrap_or_default()
}

fn inverter_of(device: &Device, meta: &Map<String, Value>) -> String {
    meta.get("linkedInverterId").and_then(Value::as_str).map(str::to_string).unwrap_or_else(|| device.id.clone())
}

fn merge(a: Value, b: Value) -> Value {
    match (a, b) {
        (Value::Object(mut x), Value::Object(y)) => {
            x.extend(y);
            Value::Object(x)
        }
        (a, _) => a,
    }
}

/// `:id` is the battery device (metadata.role = "battery", linked to the inverter whose readings we count).
async fn soc_estimate(Extension(app): Extension<Arc<App>>, Path(id): Path<String>, Query(q): Query<HashMap<String, String>>) -> Response {
    let device = match app.store.device(&id) {
        Ok(Some(d)) => d,
        Ok(None) => return error(404, "Device not found"),
        Err(e) => return internal(e),
    };
    let meta = metadata_of(&device);
    let inverter_id = inverter_of(&device, &meta);
    let storage = meta.get("storage").and_then(Value::as_object).cloned().unwrap_or_default();
    let Some(mut cfg) = soc_estimate_config_for(&storage) else {
        return error(400, "Battery has no metadata.storage.capacityWh");
    };
    if let Some(days) = q.get("days").and_then(|d| d.trim().parse::<f64>().ok()).filter(|d| *d > 0.0) {
        cfg.lookback_ms = (days.min(365.0) * 24.0 * 3_600_000.0) as i64;
    }
    // Replay: count up to that moment instead of now.
    let at = crate::routes::parse_at(q.get("at").map(String::as_str)).unwrap_or_else(now_ms);
    let est = estimate_battery_soc(&app.store, &inverter_id, &cfg, at);
    let head = json!({ "deviceId": device.id, "inverterId": inverter_id, "config": cfg });
    Json(merge(head, serde_json::to_value(est).unwrap_or(Value::Null))).into_response()
}

/// Calibrate from the batteries' own displays: `{ socPct }` (one value) or
/// `{ readings: [49, 43, 46, 48] }` (one per pack in parallel — equal packs, so
/// the bank is their mean), optional `at` (ms, default now).
async fn calibrate(Extension(app): Extension<Arc<App>>, Path(id): Path<String>, body: Option<Json<Value>>) -> Response {
    let device = match app.store.device(&id) {
        Ok(Some(d)) => d,
        Ok(None) => return error(404, "Device not found"),
        Err(e) => return internal(e),
    };
    let body = body.map(|Json(b)| b).unwrap_or(Value::Null);
    match calibrate_device(&app.store, &device, &body, now_ms()) {
        Ok(v) => Json(v).into_response(),
        Err((status, msg)) => error(status, msg),
    }
}

/// Stores `metadata.storage.manualSoc` and answers with the estimate counted from it.
pub fn calibrate_device(store: &Store, device: &Device, body: &Value, now: i64) -> Result<Value, (u16, &'static str)> {
    let list: Vec<f64> = match (body.get("readings").and_then(Value::as_array), body.get("socPct")) {
        (Some(arr), _) => arr.iter().map(|v| num(Some(v)).unwrap_or(f64::NAN)).collect(),
        (None, Some(v)) if !v.is_null() => vec![num(Some(v)).unwrap_or(f64::NAN)],
        _ => vec![],
    };
    if list.is_empty() || list.iter().any(|v| !v.is_finite() || *v < 0.0 || *v > 100.0) {
        return Err((400, "Give socPct (0–100) or readings: [0–100, …]"));
    }
    let at = match body.get("at") {
        Some(v) if !v.is_null() => num(Some(v)).map(|x| x as i64).unwrap_or(0),
        _ => now,
    };
    if at <= 0 || at > now + 60_000 {
        return Err((400, "at must be a past timestamp (ms)"));
    }
    let soc_pct = (list.iter().sum::<f64>() / list.len() as f64 * 10.0).round() / 10.0;
    let mut meta = metadata_of(device);
    let mut storage = meta.get("storage").and_then(Value::as_object).cloned().unwrap_or_default();
    let mut manual = json!({ "socPct": soc_pct, "at": at });
    if list.len() > 1 {
        manual["readings"] = json!(list);
    }
    storage.insert("manualSoc".into(), manual.clone());
    meta.insert("storage".into(), Value::Object(storage.clone()));
    let updated = Device { metadata: Some(Value::Object(meta.clone())), ..device.clone() };
    store.upsert_device(&updated).map_err(|e| {
        tracing::error!("calibrate failed: {e:#}");
        (500, "Internal server error")
    })?;
    let inverter_id = inverter_of(device, &meta);
    let head = json!({ "deviceId": device.id, "manualSoc": manual });
    Ok(match soc_estimate_config_for(&storage) {
        Some(cfg) => merge(head, serde_json::to_value(estimate_battery_soc(store, &inverter_id, &cfg, now)).unwrap_or(Value::Null)),
        None => head,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use nunsolar_core::{Reading, ReadingBatch};

    const INV: &str = "inverter-1";
    const MIN: i64 = 60_000;
    const HOUR: i64 = 60 * MIN;
    const T0: i64 = 1_700_000_000_000;

    /// The real main bank: 4 × 15S 100 Ah = 19.2 kWh, full at 54 V, floor 48 V ≈ 20%.
    fn cfg() -> SocEstimateConfig {
        SocEstimateConfig {
            capacity_wh: 19200.0,
            full_voltage: 54.0,
            low_voltage: 48.0,
            low_soc: 20.0,
            charge_efficiency: 0.9,
            low_anchor_max_discharge_w: 1920.0,
            manual: None,
            lookback_ms: 30 * 24 * HOUR,
            max_gap_ms: 30 * MIN,
        }
    }

    fn sample(store: &Store, ts: i64, voltage: f64, power: f64) {
        store
            .insert_batch(&ReadingBatch {
                device_id: INV.into(),
                timestamp: ts,
                readings: vec![Reading::new("battery_voltage", voltage, Some("V")), Reading::new("battery_power", power, Some("W"))],
            })
            .unwrap();
    }

    /// `hours` of a steady state, one sample per minute, starting at `from`; returns the end time.
    fn steady(store: &Store, from: i64, hours: f64, voltage: f64, power: f64) -> i64 {
        let end = from + (hours * HOUR as f64) as i64;
        let mut t = from;
        while t < end {
            sample(store, t, voltage, power);
            t += MIN;
        }
        end
    }

    /// Sample-and-hold: the last sample of a block is held into the next one, so sums are off by ≤ one sample.
    fn near(got: f64, want: f64, tol: f64) {
        assert!((got - want).abs() <= tol, "{got} ≈ {want} (±{tol})");
    }

    fn close0(got: f64, want: f64) {
        assert!((got - want).abs() < 0.5, "{got} ≈ {want}");
    }

    #[test]
    fn count_soc_adds_derated_charge_and_subtracts_discharge() {
        assert_eq!(count_soc(100.0, 0.0, 9600.0, 19200.0, 0.9), 50.0);
        assert!((count_soc(20.0, 10000.0, 1000.0, 19200.0, 0.9) - (20.0 + (9000.0 - 1000.0) / 192.0)).abs() < 1e-5);
        assert_eq!(count_soc(20.0, 100000.0, 0.0, 19200.0, 0.9), 100.0);
        assert_eq!(count_soc(20.0, 0.0, 100000.0, 19200.0, 0.9), 0.0);
    }

    #[test]
    fn pick_anchor_uses_the_more_recent_known_point() {
        let a = pick_anchor(Some((10, 54.0)), Some((20, 48.0)), 20.0, None).unwrap();
        assert_eq!((a.kind, a.soc_pct, a.voltage), ("low", 20.0, 48.0));
        let a = pick_anchor(Some((30, 54.0)), Some((20, 48.0)), 20.0, None).unwrap();
        assert_eq!((a.kind, a.soc_pct), ("full", 100.0));
        assert_eq!(pick_anchor(None, None, 20.0, None), None);
        let a = pick_anchor(None, Some((5, 47.0)), 25.0, None).unwrap();
        assert_eq!((a.kind, a.soc_pct), ("low", 25.0));
        // A reading off the displays wins a tie.
        let m = Manual { soc_pct: 46.5, timestamp: 30 };
        assert_eq!(pick_anchor(Some((30, 54.0)), None, 20.0, Some(&m)).unwrap().kind, "manual");
    }

    #[test]
    fn replaying_a_past_moment_ignores_anchors_and_energy_after_it() {
        let s = Store::open_in_memory().unwrap();
        let t = steady(&s, T0, 1.0, 54.0, 300.0);
        let night = steady(&s, t, 10.0, 49.0, -960.0);
        let t = steady(&s, night, 2.0, 54.0, 200.0);
        let live = estimate_battery_soc(&s, INV, &cfg(), t);
        assert_eq!(live.anchor.as_ref().unwrap().kind, "full");
        close0(live.soc_pct.unwrap(), 100.0);
        let r = estimate_battery_soc(&s, INV, &cfg(), night - MIN);
        assert_eq!(r.anchor.as_ref().unwrap().timestamp, T0 + HOUR - MIN);
        assert_eq!(r.last_reading_at, Some(night - MIN));
        near(r.discharge_wh, 9600.0, 60.0);
        close0(r.soc_pct.unwrap(), 50.0);
    }

    #[test]
    fn counts_down_from_the_last_time_the_pack_reached_full_voltage() {
        let s = Store::open_in_memory().unwrap();
        let t = steady(&s, T0, 1.0, 54.0, 300.0);
        let t = steady(&s, t, 10.0, 49.0, -960.0);
        let r = estimate_battery_soc(&s, INV, &cfg(), t);
        assert_eq!(r.source, "counted");
        let a = r.anchor.unwrap();
        assert_eq!((a.kind, a.soc_pct, a.voltage, a.timestamp), ("full", 100.0, 54.0, T0 + HOUR - MIN));
        near(r.discharge_wh, 9600.0, 60.0);
        close0(r.soc_pct.unwrap(), 50.0);
    }

    #[test]
    fn derates_charging_by_the_efficiency_and_clamps_at_100() {
        let s = Store::open_in_memory().unwrap();
        let t = steady(&s, T0, 1.0, 54.0, 100.0);
        let t = steady(&s, t, 4.0, 49.0, -1200.0);
        let t = steady(&s, t, 2.0, 50.0, 1600.0);
        let r = estimate_battery_soc(&s, INV, &cfg(), t);
        near(r.charge_wh, 3200.0, 60.0);
        close0(r.soc_pct.unwrap(), 75.0 + 2880.0 / 192.0);
        let full_eff = SocEstimateConfig { charge_efficiency: 1.0, ..cfg() };
        close0(estimate_battery_soc(&s, INV, &full_eff, t).soc_pct.unwrap(), 75.0 + 3200.0 / 192.0);
    }

    #[test]
    fn re_anchors_at_the_floor_voltage_only_while_discharging() {
        let s = Store::open_in_memory().unwrap();
        let t = steady(&s, T0, 1.0, 54.0, 100.0);
        let t = steady(&s, t, 12.0, 49.0, -700.0);
        let t = steady(&s, t, 1.0, 48.0, -400.0);
        let t = steady(&s, t, 1.0, 48.0, 900.0);
        let t = steady(&s, t, 3.0, 49.0, 1500.0);
        let r = estimate_battery_soc(&s, INV, &cfg(), t);
        let a = r.anchor.clone().unwrap();
        assert_eq!((a.kind, a.soc_pct, a.voltage), ("low", 20.0, 48.0));
        assert_eq!(a.timestamp, T0 + 14 * HOUR - MIN);
        let charge = 900.0 + 4500.0;
        near(r.charge_wh, charge, 60.0);
        close0(r.soc_pct.unwrap(), 20.0 + (charge * 0.9 - 400.0 / 60.0) / 192.0);
    }

    #[test]
    fn ignores_a_floor_voltage_sag_under_heavy_load() {
        let s = Store::open_in_memory().unwrap();
        let t = steady(&s, T0, 1.0, 54.0, 100.0);
        let t = steady(&s, t, 10.0, 49.0, -800.0);
        let t = steady(&s, t, 0.5, 48.0, -9000.0);
        let t = steady(&s, t, 2.0, 49.0, -800.0);
        let r = estimate_battery_soc(&s, INV, &cfg(), t);
        assert_eq!(r.anchor.as_ref().unwrap().kind, "full");
        near(r.discharge_wh, 8000.0 + 4500.0 + 1600.0, 200.0);
        assert!(r.soc_pct.unwrap() > 20.0);
        close0(r.soc_pct.unwrap(), 100.0 - (8000.0 + 4500.0 + 1600.0) / 192.0);
        // The same 48 V under a light load is still a known point.
        let t = steady(&s, t, 0.5, 48.0, -600.0);
        let a = estimate_battery_soc(&s, INV, &cfg(), t).anchor.unwrap();
        assert_eq!((a.kind, a.soc_pct), ("low", 20.0));
    }

    #[test]
    fn counts_from_a_reading_off_the_battery_displays() {
        let s = Store::open_in_memory().unwrap();
        let t = steady(&s, T0, 1.0, 54.0, 100.0);
        let t = steady(&s, t, 10.0, 49.0, -800.0);
        let read_at = t;
        let t = steady(&s, t, 2.0, 49.0, -960.0);
        let with_manual = SocEstimateConfig { manual: Some(Manual { soc_pct: 46.5, timestamp: read_at }), ..cfg() };
        let r = estimate_battery_soc(&s, INV, &with_manual, t);
        let a = r.anchor.clone().unwrap();
        assert_eq!((a.kind, a.soc_pct, a.timestamp), ("manual", 46.5, read_at));
        near(r.discharge_wh, 1920.0, 40.0);
        close0(r.soc_pct.unwrap(), 36.5);
        // A newer full charge takes over again.
        let t = steady(&s, t, 1.0, 54.0, 500.0);
        assert_eq!(estimate_battery_soc(&s, INV, &with_manual, t).anchor.unwrap().kind, "full");
        // Replaying a moment before the reading ignores it.
        assert_eq!(estimate_battery_soc(&s, INV, &with_manual, read_at - HOUR).anchor.unwrap().kind, "full");
    }

    #[test]
    fn does_not_count_a_data_outage_as_hours_of_charging() {
        let s = Store::open_in_memory().unwrap();
        let mut t = steady(&s, T0, 1.0, 54.0, 100.0);
        sample(&s, t, 50.0, 2000.0);
        t += 6 * HOUR;
        let t = steady(&s, t, 1.0, 50.0, 0.0);
        let r = estimate_battery_soc(&s, INV, &cfg(), t);
        assert!(r.charge_wh <= 2000.0 * 0.5 + 100.0, "{}", r.charge_wh);
    }

    #[test]
    fn reports_no_estimate_without_a_known_point() {
        let s = Store::open_in_memory().unwrap();
        let t = steady(&s, T0, 48.0, 49.0, -300.0);
        let r = estimate_battery_soc(&s, INV, &cfg(), t);
        assert_eq!((r.soc_pct, r.source, r.reason, r.anchor), (None, "none", Some("no-anchor"), None));
    }

    #[test]
    fn ignores_anchors_older_than_the_lookback_window() {
        let s = Store::open_in_memory().unwrap();
        let t = steady(&s, T0, 1.0, 54.0, 100.0);
        let t = steady(&s, t, 2.0, 49.0, -300.0);
        assert_eq!(estimate_battery_soc(&s, INV, &SocEstimateConfig { lookback_ms: HOUR, ..cfg() }, t).source, "none");
        assert_eq!(estimate_battery_soc(&s, INV, &cfg(), t).source, "counted");
    }

    #[test]
    fn config_derives_the_anchors_from_the_cell_count_and_accepts_overrides() {
        let m = |v: Value| v.as_object().unwrap().clone();
        let c = soc_estimate_config_for(&m(json!({"capacityWh": 19200, "cellsSeries": 15}))).unwrap();
        assert_eq!((c.full_voltage, c.low_voltage, c.low_soc, c.charge_efficiency, c.low_anchor_max_discharge_w, c.manual), (54.0, 48.0, 20.0, 0.9, 1920.0, None));
        let c = soc_estimate_config_for(&m(json!({"capacityWh": 19200, "cellsSeries": 15, "manualSoc": {"socPct": 46.5, "at": 123}}))).unwrap();
        assert_eq!(c.manual, Some(Manual { soc_pct: 46.5, timestamp: 123 }));
        let c = soc_estimate_config_for(&m(json!({"capacityWh": 7680, "cellsSeries": 8, "chargeEfficiency": 0.95, "lowSoc": 25}))).unwrap();
        assert_eq!((c.full_voltage, c.low_voltage, c.low_soc, c.charge_efficiency), (28.8, 25.6, 25.0, 0.95));
        assert_eq!(soc_estimate_config_for(&m(json!({"capacityWh": 0}))), None);
    }

    #[test]
    fn calibrate_stores_the_mean_of_the_battery_displays_and_counts_from_it() {
        let s = Store::open_in_memory().unwrap();
        let bank: Device = serde_json::from_value(json!({
            "id": "bank", "name": "Main", "type": "lifepo4_battery", "connectionInfo": {"type": "virtual"}, "enabled": true,
            "metadata": {"linkedInverterId": INV, "other": "kept", "storage": {"capacityWh": 19200, "cellsSeries": 15, "socSource": "inverter"}}
        }))
        .unwrap();
        s.upsert_device(&bank).unwrap();
        let now = now_ms();
        steady(&s, now - 3 * HOUR, 1.0, 54.0, 100.0);
        steady(&s, now - 2 * HOUR, 2.0, 49.0, -800.0);

        assert_eq!(calibrate_device(&s, &bank, &json!({"readings": [49, 120]}), now).unwrap_err().0, 400);
        assert_eq!(calibrate_device(&s, &bank, &json!({}), now).unwrap_err().0, 400);

        let body = calibrate_device(&s, &bank, &json!({"readings": [49, 43, 46, 48]}), now).unwrap();
        assert_eq!(body["manualSoc"]["socPct"], json!(46.5));
        assert_eq!(body["manualSoc"]["readings"], json!([49.0, 43.0, 46.0, 48.0]));
        assert_eq!(body["anchor"]["kind"], "manual");
        assert_eq!(body["anchor"]["socPct"], json!(46.5));
        close0(body["socPct"].as_f64().unwrap(), 46.5);

        let stored = s.device("bank").unwrap().unwrap().metadata.unwrap();
        assert_eq!(stored["other"], "kept");
        assert_eq!(stored["storage"]["capacityWh"], json!(19200));
        assert_eq!(stored["storage"]["socSource"], "inverter");
        assert_eq!(stored["storage"]["manualSoc"]["socPct"], json!(46.5));

        // The next estimate counts from the stored reading.
        let cfg = soc_estimate_config_for(stored["storage"].as_object().unwrap()).unwrap();
        assert_eq!(estimate_battery_soc(&s, INV, &cfg, now).anchor.unwrap().kind, "manual");
    }

    #[test]
    fn the_estimate_serializes_in_the_api_shape() {
        let s = Store::open_in_memory().unwrap();
        let t = steady(&s, T0, 1.0, 54.0, 300.0);
        let t = steady(&s, t, 1.0, 49.0, -960.0);
        let v = serde_json::to_value(estimate_battery_soc(&s, INV, &cfg(), t)).unwrap();
        assert_eq!(v["source"], "counted");
        assert_eq!(v["anchor"]["kind"], "full");
        assert!(v["socPct"].is_number() && v["chargeWh"].is_number() && v["dischargeWh"].is_number() && v["chargeEfficiency"].is_number());
        assert!(v.get("reason").is_none());
    }
}

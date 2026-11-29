//! Dashboard: /api/devices/{id}/chart-history, /api/devices/{id}/solar-analysis, /api/forecast/solar, /api/forecast/weather.
//! Handlers take `Extension<Arc<App>>` (the instance the request belongs to),
//! like crate::routes. Module-owned tables: `app.store.with_conn(...)`;
//! module-owned state: `app.ext.get::<MyState>()`.
//!
//! Chart history and solar analysis read the Felicity cloud's per-day Shine
//! charts (5-minute points), cached per plant and day in `felicity_chart_cache`.
//! A Felicity cloud connector registers its client in [`FelicityCharts`]; without
//! one these routes answer 503 like the original does when the collector is not
//! running. The forecast routes serve what the forecast poller cached
//! (Forecast.Solar + Open-Meteo); the poller also emits the virtual `weather` /
//! `solar-forecast` readings rule conditions use.

use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use axum::extract::{Path, Query};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::routing::get;
use axum::{Extension, Json, Router};
use chrono::{Datelike, NaiveDate, TimeZone};
use futures_util::future::BoxFuture;
use nunsolar_core::{now_ms, Device, Reading, ReadingBatch};
use nunsolar_store::Store;
use rusqlite::{params, OptionalExtension};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};

use crate::app::App;

type Ext = Extension<Arc<App>>;

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
        .route("/api/devices/{id}/chart-history", get(chart_history))
        .route("/api/devices/{id}/solar-analysis", get(solar_analysis))
        .route("/api/forecast/solar", get(forecast_solar))
        .route("/api/forecast/weather", get(forecast_weather))
}

fn error(status: u16, msg: &str) -> Response {
    (StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), Json(json!({ "error": msg }))).into_response()
}

// ── Felicity cloud chart source ─────────────────────────────────────────────

/// One day of the plant's Shine chart (`getChartData(plantId, date)`): the raw
/// cloud payload with `pvOutputKwh` and `storageMateDTOS: [{field, name, unit, data: [string]}]`.
pub trait ChartSource: Send + Sync {
    fn chart_data<'a>(&'a self, plant_id: &'a str, date: &'a str) -> BoxFuture<'a, anyhow::Result<Value>>;
}

/// Cloud clients by device id, registered by the Felicity cloud connector when it starts a collector.
#[derive(Default)]
pub struct FelicityCharts {
    clients: Mutex<HashMap<String, Arc<dyn ChartSource>>>,
}

#[allow(dead_code)]
impl FelicityCharts {
    pub fn register(&self, device_id: &str, client: Arc<dyn ChartSource>) {
        self.clients.lock().unwrap_or_else(|p| p.into_inner()).insert(device_id.to_string(), client);
    }
    pub fn remove(&self, device_id: &str) {
        self.clients.lock().unwrap_or_else(|p| p.into_inner()).remove(device_id);
    }
    fn get(&self, device_id: &str) -> Option<Arc<dyn ChartSource>> {
        self.clients.lock().unwrap_or_else(|p| p.into_inner()).get(device_id).cloned()
    }
}

/// The FSolar cloud client of the Felicity connector, as a chart source.
struct CloudCharts(nunsolar_felicity::FelicityCloudClient);

impl ChartSource for CloudCharts {
    fn chart_data<'a>(&'a self, plant_id: &'a str, date: &'a str) -> BoxFuture<'a, anyhow::Result<Value>> {
        Box::pin(self.0.get_chart_data(plant_id, date))
    }
}

/// No cloud access (read-only copy, or no credentials): only cached days.
struct CacheOnly;

impl ChartSource for CacheOnly {
    fn chart_data<'a>(&'a self, _plant_id: &'a str, _date: &'a str) -> BoxFuture<'a, anyhow::Result<Value>> {
        Box::pin(async { anyhow::bail!("not cached and the FSolar cloud is not available") })
    }
}

/// A client for this device: the registered one, else one built from the
/// device's FSolar credentials (as the Felicity collector does), else the cache
/// when it holds days for this plant.
fn chart_source(app: &App, device: &Device, plant: &str) -> Option<Arc<dyn ChartSource>> {
    let registry = app.ext.get::<FelicityCharts>();
    if let Some(c) = registry.get(&device.id) {
        return Some(c);
    }
    if !app.cfg.server.read_only && !app.is_demo() {
        let settings = app.store.settings().unwrap_or_default();
        if let Ok(nunsolar_felicity::Plan::Cloud { user_name, password, token, .. }) =
            nunsolar_felicity::plan(device, &settings, &app.timezone())
        {
            let client: Arc<dyn ChartSource> = Arc::new(CloudCharts(nunsolar_felicity::FelicityCloudClient::new(&user_name, &password, token)));
            registry.register(&device.id, client.clone());
            return Some(client);
        }
    }
    let has_cache = app.store.with_conn(|c| {
        c.query_row("SELECT 1 FROM felicity_chart_cache WHERE plant_id = ?1 LIMIT 1", [plant], |_| Ok(()))
            .optional()
            .ok()
            .flatten()
            .is_some()
    });
    has_cache.then(|| Arc::new(CacheOnly) as Arc<dyn ChartSource>)
}

#[derive(Debug, Clone, Copy, PartialEq, Serialize, Default)]
#[serde(rename_all = "camelCase")]
pub struct TimelinePoint {
    pub timestamp: i64,
    pub pv_electricity: f64,
    pub feed_output: f64,
    pub grid_input: f64,
    pub battery_charging: f64,
    pub battery_discharge: f64,
    pub backup_load: f64,
    pub meter_power: f64,
    pub gen_total_power: f64,
}

const FIELD_KEYS: [&str; 8] = ["pvElectricity", "feedOutput", "gridInput", "batteryCharging", "batteryDischarge", "backupLoad", "meterPower", "genTotalPower"];

impl TimelinePoint {
    fn set(&mut self, field: &str, v: f64) {
        match field {
            "pvElectricity" => self.pv_electricity = v,
            "feedOutput" => self.feed_output = v,
            "gridInput" => self.grid_input = v,
            "batteryCharging" => self.battery_charging = v,
            "batteryDischarge" => self.battery_discharge = v,
            "backupLoad" => self.backup_load = v,
            "meterPower" => self.meter_power = v,
            "genTotalPower" => self.gen_total_power = v,
            _ => {}
        }
    }
}

fn tz_of(name: &str) -> chrono_tz::Tz {
    name.parse::<chrono_tz::Tz>().unwrap_or(chrono_tz::UTC)
}

/// Calendar date (YYYY-MM-DD) of an instant in a timezone.
pub fn date_in_tz(tz: &str, ms: i64) -> String {
    match tz_of(tz).timestamp_millis_opt(ms).single() {
        Some(t) => format!("{:04}-{:02}-{:02}", t.year(), t.month(), t.day()),
        None => "1970-01-01".into(),
    }
}

pub fn add_days(date: &str, days: i64) -> String {
    match NaiveDate::parse_from_str(date, "%Y-%m-%d") {
        Ok(d) => (d + chrono::Duration::days(days)).format("%Y-%m-%d").to_string(),
        Err(_) => date.to_string(),
    }
}

/// Local midnight of a date in a timezone, as epoch ms.
pub fn date_to_epoch_ms(date: &str, tz: &str) -> i64 {
    let Ok(d) = NaiveDate::parse_from_str(date, "%Y-%m-%d") else { return 0 };
    let naive = d.and_hms_opt(0, 0, 0).unwrap();
    match tz_of(tz).from_local_datetime(&naive).earliest() {
        Some(t) => t.timestamp_millis(),
        None => naive.and_utc().timestamp_millis(),
    }
}

/// The day's 5-minute points (288 unless the cloud sent another length).
pub fn parse_chart_day(chart: &Value, date: &str, tz: &str) -> Vec<TimelinePoint> {
    let midnight = date_to_epoch_ms(date, tz);
    let metrics = chart.get("storageMateDTOS").and_then(Value::as_array).cloned().unwrap_or_default();
    let mut fields: Vec<(String, Vec<Value>)> = Vec::new();
    for m in &metrics {
        if let (Some(f), Some(d)) = (m.get("field").and_then(Value::as_str), m.get("data").and_then(Value::as_array)) {
            fields.push((f.to_string(), d.clone()));
        }
    }
    let len = fields.first().map(|(_, d)| d.len()).unwrap_or(288);
    (0..len)
        .map(|i| {
            let mut p = TimelinePoint { timestamp: midnight + i as i64 * 300_000, ..Default::default() };
            for key in FIELD_KEYS {
                if let Some((_, data)) = fields.iter().find(|(f, _)| f == key) {
                    let v = match data.get(i) {
                        Some(Value::String(s)) if !s.is_empty() => s.parse::<f64>().unwrap_or(0.0),
                        Some(Value::Number(n)) => n.as_f64().unwrap_or(0.0),
                        _ => 0.0,
                    };
                    p.set(key, if v.is_finite() { v } else { 0.0 });
                }
            }
            p
        })
        .collect()
}

fn pv_output_kwh(chart: &Value) -> f64 {
    match chart.get("pvOutputKwh") {
        Some(Value::String(s)) => s.parse().unwrap_or(0.0),
        Some(Value::Number(n)) => n.as_f64().unwrap_or(0.0),
        _ => 0.0,
    }
}

fn is_date(s: &str) -> bool {
    s.len() == 10 && NaiveDate::parse_from_str(s, "%Y-%m-%d").is_ok()
}

fn date_span(from: &str, to: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut cursor = from.to_string();
    while cursor.as_str() <= to && out.len() < 3700 {
        out.push(cursor.clone());
        cursor = add_days(&cursor, 1);
    }
    out
}

/// chart-history dates: explicit from/to (clamped to today), else the last `days` (default 7).
pub fn chart_history_dates(today: &str, from: Option<&str>, to: Option<&str>, days: Option<&str>) -> Vec<String> {
    if let (Some(f), Some(t)) = (from, to) {
        if is_date(f) && is_date(t) {
            let to = if t <= today { t } else { today };
            let from = if f > to { to } else { f };
            return date_span(from, to);
        }
    }
    let n = days.and_then(|d| d.trim().parse::<i64>().ok()).unwrap_or(7).max(1);
    (0..n).rev().map(|i| add_days(today, -i)).collect()
}

/// solar-analysis dates: explicit from/to (clamped to today), else the last `days` (default 30, 1–90); at most 90.
pub fn solar_analysis_dates(today: &str, from: Option<&str>, to: Option<&str>, days: Option<&str>) -> Vec<String> {
    let (from, to) = match (from, to) {
        (Some(f), Some(t)) if is_date(f) && is_date(t) => {
            let to = if t <= today { t.to_string() } else { today.to_string() };
            let from = if f > to.as_str() { to.clone() } else { f.to_string() };
            (from, to)
        }
        _ => {
            let n = days.and_then(|d| d.trim().parse::<i64>().ok()).unwrap_or(30).clamp(1, 90);
            (add_days(today, -(n - 1)), today.to_string())
        }
    };
    let mut dates = date_span(&from, &to);
    if dates.len() > 90 {
        dates.drain(0..dates.len() - 90);
    }
    dates
}

type Cached = HashMap<String, (String, Option<f64>)>;

fn cache_range(store: &Store, plant: &str, from: &str, to: &str) -> Cached {
    store.with_conn(|c| {
        let mut out = HashMap::new();
        if let Ok(mut st) = c.prepare("SELECT date, data, pv_output_kwh FROM felicity_chart_cache WHERE plant_id = ?1 AND date >= ?2 AND date <= ?3") {
            if let Ok(rows) = st.query_map(params![plant, from, to], |r| Ok((r.get::<_, String>(0)?, r.get::<_, String>(1)?, r.get::<_, Option<f64>>(2)?))) {
                for (d, data, pv) in rows.flatten() {
                    out.insert(d, (data, pv));
                }
            }
        }
        out
    })
}

fn cache_upsert(store: &Store, plant: &str, date: &str, data: &str, pv: f64) {
    let _ = store.with_conn(|c| {
        c.execute(
            "INSERT INTO felicity_chart_cache (plant_id, date, data, pv_output_kwh, fetched_at) VALUES (?1, ?2, ?3, ?4, ?5)
             ON CONFLICT(plant_id, date) DO UPDATE SET data = ?3, pv_output_kwh = ?4, fetched_at = ?5",
            params![plant, date, data, pv, now_ms()],
        )
    });
}

#[derive(Deserialize, Default)]
pub struct RangeQuery {
    days: Option<String>,
    from: Option<String>,
    to: Option<String>,
}

/// The checks both routes share; Ok = (device, plant id, cloud client).
fn plant_of(app: &App, id: &str, what: &str) -> Result<(Device, String, Arc<dyn ChartSource>), Response> {
    let device = app.store.device(id).ok().flatten().ok_or_else(|| error(404, "Device not found"))?;
    if device.kind != "felicity_inverter" {
        return Err(error(400, &format!("{what} only available for Felicity inverters")));
    }
    if device.connection_type() != "fsolar_cloud" {
        return Err(error(400, &format!("{what} requires fsolar_cloud connection")));
    }
    let plant = device.conn_str("cloudStationId").unwrap_or("").to_string();
    if plant.is_empty() {
        return Err(error(400, "Plant ID not configured"));
    }
    let client = chart_source(app, &device, &plant)
        .ok_or_else(|| error(503, "Felicity cloud client not available — collector may not be running"))?;
    Ok((device, plant, client))
}

/// One day's chart: today always fresh, other days from the cache, fetching
/// (and caching) at most `cap` uncached days per request. None = skipped.
#[allow(clippy::too_many_arguments)]
async fn day_chart(
    store: &Store,
    client: &dyn ChartSource,
    plant: &str,
    date: &str,
    today: &str,
    cached: &Cached,
    fresh: &mut usize,
    cap: usize,
) -> Option<anyhow::Result<(Value, f64)>> {
    if date == today {
        return Some(client.chart_data(plant, date).await.map(|c| {
            let pv = pv_output_kwh(&c);
            (c, pv)
        }));
    }
    if let Some((data, pv)) = cached.get(date) {
        return Some(serde_json::from_str::<Value>(data).map_err(anyhow::Error::from).map(|c| {
            let pv = pv.unwrap_or_else(|| pv_output_kwh(&c));
            (c, pv)
        }));
    }
    if *fresh >= cap {
        return None;
    }
    *fresh += 1;
    Some(client.chart_data(plant, date).await.map(|c| {
        let pv = pv_output_kwh(&c);
        cache_upsert(store, plant, date, &c.to_string(), pv);
        (c, pv)
    }))
}

async fn chart_history(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<RangeQuery>) -> Response {
    let (device, plant, client) = match plant_of(&app, &id, "Chart history") {
        Ok(x) => x,
        Err(r) => return r,
    };
    let tz = app.timezone();
    let today = date_in_tz(&tz, now_ms());
    let dates = chart_history_dates(&today, q.from.as_deref(), q.to.as_deref(), q.days.as_deref());
    let cached = cache_range(&app.store, &plant, &dates[0], &dates[dates.len() - 1]);
    let mut fresh = 0;
    let mut days = Vec::new();
    let mut timeline: Vec<TimelinePoint> = Vec::new();
    let mut meta: Vec<Value> = Vec::new();
    for date in &dates {
        match day_chart(&app.store, client.as_ref(), &plant, date, &today, &cached, &mut fresh, 10).await {
            Some(Ok((chart, pv))) => {
                if meta.is_empty() {
                    if let Some(ms) = chart.get("storageMateDTOS").and_then(Value::as_array) {
                        meta = ms.iter().map(|m| json!({"field": m.get("field"), "name": m.get("name"), "unit": m.get("unit")})).collect();
                    }
                }
                days.push(json!({"date": date, "pvOutputKwh": pv}));
                timeline.extend(parse_chart_day(&chart, date, &tz));
            }
            Some(Err(e)) => {
                tracing::warn!(date = %date, plant = %plant, "Failed to fetch chart data for date: {e:#}");
                days.push(json!({"date": date, "pvOutputKwh": 0}));
            }
            None => days.push(json!({"date": date, "pvOutputKwh": 0})),
        }
    }
    Json(json!({"deviceId": device.id, "plantId": plant, "days": days, "timeline": timeline, "metricsMeta": meta})).into_response()
}

#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct DailyStats {
    pub date: String,
    pub pv_kwh: f64,
    pub consumption_kwh: f64,
    pub grid_import_kwh: f64,
    pub grid_export_kwh: f64,
    pub battery_charge_kwh: f64,
    pub battery_discharge_kwh: f64,
    pub peak_pv_w: f64,
    pub peak_consumption_w: f64,
    pub self_sufficiency_pct: f64,
}

fn r2(x: f64) -> f64 {
    (x * 100.0).round() / 100.0
}

pub fn compute_daily_stats(date: &str, timeline: &[TimelinePoint], pv_output_kwh: f64) -> DailyStats {
    let h = 5.0 / 60.0;
    let (mut cons, mut imp, mut exp, mut ch, mut dis, mut peak_pv, mut peak_cons) = (0.0, 0.0, 0.0, 0.0, 0.0, 0.0f64, 0.0f64);
    for p in timeline {
        cons += p.backup_load * h / 1000.0;
        imp += p.grid_input.max(0.0) * h / 1000.0;
        exp += p.feed_output * h / 1000.0;
        ch += p.battery_charging * h / 1000.0;
        dis += p.battery_discharge * h / 1000.0;
        peak_pv = peak_pv.max(p.pv_electricity);
        peak_cons = peak_cons.max(p.backup_load);
    }
    let ss = if cons > 0.0 { ((1.0 - imp / cons) * 100.0).round().max(0.0) } else { 0.0 };
    DailyStats {
        date: date.to_string(),
        pv_kwh: pv_output_kwh,
        consumption_kwh: r2(cons),
        grid_import_kwh: r2(imp),
        grid_export_kwh: r2(exp),
        battery_charge_kwh: r2(ch),
        battery_discharge_kwh: r2(dis),
        peak_pv_w: peak_pv.round(),
        peak_consumption_w: peak_cons.round(),
        self_sufficiency_pct: ss,
    }
}

/// The analysis body from the analysed days (in date order).
pub fn analysis_body(device_id: &str, plant: &str, dates: &[String], days: &[(DailyStats, Vec<TimelinePoint>)], battery_kwh: Option<f64>) -> Value {
    let stats: Vec<&DailyStats> = days.iter().map(|(s, _)| s).collect();
    let timeline_of = |date: &str| days.iter().find(|(s, _)| s.date == date).map(|(_, t)| t.clone()).unwrap_or_default();
    let mut peaks: Vec<f64> = stats.iter().map(|s| s.peak_pv_w).collect();
    peaks.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    let kwp = if peaks.is_empty() { 0.0 } else { r2(peaks[((peaks.len() as f64 * 0.95).floor() as usize).min(peaks.len() - 1)] / 1000.0) };
    let avg = |f: &dyn Fn(&DailyStats) -> f64| if stats.is_empty() { 0.0 } else { stats.iter().map(|s| f(s)).sum::<f64>() / stats.len() as f64 };
    let summary = json!({
        "avgDailyProductionKwh": r2(avg(&|s| s.pv_kwh)),
        "avgDailyConsumptionKwh": r2(avg(&|s| s.consumption_kwh)),
        "avgSelfSufficiency": avg(&|s| s.self_sufficiency_pct).round(),
        "avgGridImportKwh": r2(avg(&|s| s.grid_import_kwh)),
        "avgExcessSolarKwh": r2(avg(&|s| s.grid_export_kwh)),
    });
    let scenarios = if stats.len() >= 3 {
        let sorted_by = |f: &dyn Fn(&DailyStats) -> f64| {
            let mut v: Vec<&DailyStats> = stats.clone();
            v.sort_by(|a, b| f(a).partial_cmp(&f(b)).unwrap_or(std::cmp::Ordering::Equal));
            v
        };
        let scen = |s: &DailyStats| json!({"date": s.date, "timeline": timeline_of(&s.date)});
        let pv = sorted_by(&|s| s.pv_kwh);
        let cons = sorted_by(&|s| s.consumption_kwh);
        let grid = sorted_by(&|s| s.grid_import_kwh);
        json!({
            "bestProduction": scen(pv[pv.len() - 1]),
            "worstProduction": scen(pv[0]),
            "highestConsumption": scen(cons[cons.len() - 1]),
            "lowestConsumption": scen(cons[0]),
            "worstCase": scen(grid[grid.len() - 1]),
            "bestCase": scen(grid[0]),
        })
    } else {
        Value::Null
    };
    let skip = stats.len().saturating_sub(7);
    let week: Vec<Value> = stats.iter().skip(skip).map(|s| json!({"date": s.date, "timeline": timeline_of(&s.date)})).collect();
    json!({
        "deviceId": device_id,
        "plantId": plant,
        "analyzedDays": stats.len(),
        "dateRange": {
            "from": stats.first().map(|s| s.date.clone()).unwrap_or_else(|| dates.first().cloned().unwrap_or_default()),
            "to": stats.last().map(|s| s.date.clone()).unwrap_or_else(|| dates.last().cloned().unwrap_or_default()),
        },
        "currentBatteryKwh": battery_kwh,
        "estimatedSystemKwp": kwp,
        "summary": summary,
        "dailyStats": stats,
        "scenarios": scenarios,
        "weekTimelines": week,
    })
}

async fn solar_analysis(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<RangeQuery>) -> Response {
    let (device, plant, client) = match plant_of(&app, &id, "Solar analysis") {
        Ok(x) => x,
        Err(r) => return r,
    };
    let tz = app.timezone();
    let today = date_in_tz(&tz, now_ms());
    let dates = solar_analysis_dates(&today, q.from.as_deref(), q.to.as_deref(), q.days.as_deref());
    let cached = cache_range(&app.store, &plant, &dates[0], &dates[dates.len() - 1]);
    let mut fresh = 0;
    let mut days = Vec::new();
    for date in &dates {
        match day_chart(&app.store, client.as_ref(), &plant, date, &today, &cached, &mut fresh, 5).await {
            Some(Ok((chart, pv))) => {
                let timeline = parse_chart_day(&chart, date, &tz);
                days.push((compute_daily_stats(date, &timeline, pv), timeline));
            }
            Some(Err(e)) => tracing::warn!(date = %date, plant = %plant, "Failed to fetch chart data for solar analysis: {e:#}"),
            None => {}
        }
    }
    let battery_kwh = app.store.devices().unwrap_or_default().into_iter().find_map(|d| {
        let m = d.metadata.as_ref()?;
        let linked = m.get("role").and_then(Value::as_str) == Some("battery") && m.get("linkedInverterId").and_then(Value::as_str) == Some(device.id.as_str());
        if !linked {
            return None;
        }
        m.get("capacityKwh").and_then(Value::as_f64).filter(|k| *k != 0.0)
    });
    Json(analysis_body(&device.id, &plant, &dates, &days, battery_kwh)).into_response()
}

// ── Forecast ────────────────────────────────────────────────────────────────

fn forecast_latest(store: &Store, kind: &str) -> Option<(String, i64, String)> {
    store
        .with_conn(|c| {
            c.query_row(
                "SELECT date, fetched_at, data FROM forecast_cache WHERE type = ?1 ORDER BY date DESC LIMIT 1",
                params![kind],
                |r| Ok((r.get::<_, String>(0)?, r.get::<_, i64>(1)?, r.get::<_, String>(2)?)),
            )
            .optional()
        })
        .ok()
        .flatten()
}

pub fn forecast_upsert(store: &Store, kind: &str, date: &str, data: &str) {
    let _ = store.with_conn(|c| {
        c.execute(
            "INSERT INTO forecast_cache (type, date, data, fetched_at) VALUES (?1, ?2, ?3, ?4)
             ON CONFLICT(type, date) DO UPDATE SET data = ?3, fetched_at = ?4",
            params![kind, date, data, now_ms()],
        )
    });
}

/// Body of GET /api/forecast/{solar,weather}: the latest cached entry, or the 404 error text.
pub fn forecast_body(store: &Store, kind: &str) -> Result<Value, &'static str> {
    let (field, missing) = if kind == "solar" {
        ("forecast", "No solar forecast available. Configure solar_lat, solar_lon, and solar_kwp in Settings.")
    } else {
        ("weather", "No weather forecast available. Configure solar_lat and solar_lon in Settings.")
    };
    let (date, fetched, data) = forecast_latest(store, kind).ok_or(missing)?;
    let parsed: Value = serde_json::from_str(&data).unwrap_or(Value::Null);
    Ok(json!({"date": date, "fetchedAt": fetched, field: parsed}))
}

async fn forecast_route(app: Arc<App>, kind: &str) -> Response {
    ensure_poller(&app);
    match forecast_body(&app.store, kind) {
        Ok(v) => Json(v).into_response(),
        Err(msg) => error(404, msg),
    }
}

async fn forecast_solar(Extension(app): Ext) -> Response {
    forecast_route(app, "solar").await
}

async fn forecast_weather(Extension(app): Ext) -> Response {
    forecast_route(app, "weather").await
}

/// A Forecast.Solar-style forecast for today and tomorrow (demo homes).
pub fn seed_demo_forecast(store: &Store, tz: &str, now: i64, peak_watts: f64) {
    for offset in [0, 1] {
        let date = date_in_tz(tz, now + offset * 86_400_000);
        let watts: serde_json::Map<String, Value> = (6..=18)
            .map(|h| {
                let w = (peak_watts * 0.8 * (((h - 6) as f64 / 12.0) * std::f64::consts::PI).sin().max(0.0)).round();
                (format!("{date} {h:02}:00:00"), json!(w))
            })
            .collect();
        forecast_upsert(store, "solar", &date, &json!({ "watts": watts }).to_string());
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct ForecastConfig {
    pub lat: f64,
    pub lon: f64,
    pub tilt: f64,
    pub azimuth: f64,
    pub kwp: f64,
    pub poll_interval_ms: u64,
}

impl ForecastConfig {
    /// From the settings (solar_lat, solar_lon, solar_tilt, solar_azimuth, solar_kwp), else SOLAR_* env vars.
    pub fn load(store: &Store) -> Self {
        let s = store.settings().unwrap_or_default();
        let get = |key: &str, env: &str| s.get(key).cloned().filter(|v| !v.is_empty()).or_else(|| std::env::var(env).ok());
        let num = |key: &str, env: &str, d: f64| get(key, env).and_then(|v| v.trim().parse::<f64>().ok()).filter(|v| v.is_finite()).unwrap_or(d);
        let tilt = num("solar_tilt", "SOLAR_TILT", 20.0);
        ForecastConfig {
            lat: num("solar_lat", "SOLAR_LAT", 0.0),
            lon: num("solar_lon", "SOLAR_LON", 0.0),
            tilt: if tilt == 0.0 { 20.0 } else { tilt },
            azimuth: num("solar_azimuth", "SOLAR_AZIMUTH", 0.0),
            kwp: num("solar_kwp", "SOLAR_KWP", 0.0),
            poll_interval_ms: std::env::var("FORECAST_POLL_INTERVAL").ok().and_then(|v| v.parse().ok()).unwrap_or(900_000),
        }
    }

    /// The poller only runs with a system size and a location.
    pub fn enabled(&self) -> bool {
        self.kwp > 0.0 && !(self.lat == 0.0 && self.lon == 0.0)
    }
}

/// (device, metric, value, unit)
pub type Emitted = (&'static str, &'static str, f64, &'static str);

/// Virtual readings from a Forecast.Solar `result`: today's expected kWh.
pub fn solar_readings(result: &Value, today_utc: &str) -> Vec<Emitted> {
    match result.get("watt_hours_day").and_then(Value::as_object) {
        Some(days) => vec![("solar-forecast", "expected_kwh_today", days.get(today_utc).and_then(Value::as_f64).map_or(0.0, |wh| wh / 1000.0), "kWh")],
        None => vec![],
    }
}

/// Open-Meteo hourly times ("2026-04-06T06:00", the location's local time, or an ISO instant).
fn parse_hour(t: &str, tz: &str) -> Option<i64> {
    if let Ok(d) = chrono::DateTime::parse_from_rfc3339(t) {
        return Some(d.timestamp_millis());
    }
    let naive = chrono::NaiveDateTime::parse_from_str(t, "%Y-%m-%dT%H:%M")
        .or_else(|_| chrono::NaiveDateTime::parse_from_str(t, "%Y-%m-%dT%H:%M:%S"))
        .ok()?;
    tz_of(tz).from_local_datetime(&naive).earliest().map(|d| d.timestamp_millis())
}

/// Virtual weather readings from an Open-Meteo response: current conditions,
/// storm severity (0 clear … 4 severe) and hours to it, rain probability and
/// amount over the next hours and tomorrow.
pub fn weather_readings(data: &Value, now: i64, tz: &str) -> Vec<Emitted> {
    let mut out: Vec<Emitted> = Vec::new();
    let num = |v: Option<&Value>| v.and_then(Value::as_f64).unwrap_or(0.0);
    if let Some(cur) = data.get("current").filter(|c| c.is_object()) {
        out.push(("weather", "cloud_cover", num(cur.get("cloud_cover")), "%"));
        out.push(("weather", "temperature", num(cur.get("temperature_2m")), "C"));
        out.push(("weather", "rain", num(cur.get("rain")), "mm"));
        out.push(("weather", "wind_speed", num(cur.get("wind_speed_10m")), "km/h"));
        out.push(("weather", "weather_code", num(cur.get("weathercode")), ""));
    }
    let hourly = data.get("hourly");
    let arr = |k: &str| hourly.and_then(|h| h.get(k)).and_then(Value::as_array).cloned().unwrap_or_default();
    let is_arr = |k: &str| hourly.and_then(|h| h.get(k)).map_or(false, Value::is_array);
    if is_arr("weathercode") && is_arr("time") {
        let times: Vec<String> = arr("time").iter().filter_map(|t| t.as_str().map(str::to_string)).collect();
        let codes = arr("weathercode");
        let wind = arr("wind_speed_10m");
        let precip = arr("precipitation");
        let prob = arr("precipitation_probability");
        let at = |a: &Vec<Value>, i: usize| a.get(i).and_then(Value::as_f64).unwrap_or(0.0);
        let mut max_sev = 0;
        let mut hours_to = -1.0;
        for i in 0..times.len().min(72) {
            let code = codes.get(i).and_then(Value::as_i64).unwrap_or(0);
            let sev = if [95, 96, 99].contains(&code) {
                4
            } else if [65, 67, 75, 77, 82].contains(&code) {
                3
            } else if at(&precip, i) > 5.0 || at(&wind, i) > 60.0 {
                2
            } else if at(&precip, i) > 1.0 {
                1
            } else {
                0
            };
            max_sev = max_sev.max(sev);
            if sev >= 3 && hours_to < 0.0 {
                if let Some(t) = parse_hour(&times[i], tz) {
                    hours_to = ((t - now) as f64 / 3_600_000.0).max(0.0);
                }
            }
        }
        out.push(("weather", "storm_severity", max_sev as f64, "level"));
        out.push(("weather", "hours_to_storm", if hours_to >= 0.0 { hours_to } else { 999.0 }, "hours"));

        let now_hour = (now / 3_600_000) * 3_600_000;
        let start = times.iter().position(|t| parse_hour(t, tz).map_or(false, |ms| ms >= now_hour)).unwrap_or(0);
        let max_prob = |hours: usize| (start..(start + hours).min(prob.len())).map(|i| at(&prob, i)).fold(0.0, f64::max);
        let sum_precip = |hours: usize| (start..(start + hours).min(precip.len())).map(|i| at(&precip, i)).sum::<f64>();
        out.push(("weather", "rain_prob_next_1h", max_prob(1), "%"));
        out.push(("weather", "rain_prob_next_6h", max_prob(6), "%"));
        out.push(("weather", "rain_prob_next_10h", max_prob(10), "%"));
        out.push(("weather", "rain_prob_next_24h", max_prob(24), "%"));
        out.push(("weather", "rain_mm_next_24h", sum_precip(24), "mm"));
    }
    if let Some(daily) = data.get("daily").filter(|d| d.is_object()) {
        let second = |k: &str| daily.get(k).and_then(Value::as_array).and_then(|a| a.get(1)).and_then(Value::as_f64).unwrap_or(0.0);
        out.push(("weather", "rain_prob_tomorrow", second("precipitation_probability_max"), "%"));
        out.push(("weather", "rain_mm_tomorrow", second("precipitation_sum"), "mm"));
    }
    out
}

/// GET a JSON document; Err on a network error or a non-2xx answer.
pub type Fetch<'a> = &'a (dyn Fn(String) -> BoxFuture<'static, Result<Value, String>> + Send + Sync);

/// One poll of both services: caches the answers and emits the virtual readings.
pub async fn poll_once(store: &Store, cfg: &ForecastConfig, tz: &str, fetch: Fetch<'_>, emit: &(dyn Fn(ReadingBatch) + Send + Sync)) {
    let today = date_in_tz("UTC", now_ms());
    let send = |list: Vec<Emitted>| {
        for (device, metric, value, unit) in list {
            emit(ReadingBatch { device_id: device.into(), timestamp: now_ms(), readings: vec![Reading::new(metric, value, Some(unit))] });
        }
    };
    let solar_url = format!("https://api.forecast.solar/estimate/{}/{}/{}/{}/{}", cfg.lat, cfg.lon, cfg.tilt, cfg.azimuth, cfg.kwp);
    let weather_url = format!(
        "https://api.open-meteo.com/v1/forecast?latitude={}&longitude={}&hourly=cloud_cover%2Cprecipitation%2Cprecipitation_probability%2Cweathercode%2Cwind_speed_10m&daily=precipitation_sum%2Cprecipitation_probability_max%2Csunrise%2Csunset%2Cweathercode%2Ctemperature_2m_max%2Ctemperature_2m_min&current=temperature_2m%2Ccloud_cover%2Crain%2Cweathercode%2Cwind_speed_10m&timezone=auto&forecast_days=3",
        cfg.lat, cfg.lon
    );
    let (solar, weather) = futures_util::future::join(fetch(solar_url), fetch(weather_url)).await;
    match solar {
        Ok(data) => {
            if let Some(result) = data.get("result").filter(|r| !r.is_null()) {
                forecast_upsert(store, "solar", &today, &result.to_string());
                send(solar_readings(result, &today));
            }
        }
        Err(e) => tracing::warn!("Forecast.Solar API error: {e}"),
    }
    match weather {
        Ok(data) => {
            forecast_upsert(store, "weather", &today, &data.to_string());
            send(weather_readings(&data, now_ms(), tz));
        }
        Err(e) => tracing::warn!("Open-Meteo API error: {e}"),
    }
}

#[derive(Default)]
struct PollerState {
    started: AtomicBool,
}

/// Starts the forecast poller of this instance once (the first forecast
/// request starts it; [`start`] does it at boot). Demo homes get a seeded
/// sunny forecast instead, like the original.
fn ensure_poller(app: &Arc<App>) {
    let state = app.ext.get::<PollerState>();
    if state.started.swap(true, Ordering::SeqCst) {
        return;
    }
    if app.is_demo() {
        seed_demo_forecast(&app.store, &app.timezone(), now_ms(), 6200.0);
        return;
    }
    let weak = Arc::downgrade(app);
    tokio::spawn(async move {
        let http = reqwest::Client::builder().timeout(Duration::from_secs(20)).build().expect("http client");
        let fetch = move |url: String| -> BoxFuture<'static, Result<Value, String>> {
            let http = http.clone();
            Box::pin(async move {
                let res = http.get(&url).send().await.map_err(|e| e.to_string())?;
                if !res.status().is_success() {
                    return Err(format!("HTTP {}", res.status().as_u16()));
                }
                res.json::<Value>().await.map_err(|e| e.to_string())
            })
        };
        let mut announced = false;
        loop {
            let Some(app) = weak.upgrade() else { return };
            let cfg = ForecastConfig::load(&app.store);
            if cfg.enabled() {
                if !announced {
                    tracing::info!(lat = cfg.lat, lon = cfg.lon, kwp = cfg.kwp, "Forecast poller starting");
                    announced = true;
                }
                // The readings' devices must exist (as at the original's startup).
                for (id, name) in [("weather", "Weather"), ("solar-forecast", "Solar Forecast")] {
                    if app.store.device(id).ok().flatten().is_none() {
                        let d = Device { id: id.into(), name: name.into(), kind: "virtual".into(), connection_info: json!({"type": "virtual"}), enabled: true, last_seen: None, metadata: None };
                        if app.store.upsert_device(&d).is_ok() {
                            app.devices_changed();
                        }
                    }
                }
                let emitter = Arc::downgrade(&app);
                let emit = move |b: ReadingBatch| {
                    if let Some(a) = emitter.upgrade() {
                        a.on_reading(b);
                    }
                };
                poll_once(&app.store, &cfg, &app.timezone(), &fetch, &emit).await;
            }
            let wait = if cfg.enabled() { cfg.poll_interval_ms.max(60_000) } else { 60_000 };
            drop(app);
            tokio::time::sleep(Duration::from_millis(wait)).await;
        }
    });
}

/// Starts the forecast poller at boot (otherwise the first forecast request does).
#[allow(dead_code)]
pub fn start(app: &Arc<App>) {
    ensure_poller(app);
}

#[cfg(test)]
mod tests {
    use super::*;

    fn solar_result() -> Value {
        json!({
            "watts": {"2026-04-06 06:00:00": 0, "2026-04-06 12:00:00": 4500, "2026-04-06 18:00:00": 0},
            "watt_hours_day": {"2026-04-06": 22500, "2026-04-07": 19800}
        })
    }

    fn weather(now: i64, tz: &str) -> Value {
        let start = (now / 3_600_000) * 3_600_000;
        let times: Vec<String> = (0..72)
            .map(|i| {
                let t = tz_of(tz).timestamp_millis_opt(start + i * 3_600_000).unwrap();
                t.format("%Y-%m-%dT%H:%M").to_string()
            })
            .collect();
        json!({
            "current": {"temperature_2m": 28.5, "cloud_cover": 45, "rain": 0, "weathercode": 2, "wind_speed_10m": 12},
            "hourly": {
                "time": times,
                "cloud_cover": (0..72).map(|i| 20 + i % 30).collect::<Vec<_>>(),
                "precipitation": vec![0; 72],
                "precipitation_probability": (0..72).map(|i| if i == 8 { 95 } else { 5 }).collect::<Vec<_>>(),
                "weathercode": vec![1; 72],
                "wind_speed_10m": vec![10; 72],
            },
            "daily": {"time": ["2026-04-06", "2026-04-07", "2026-04-08"], "precipitation_sum": [0, 2.5, 0], "precipitation_probability_max": [10, 70, 20]}
        })
    }

    fn find(list: &[Emitted], metric: &str) -> Option<f64> {
        list.iter().find(|(_, m, _, _)| *m == metric).map(|(_, _, v, _)| *v)
    }

    #[test]
    fn forecast_routes_answer_404_until_cached_then_the_latest_entry() {
        let store = Store::open_in_memory().unwrap();
        assert!(forecast_body(&store, "solar").unwrap_err().contains("No solar forecast"));
        assert!(forecast_body(&store, "weather").is_err());
        forecast_upsert(&store, "solar", "2026-04-06", &solar_result().to_string());
        let body = forecast_body(&store, "solar").unwrap();
        assert_eq!(body["date"], "2026-04-06");
        assert!(body["forecast"]["watts"].is_object());
        assert_eq!(body["forecast"]["watt_hours_day"]["2026-04-06"], 22500);
        forecast_upsert(&store, "weather", "2026-04-06", &weather(now_ms(), "UTC").to_string());
        let w = forecast_body(&store, "weather").unwrap();
        assert_eq!(w["weather"]["current"]["temperature_2m"], 28.5);
        assert_eq!(w["weather"]["hourly"]["time"].as_array().unwrap().len(), 72);
    }

    #[test]
    fn poller_does_not_run_without_size_or_location() {
        let base = ForecastConfig { lat: -22.9, lon: -43.1, tilt: 20.0, azimuth: 0.0, kwp: 5.0, poll_interval_ms: 900_000 };
        assert!(base.enabled());
        assert!(!ForecastConfig { kwp: 0.0, ..base.clone() }.enabled());
        assert!(!ForecastConfig { lat: 0.0, lon: 0.0, ..base }.enabled());
    }

    #[test]
    fn weather_readings_current_storm_and_rain_horizons() {
        let now = now_ms();
        let r = weather_readings(&weather(now, "America/Sao_Paulo"), now, "America/Sao_Paulo");
        assert_eq!(find(&r, "cloud_cover"), Some(45.0));
        assert_eq!(find(&r, "storm_severity"), Some(0.0));
        assert_eq!(find(&r, "hours_to_storm"), Some(999.0));
        assert_eq!(find(&r, "rain_prob_next_1h"), Some(5.0));
        assert_eq!(find(&r, "rain_prob_next_6h"), Some(5.0));
        assert_eq!(find(&r, "rain_prob_next_10h"), Some(95.0));
        assert_eq!(find(&r, "rain_prob_next_24h"), Some(95.0));
        assert_eq!(find(&r, "rain_mm_next_24h"), Some(0.0));
        assert_eq!(find(&r, "rain_prob_tomorrow"), Some(70.0));
        assert_eq!(find(&r, "rain_mm_tomorrow"), Some(2.5));
    }

    #[test]
    fn weather_readings_detect_a_thunderstorm() {
        let now = now_ms();
        let mut w = weather(now, "UTC");
        w["hourly"]["weathercode"][6] = json!(95);
        w["hourly"]["precipitation"][6] = json!(15);
        w["hourly"]["wind_speed_10m"][6] = json!(80);
        let r = weather_readings(&w, now, "UTC");
        assert_eq!(find(&r, "storm_severity"), Some(4.0));
        let h = find(&r, "hours_to_storm").unwrap();
        assert!((0.0..24.0).contains(&h), "{h}");
    }

    #[test]
    fn solar_readings_today_kwh() {
        assert_eq!(solar_readings(&solar_result(), "2026-04-06"), vec![("solar-forecast", "expected_kwh_today", 22.5, "kWh")]);
        assert_eq!(solar_readings(&solar_result(), "2026-05-01")[0].2, 0.0);
    }

    fn run_poll(fetch: Fetch<'_>) -> (Store, Vec<ReadingBatch>) {
        let store = Store::open_in_memory().unwrap();
        let got = Arc::new(Mutex::new(Vec::new()));
        let sink = got.clone();
        let emit = move |b: ReadingBatch| sink.lock().unwrap().push(b);
        let cfg = ForecastConfig { lat: -22.9, lon: -43.1, tilt: 20.0, azimuth: 0.0, kwp: 5.0, poll_interval_ms: 900_000 };
        let rt = tokio::runtime::Builder::new_current_thread().enable_all().build().unwrap();
        rt.block_on(poll_once(&store, &cfg, "UTC", fetch, &emit));
        let out = got.lock().unwrap().clone();
        (store, out)
    }

    #[test]
    fn poll_caches_both_forecasts_and_emits_readings() {
        let today = date_in_tz("UTC", now_ms());
        let solar = json!({"result": {"watts": {}, "watt_hours_day": {today.clone(): 22500}}});
        let w = weather(now_ms(), "UTC");
        let fetch = move |url: String| -> BoxFuture<'static, Result<Value, String>> {
            let v = if url.contains("forecast.solar") { solar.clone() } else { w.clone() };
            Box::pin(async move { Ok(v) })
        };
        let (store, batches) = run_poll(&fetch);
        assert!(forecast_body(&store, "solar").is_ok());
        assert!(forecast_body(&store, "weather").is_ok());
        let value = |dev: &str, m: &str| batches.iter().find(|b| b.device_id == dev && b.readings[0].metric_name == m).map(|b| b.readings[0].value);
        assert_eq!(value("solar-forecast", "expected_kwh_today"), Some(22.5));
        assert_eq!(value("weather", "cloud_cover"), Some(45.0));
    }

    #[test]
    fn poll_survives_api_and_network_errors() {
        let fetch = |_: String| -> BoxFuture<'static, Result<Value, String>> { Box::pin(async { Err("HTTP 429".to_string()) }) };
        let (store, batches) = run_poll(&fetch);
        assert!(batches.is_empty());
        assert!(forecast_body(&store, "solar").is_err());
    }

    #[test]
    fn demo_forecast_is_a_sunny_two_day_curve() {
        let store = Store::open_in_memory().unwrap();
        seed_demo_forecast(&store, "UTC", 1_775_476_800_000, 6200.0); // 2026-04-06 12:00Z
        let body = forecast_body(&store, "solar").unwrap();
        assert_eq!(body["date"], "2026-04-07");
        assert_eq!(body["forecast"]["watts"]["2026-04-07 12:00:00"], 4960.0);
        assert_eq!(body["forecast"]["watts"]["2026-04-07 06:00:00"], 0.0);
    }

    #[test]
    fn date_ranges() {
        assert_eq!(chart_history_dates("2026-03-21", None, None, Some("3")), vec!["2026-03-19", "2026-03-20", "2026-03-21"]);
        assert_eq!(chart_history_dates("2026-03-21", None, None, None).len(), 7);
        assert_eq!(chart_history_dates("2026-03-21", Some("2026-03-20"), Some("2026-04-02"), None), vec!["2026-03-20", "2026-03-21"]);
        assert_eq!(chart_history_dates("2026-03-21", Some("2026-03-25"), Some("2026-03-30"), None), vec!["2026-03-21"]);
        assert_eq!(chart_history_dates("2026-03-21", Some("bad"), Some("2026-03-30"), Some("1")), vec!["2026-03-21"]);
        assert_eq!(solar_analysis_dates("2026-03-21", None, None, None).len(), 30);
        assert_eq!(solar_analysis_dates("2026-03-21", None, None, Some("500")).len(), 90);
        assert_eq!(solar_analysis_dates("2026-03-21", Some("2025-01-01"), Some("2026-03-21"), None).len(), 90);
    }

    #[test]
    fn chart_day_parses_5_minute_points_from_local_midnight() {
        let chart = json!({"pvOutputKwh": "14.2", "storageMateDTOS": [
            {"field": "pvElectricity", "name": "PV", "unit": "W", "data": ["0", "1200.5", ""]},
            {"field": "backupLoad", "name": "Home Load", "unit": "W", "data": ["300", "400", "x"]}
        ]});
        let pts = parse_chart_day(&chart, "2026-03-21", "America/Sao_Paulo");
        assert_eq!(pts.len(), 3);
        assert_eq!(pts[0].timestamp, 1_774_062_000_000); // 2026-03-21T03:00Z
        assert_eq!(pts[1].timestamp - pts[0].timestamp, 300_000);
        assert_eq!(pts[1].pv_electricity, 1200.5);
        assert_eq!(pts[2].pv_electricity, 0.0);
        assert_eq!(pts[2].backup_load, 0.0);
        assert_eq!(pv_output_kwh(&chart), 14.2);
        let v = serde_json::to_value(pts[1]).unwrap();
        assert_eq!(v["backupLoad"], 400.0);
        assert_eq!(v["genTotalPower"], 0.0);
    }

    #[test]
    fn daily_stats_and_analysis() {
        let day = |pv: f64, load: f64, grid: f64| -> Vec<TimelinePoint> {
            (0..12).map(|i| TimelinePoint { timestamp: i * 300_000, pv_electricity: pv, backup_load: load, grid_input: grid, ..Default::default() }).collect()
        };
        let s = compute_daily_stats("2026-03-07", &day(3000.0, 1000.0, 250.0), 15.2);
        assert_eq!(s.consumption_kwh, 1.0);
        assert_eq!(s.grid_import_kwh, 0.25);
        assert_eq!(s.self_sufficiency_pct, 75.0);
        assert_eq!(s.peak_pv_w, 3000.0);
        assert_eq!(s.pv_kwh, 15.2);

        let dates: Vec<String> = vec!["2026-03-07".into(), "2026-03-08".into(), "2026-03-09".into()];
        let days: Vec<(DailyStats, Vec<TimelinePoint>)> = vec![
            (compute_daily_stats("2026-03-07", &day(3000.0, 1000.0, 0.0), 15.0), day(3000.0, 1000.0, 0.0)),
            (compute_daily_stats("2026-03-08", &day(800.0, 1200.0, 500.0), 3.0), day(800.0, 1200.0, 500.0)),
            (compute_daily_stats("2026-03-09", &day(2000.0, 500.0, 0.0), 10.0), day(2000.0, 500.0, 0.0)),
        ];
        let body = analysis_body("felicity-1", "station-1", &dates, &days, Some(4.8));
        assert_eq!(body["analyzedDays"], 3);
        assert_eq!(body["estimatedSystemKwp"], 3.0);
        assert_eq!(body["summary"]["avgDailyProductionKwh"], 9.33);
        assert_eq!(body["scenarios"]["bestProduction"]["date"], "2026-03-07");
        assert_eq!(body["scenarios"]["worstCase"]["date"], "2026-03-08");
        assert_eq!(body["scenarios"]["lowestConsumption"]["date"], "2026-03-09");
        assert_eq!(body["weekTimelines"].as_array().unwrap().len(), 3);
        assert_eq!(body["currentBatteryKwh"], 4.8);
        assert_eq!(body["dailyStats"][0]["selfSufficiencyPct"], 100.0);

        let none = analysis_body("d", "p", &dates[..1], &days[..1], None);
        assert!(none["scenarios"].is_null());
        assert!(none["currentBatteryKwh"].is_null());
    }
}

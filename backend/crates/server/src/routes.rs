//! HTTP API. Paths, status codes and JSON shapes are the public NunSolar API.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::Arc;

use axum::extract::{Path, Query};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::routing::{get, post};
use axum::{Extension, Json, Router};
use nunsolar_core::{event_type, now_ms, Device, Rule};
use nunsolar_rules as rules;
use serde::Deserialize;
use serde_json::{json, Map, Value};

use crate::app::{to_latest, App};
use crate::onboarding::{self, clean_credentials, descriptor, device_status_json, expected_seconds_for, OnboardingError, CATALOGUE};

pub type Ext = Extension<Arc<App>>;

pub struct ApiError(StatusCode, Value);

impl IntoResponse for ApiError {
    fn into_response(self) -> Response {
        (self.0, Json(self.1)).into_response()
    }
}

impl From<anyhow::Error> for ApiError {
    fn from(e: anyhow::Error) -> Self {
        tracing::error!("request failed: {e:#}");
        ApiError(StatusCode::INTERNAL_SERVER_ERROR, json!({"error": "Internal server error"}))
    }
}

impl From<OnboardingError> for ApiError {
    fn from(e: OnboardingError) -> Self {
        ApiError(StatusCode::from_u16(e.status()).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), e.body())
    }
}

fn err(status: u16, msg: impl Into<String>) -> ApiError {
    ApiError(StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), json!({"error": msg.into()}))
}

type R<T = Json<Value>> = Result<T, ApiError>;

fn ok(v: impl serde::Serialize) -> R {
    Ok(Json(serde_json::to_value(v).map_err(anyhow::Error::from)?))
}

pub fn api<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
        .route("/api/system/status", get(system_status))
        .route("/api/live/config", get(live_config))
        .route("/api/auth/me", get(|| async { err(401, "Not signed in") }))
        .route("/api/devices", get(list_devices).post(create_device))
        .route("/api/devices/{id}", get(get_device).put(update_device).delete(delete_device))
        .route("/api/devices/{id}/command", post(device_command))
        .route("/api/devices/{id}/controls", get(device_controls))
        .route("/api/devices/{id}/test-connection", post(test_connection))
        .route("/api/devices/{id}/readings/latest", get(device_latest))
        .route("/api/devices/{id}/readings", get(device_readings))
        .route("/api/devices/{id}/print-jobs", get(device_print_jobs))
        .route("/api/readings/latest", get(latest_all))
        .route("/api/events", get(events))
        .route("/api/print-jobs", get(print_jobs))
        .route("/api/rules", get(list_rules).post(create_rule))
        .route("/api/rules/{id}", get(get_rule).put(update_rule).delete(delete_rule))
        .route("/api/rules/{id}/test", post(test_rule))
        .route("/api/rules/{id}/trigger", post(trigger_rule))
        .route("/api/settings", get(get_settings).put(put_settings))
        .route("/api/telegram/test", post(telegram_test))
        .route("/api/onboarding/providers", get(onboarding_providers))
        .route("/api/onboarding/status", get(onboarding_status))
        .route("/api/onboarding/{provider}/connect", post(onboarding_connect))
        .route("/api/onboarding/{provider}/scan", post(onboarding_scan))
        .route("/api/onboarding/{provider}/devices", post(onboarding_add))
        .route("/api/demo/reset", post(demo_reset))
        .merge(crate::routes_energy::router())
        .merge(crate::routes_dashboard::router())
        .merge(crate::routes_devices_extra::router())
        .merge(crate::routes_settings_extra::router())
        .merge(crate::routes_library::router())
        .merge(crate::routes_maintenance::router())
        .merge(crate::routes_cameras::router())
        .merge(crate::routes_cast::router())
        .merge(crate::routes_assistant::router())
        .merge(crate::routes_offgrid::router())
        .merge(crate::routes_payback::router())
        .merge(crate::energy_forecast::router())
}

// ── System ───────────────────────────────────────────────────────────────

async fn system_status(Extension(app): Ext) -> R {
    let s = app.store.settings()?;
    let num = |k: &str, d: f64| s.get(k).and_then(|v| v.parse::<f64>().ok()).unwrap_or(d);
    let mut body = json!({
        "status": "running",
        "uptime": now_ms() - app.start_time,
        "collectors": Value::Object(app.collectors.running_map()),
        "timezone": app.timezone(),
        "energy": {
            "electricityPrice": num("electricity_price", 0.0),
            "currency": s.get("currency").cloned().unwrap_or_else(|| "R$".into()),
            "co2Factor": num("co2_factor", 0.4),
        },
    });
    if app.is_demo() {
        body["demo"] = json!(true);
    }
    Ok(Json(body))
}

async fn live_config(Extension(app): Ext) -> R {
    let mut v = serde_json::to_value(app.live.config().browser_config()).map_err(anyhow::Error::from)?;
    v["connected"] = json!(app.live.is_connected().await);
    Ok(Json(v))
}

// ── Devices ──────────────────────────────────────────────────────────────

/// Secrets that never leave the API (`has*` flags tell the dashboard one is stored).
const SECRETS: [(&str, &str, &str, &str); 3] = [
    ("intelbras_camera", "onvif", "password", "hasPassword"),
    ("felicity_inverter", "fsolar_cloud", "cloudPassword", "hasCloudPassword"),
    ("bambu_printer", "bambu_lan", "accessCode", "hasAccessCode"),
];

pub fn public_device(mut d: Device) -> Device {
    for (kind, conn, field, flag) in SECRETS {
        if d.kind == kind && d.connection_type() == conn {
            if let Some(o) = d.connection_info.as_object_mut() {
                let has = o.remove(field).map_or(false, |v| v.as_str().map_or(!v.is_null(), |s| !s.is_empty()));
                o.insert(flag.into(), json!(has));
            }
        }
    }
    // SRNE and Felicity cloud passwords live in connectionInfo too.
    if d.kind == "srne_controller" {
        if let Some(o) = d.connection_info.as_object_mut() {
            o.remove("password");
        }
    }
    d
}

/// Incoming body (public shape) on top of the stored device: blank secrets keep the stored value.
fn keep_stored_secrets(updated: &mut Device, existing: Option<&Device>) {
    for (kind, conn, field, flag) in SECRETS.iter().chain(std::iter::once(&("srne_controller", "srne_cloud", "password", "hasPassword"))) {
        if updated.kind != *kind || updated.connection_type() != *conn {
            continue;
        }
        let stored = existing
            .filter(|e| e.kind == *kind && e.connection_type() == *conn)
            .and_then(|e| e.connection_info.get(*field).cloned());
        if let Some(o) = updated.connection_info.as_object_mut() {
            o.remove(*flag);
            let blank = o.get(*field).map_or(true, |v| v.as_str().map_or(v.is_null(), str::is_empty));
            if blank {
                match stored {
                    Some(v) => {
                        o.insert(field.to_string(), v);
                    }
                    None => {
                        o.remove(*field);
                    }
                }
            }
        }
    }
}

async fn list_devices(Extension(app): Ext) -> R {
    ok(app.store.devices()?.into_iter().map(public_device).collect::<Vec<_>>())
}

async fn get_device(Extension(app): Ext, Path(id): Path<String>) -> R {
    match app.store.device(&id)? {
        Some(d) => ok(public_device(d)),
        None => Err(err(404, "Device not found")),
    }
}

async fn create_device(Extension(app): Ext, Json(mut body): Json<Value>) -> Result<(StatusCode, Json<Value>), ApiError> {
    let o = body.as_object_mut().ok_or_else(|| err(400, "Body must be a device object"))?;
    if o.get("id").and_then(Value::as_str).map_or(true, str::is_empty) {
        o.insert("id".into(), json!(uuid::Uuid::new_v4().to_string()));
    }
    o.entry("enabled").or_insert(json!(true));
    o.entry("connectionInfo").or_insert(json!({}));
    let mut device: Device = serde_json::from_value(body).map_err(|e| err(400, format!("Invalid device: {e}")))?;
    keep_stored_secrets(&mut device, None);
    app.store.upsert_device(&device)?;
    app.collectors.start(&device);
    app.devices_changed();
    Ok((StatusCode::CREATED, Json(serde_json::to_value(public_device(device)).map_err(anyhow::Error::from)?)))
}

async fn update_device(Extension(app): Ext, Path(id): Path<String>, Json(body): Json<Value>) -> R {
    let existing = app.store.device(&id)?.ok_or_else(|| err(404, "Device not found"))?;
    let mut merged = serde_json::to_value(&existing).map_err(anyhow::Error::from)?;
    if let (Some(m), Some(b)) = (merged.as_object_mut(), body.as_object()) {
        for (k, v) in b {
            m.insert(k.clone(), v.clone());
        }
        m.insert("id".into(), json!(id));
    }
    let mut device: Device = serde_json::from_value(merged).map_err(|e| err(400, format!("Invalid device: {e}")))?;
    keep_stored_secrets(&mut device, Some(&existing));
    nunsolar_tuya::siblings::keep_identity(&mut device, Some(&existing));
    // The buttons of one multi-switch are reached the same way: a change to one applies to all.
    let siblings = nunsolar_tuya::siblings::sibling_updates(&existing, &device, &app.store.devices()?);
    app.store.upsert_device(&device)?;
    for sibling in &siblings {
        app.store.upsert_device(sibling)?;
    }
    app.collectors.start(&device);
    for sibling in &siblings {
        app.collectors.start(sibling);
    }
    app.devices_changed();
    ok(public_device(device))
}

async fn delete_device(Extension(app): Ext, Path(id): Path<String>) -> Result<StatusCode, ApiError> {
    if app.store.device(&id)?.is_none() {
        return Err(err(404, "Device not found"));
    }
    app.collectors.stop(&id);
    app.store.delete_device(&id)?;
    app.devices_changed();
    Ok(StatusCode::NO_CONTENT)
}

fn parse_commands(body: &Value) -> Option<Vec<(String, Value)>> {
    let arr = body.get("commands")?.as_array()?;
    if arr.is_empty() {
        return None;
    }
    Some(
        arr.iter()
            .map(|c| {
                let code = c.get("code").map(|v| v.as_str().map(str::to_string).unwrap_or_else(|| v.to_string())).unwrap_or_default();
                (code, c.get("value").cloned().unwrap_or(Value::Null))
            })
            .collect(),
    )
}

async fn device_command(Extension(app): Ext, Path(id): Path<String>, Json(body): Json<Value>) -> R {
    let device = app.store.device(&id)?.ok_or_else(|| err(404, "Device not found"))?;
    let cmds = parse_commands(&body).ok_or_else(|| err(400, "commands array is required"))?;
    match app.device_command(&device, &cmds).await {
        Ok(v) => Ok(Json(v)),
        Err((status, msg)) => Err(err(status, msg)),
    }
}

async fn device_controls(Extension(app): Ext, Path(id): Path<String>) -> R {
    let device = app.store.device(&id)?.ok_or_else(|| err(404, "Device not found"))?;
    match device.kind.as_str() {
        "srne_controller" => {
            let latest: HashMap<String, (f64, i64)> =
                app.store.latest_by_device(&id)?.into_iter().map(|r| (r.metric_name, (r.value, r.timestamp))).collect();
            Ok(Json(nunsolar_srne::controls_json(&id, &latest)))
        }
        "ecoflow_delta" if app.is_demo() => Ok(Json(json!({
            "deviceId": id, "type": device.kind,
            "backupReserveSoc": 20, "backupReserveEnabled": true, "acChargeWatts": 400,
            "maxChargeSoc": 100, "minDischargeSoc": 5, "carPort": false, "usb": true, "acOutput": true,
            "updatedAt": now_ms()
        }))),
        "ecoflow_delta" => {
            let host = crate::connectors::host(&app.store, &app.live, &app.cfg.server.timezone);
            match nunsolar_ecoflow::controls_snapshot(host.as_ref(), &device).await {
                Ok(c) => {
                    let mut v = serde_json::to_value(c).map_err(anyhow::Error::from)?;
                    v["deviceId"] = json!(id);
                    v["type"] = json!(device.kind);
                    v["updatedAt"] = json!(now_ms());
                    Ok(Json(v))
                }
                Err(e) if e.to_string().contains("not configured") => Err(err(400, "EcoFlow API not configured")),
                Err(e) => Err(err(502, format!("EcoFlow read failed: {e}"))),
            }
        }
        // Smart plugs/switches (e.g. "Felicity Sistema 24v", the 24 V charger): on/off and what they draw now.
        "tuya_plug" | "tuya_switch" => {
            let latest: HashMap<String, (f64, i64)> =
                app.store.latest_by_device(&id)?.into_iter().map(|r| (r.metric_name, (r.value, r.timestamp))).collect();
            Ok(Json(plug_controls_json(&id, &device.kind, &device.name, &latest)))
        }
        other => Err(err(400, format!("No dashboard controls for device type: {other}"))),
    }
}

/** `GET /api/devices/:id/controls` for a Tuya plug/switch: `{ switch, powerW, updatedAt }` (nulls when never read). */
fn plug_controls_json(id: &str, kind: &str, name: &str, latest: &HashMap<String, (f64, i64)>) -> serde_json::Value {
    let sw = latest.get("switch_state");
    let power = latest.get("power_consumption");
    json!({
        "deviceId": id, "type": kind, "name": name,
        "switch": sw.map(|(v, _)| *v != 0.0),
        "powerW": power.map(|(v, _)| *v),
        "updatedAt": sw.or(power).map(|(_, t)| *t),
    })
}

#[cfg(test)]
mod plug_controls_tests {
    use super::*;

    #[test]
    fn plug_controls_report_switch_power_and_time() {
        let mut latest = HashMap::new();
        assert_eq!(
            plug_controls_json("p", "tuya_plug", "Felicity Sistema 24v", &latest),
            json!({"deviceId": "p", "type": "tuya_plug", "name": "Felicity Sistema 24v", "switch": null, "powerW": null, "updatedAt": null})
        );
        latest.insert("switch_state".to_string(), (1.0, 1000));
        latest.insert("power_consumption".to_string(), (421.8, 1000));
        let v = plug_controls_json("p", "tuya_plug", "Felicity Sistema 24v", &latest);
        assert_eq!(v["switch"], json!(true));
        assert_eq!(v["powerW"], json!(421.8));
        assert_eq!(v["updatedAt"], json!(1000));
    }
}

async fn test_connection(Extension(app): Ext, Path(id): Path<String>) -> R {
    let device = app.store.device(&id)?.ok_or_else(|| err(404, "Device not found"))?;
    if device.kind == "felicity_inverter" {
        if device.connection_type() != "fsolar_cloud" {
            return Err(err(400, "Test connection only available for FSolar Cloud devices"));
        }
        if app.is_demo() {
            return Ok(Json(json!({"success": true, "stationId": device.conn_str("cloudStationId")})));
        }
        return Err(err(503, "Felicity cloud client not available — collector may not be running"));
    }
    if device.kind == "intelbras_camera" && device.connection_type() == "onvif" {
        if app.is_demo() {
            let host = device.conn_str("host").unwrap_or("");
            return Ok(Json(json!({"success": true, "manufacturer": "Intelbras", "model": "iM7 Full Color",
                "serial": format!("DEMO{}", host.chars().filter(char::is_ascii_digit).collect::<String>().chars().rev().take(6).collect::<Vec<_>>().into_iter().rev().collect::<String>()),
                "firmware": "demo"})));
        }
        return Err(err(503, "ONVIF probe not available"));
    }
    Err(err(400, format!("Test connection not supported for device type: {}", device.kind)))
}

// ── Readings ─────────────────────────────────────────────────────────────

#[derive(Deserialize)]
struct HistoryQ {
    metric: Option<String>,
    from: Option<String>,
    to: Option<String>,
    limit: Option<String>,
    /// Evenly spaced samples instead of every row (2..=2000), like the closed build.
    points: Option<String>,
}

fn int(v: &Option<String>) -> Option<i64> {
    v.as_deref().and_then(|s| s.trim().parse::<f64>().ok()).map(|f| f as i64)
}

async fn device_latest(Extension(app): Ext, Path(id): Path<String>) -> R {
    ok(app.store.latest_by_device(&id)?)
}

async fn device_readings(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<HistoryQ>) -> R {
    let Some(metric) = q.metric.filter(|m| !m.is_empty()) else { return ok(app.store.latest_by_device(&id)?) };
    let now = now_ms();
    let from = int(&q.from).unwrap_or(now - 86_400_000);
    let to = int(&q.to).unwrap_or(now);
    if let Some(points) = int(&q.points).filter(|p| *p > 0) {
        if to > from {
            return ok(app.store.sampled_history(&id, &metric, from, to, points.clamp(2, 2000))?);
        }
    }
    ok(app.store.history(&id, &metric, from, to, int(&q.limit).unwrap_or(1000))?)
}

/// `?at=<ISO|ms>` replays a past moment.
pub fn parse_at(at: Option<&str>) -> Option<i64> {
    let a = at?.trim();
    if a.is_empty() {
        return None;
    }
    if let Ok(n) = a.parse::<f64>() {
        return Some(n as i64);
    }
    chrono::DateTime::parse_from_rfc3339(a).ok().map(|d| d.timestamp_millis()).or_else(|| {
        chrono::NaiveDateTime::parse_from_str(a, "%Y-%m-%dT%H:%M").ok().map(|n| n.and_utc().timestamp_millis())
    })
}

async fn latest_all(Extension(app): Ext, Query(q): Query<HashMap<String, String>>) -> R {
    let all = app.store.latest_all(parse_at(q.get("at").map(String::as_str)))?;
    let mut out = Map::new();
    for (d, metrics) in all {
        let m: Map<String, Value> = metrics
            .into_iter()
            .map(|(k, r)| {
                let mut v = json!({"value": r.value, "timestamp": r.timestamp});
                if let Some(u) = r.unit {
                    v["unit"] = json!(u);
                }
                (k, v)
            })
            .collect();
        out.insert(d, Value::Object(m));
    }
    Ok(Json(Value::Object(out)))
}

// ── Events ───────────────────────────────────────────────────────────────

async fn events(Extension(app): Ext, Query(q): Query<HashMap<String, String>>) -> R {
    let limit = q.get("limit").and_then(|l| l.parse().ok()).unwrap_or(50);
    if let Some(t) = q.get("type").filter(|t| !t.is_empty()) {
        return ok(app.store.events_by_type(t, limit)?);
    }
    if let (Some(f), Some(t)) = (q.get("from").and_then(|v| v.parse().ok()), q.get("to").and_then(|v| v.parse().ok())) {
        return ok(app.store.events_range(f, t, limit)?);
    }
    ok(app.store.recent_events(limit)?)
}

fn print_jobs_of(app: &App, q: &HashMap<String, String>, device: Option<&str>) -> R {
    let limit = q.get("limit").and_then(|l| l.parse::<i64>().ok()).unwrap_or(200).clamp(1, 1000);
    let since = q.get("since").and_then(|s| s.parse::<i64>().ok());
    let mut jobs: Vec<Value> = app
        .store
        .events_by_type(event_type::PRINT_JOB, limit)?
        .into_iter()
        .filter_map(|e| {
            let m = e.metadata?;
            let name = m.get("name")?.as_str()?.to_string();
            let num = |k: &str, d: i64| m.get(k).and_then(Value::as_f64).map(|v| v as i64).unwrap_or(d);
            Some(json!({
                "id": e.id.unwrap_or(e.timestamp),
                "deviceId": m.get("deviceId").and_then(Value::as_str).unwrap_or(""),
                "name": name, "gcodeFile": m.get("gcodeFile"), "taskId": m.get("taskId"),
                "startedAt": num("startedAt", e.timestamp), "endedAt": num("endedAt", e.timestamp),
                "result": m.get("result").and_then(Value::as_str).unwrap_or("finished"),
                "totalLayers": m.get("totalLayers"),
            }))
        })
        .filter(|j| since.map_or(true, |s| j["endedAt"].as_i64().unwrap_or(0) > s))
        .filter(|j| device.map_or(true, |d| j["deviceId"] == d))
        .collect();
    jobs.sort_by_key(|j| j["endedAt"].as_i64().unwrap_or(0));
    Ok(Json(Value::Array(jobs)))
}

async fn print_jobs(Extension(app): Ext, Query(q): Query<HashMap<String, String>>) -> R {
    print_jobs_of(&app, &q, None)
}

async fn device_print_jobs(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<HashMap<String, String>>) -> R {
    print_jobs_of(&app, &q, Some(&id))
}

// ── Rules ────────────────────────────────────────────────────────────────

async fn list_rules(Extension(app): Ext) -> R {
    ok(app.store.rules()?)
}

async fn get_rule(Extension(app): Ext, Path(id): Path<String>) -> R {
    match app.store.rule(&id)? {
        Some(r) => ok(r),
        None => Err(err(404, "Rule not found")),
    }
}

async fn create_rule(Extension(app): Ext, Json(mut body): Json<Value>) -> Result<(StatusCode, Json<Value>), ApiError> {
    if let Some(e) = rules::validate_rule_body(&body) {
        return Err(err(400, e));
    }
    let o = body.as_object_mut().ok_or_else(|| err(400, "Body must be a rule object"))?;
    if o.get("id").and_then(Value::as_str).map_or(true, str::is_empty) {
        o.insert("id".into(), json!(uuid::Uuid::new_v4().to_string()));
    }
    o.entry("enabled").or_insert(json!(true));
    o.entry("cooldownMs").or_insert(json!(60000));
    o.entry("actions").or_insert(json!([]));
    let rule: Rule = serde_json::from_value(body.clone()).map_err(|e| err(400, format!("Invalid rule: {e}")))?;
    app.store.upsert_rule(&rule)?;
    Ok((StatusCode::CREATED, Json(body)))
}

async fn update_rule(Extension(app): Ext, Path(id): Path<String>, Json(body): Json<Value>) -> R {
    let existing = app.store.rule(&id)?.ok_or_else(|| err(404, "Rule not found"))?;
    if let Some(e) = rules::validate_rule_body(&body) {
        return Err(err(400, e));
    }
    let mut merged = serde_json::to_value(&existing).map_err(anyhow::Error::from)?;
    if let (Some(m), Some(b)) = (merged.as_object_mut(), body.as_object()) {
        for (k, v) in b {
            m.insert(k.clone(), v.clone());
        }
        m.insert("id".into(), json!(id));
    }
    let rule: Rule = serde_json::from_value(merged).map_err(|e| err(400, format!("Invalid rule: {e}")))?;
    app.store.upsert_rule(&rule)?;
    ok(rule)
}

async fn delete_rule(Extension(app): Ext, Path(id): Path<String>) -> Result<StatusCode, ApiError> {
    app.store.delete_rule(&id)?;
    Ok(StatusCode::NO_CONTENT)
}

async fn test_rule(Extension(app): Ext, Path(id): Path<String>) -> R {
    let rule = app.store.rule(&id)?.ok_or_else(|| err(404, "Rule not found"))?;
    let latest = to_latest(&app.store.latest_all(None)?);
    let triggered = rules::evaluate(&rule.condition, &latest, None, &app.timezone(), now_ms());
    let mut body = json!({"ruleId": rule.id, "triggered": triggered});
    if rules::has_change_condition(&rule.condition) {
        body["note"] = json!("Value-changed conditions are evaluated by the engine between two readings and always report false here");
    }
    Ok(Json(body))
}

async fn trigger_rule(Extension(app): Ext, Path(id): Path<String>) -> Result<(StatusCode, Json<Value>), ApiError> {
    let rule = app.store.rule(&id)?.ok_or_else(|| err(404, "Rule not found"))?;
    let latest = to_latest(&app.store.latest_all(None)?);
    let mut context = rules::condition_context(&rule.condition, &latest, None);
    if let Some(c) = context.as_mut() {
        if let Some(d) = c.device_id.clone() {
            c.device = Some(app.device_name(&d).unwrap_or_else(|| d.clone()));
            if let (Some(m), Some(v), Some(ts)) = (c.metric.clone(), c.value, c.timestamp) {
                if rules::has_change_condition(&rule.condition) {
                    if let Some(prev) = app.store.previous_reading(&d, &m, ts)? {
                        c.previous = Some(prev.value);
                        c.delta = Some(v - prev.value);
                    }
                }
            }
        }
    }
    let executor = app.executor();
    let run = rules::run_rule_actions(&rule, &executor, rules::RunOptions { now: now_ms(), context, ..Default::default() }).await;
    let results: Vec<Value> = run
        .results
        .iter()
        .map(|r| json!({"type": r.kind, "ok": r.outcome != "failed", "error": r.error, "outcome": r.outcome, "fallback": r.fallback}))
        .collect();
    let status = if run.any_failed { StatusCode::MULTI_STATUS } else { StatusCode::OK };
    Ok((
        status,
        Json(json!({"ruleId": rule.id, "ruleName": rule.name, "forced": true, "success": !run.any_failed, "stopped": run.stopped, "results": results})),
    ))
}

// ── Settings ─────────────────────────────────────────────────────────────

/// Keys other parts of the server own: the settings page neither shows nor overwrites them.
fn is_internal(k: &str) -> bool {
    matches!(k, "telegram_update_offset" | "telegram_recent_chats" | "cast_devices" | "tv_base_url" | "cast_scan_subnets")
}

/// Page-only preferences: no collector reads them, so saving them alone does not restart the collectors.
const UI_ONLY_KEYS: &[&str] = &["ac_presets"];

/// Whether saving these keys must restart the collectors (new credentials / intervals).
fn restarts_collectors<'a>(mut keys: impl Iterator<Item = &'a String>) -> bool {
    keys.any(|k| !UI_ONLY_KEYS.contains(&k.as_str()))
}

fn visible(all: BTreeMap<String, String>) -> Value {
    Value::Object(all.into_iter().filter(|(k, _)| !is_internal(k)).map(|(k, v)| (k, Value::String(v))).collect())
}

async fn get_settings(Extension(app): Ext) -> R {
    Ok(Json(visible(app.store.settings()?)))
}

async fn put_settings(Extension(app): Ext, Json(body): Json<Value>) -> R {
    let o = body.as_object().ok_or_else(|| err(400, "Request body must be a JSON object of key-value pairs"))?;
    let cleaned: BTreeMap<String, String> = o
        .iter()
        .filter(|(k, _)| !is_internal(k))
        .filter_map(|(k, v)| v.as_str().map(|s| (k.clone(), s.trim().to_string())))
        .collect();
    app.store.set_settings(&cleaned)?;
    // Collectors pick up new credentials / intervals.
    if !app.is_demo() && restarts_collectors(cleaned.keys()) {
        app.collectors.stop_all();
        app.start_all_collectors();
    }
    Ok(Json(visible(app.store.settings()?)))
}

async fn telegram_test(Extension(app): Ext) -> R {
    match app.telegram_test().await {
        Ok(()) => Ok(Json(json!({"success": true}))),
        Err((s, m)) => Err(err(s, m)),
    }
}

// ── Onboarding ───────────────────────────────────────────────────────────

fn adapter(app: &App, id: &str) -> Result<(&'static onboarding::Descriptor, Arc<dyn onboarding::Adapter>), OnboardingError> {
    let d = descriptor(id).ok_or_else(|| OnboardingError::new("unknown_provider", format!("There is no connector called \"{id}\".")))?;
    let a = app.adapters.get(d.id).cloned().ok_or_else(|| OnboardingError::new("unknown_provider", format!("There is no connector called \"{id}\".")))?;
    Ok((d, a))
}

async fn onboarding_providers(Extension(app): Ext) -> R {
    let devices = app.store.devices()?;
    let providers: Vec<Value> = CATALOGUE
        .iter()
        .map(|p| {
            let st = app.adapters.get(p.id).map(|a| a.state());
            let mut v = json!({
                "id": p.id,
                "available": st.as_ref().map_or(false, |s| s.available),
                "connected": st.as_ref().map_or(false, |s| s.available && s.connected),
                "deviceCount": devices.iter().filter(|d| p.device_types.contains(&d.kind.as_str())).count(),
            });
            if let Some(s) = &st {
                if let Some(r) = &s.unavailable_reason {
                    v["unavailableReason"] = json!(r);
                }
                if let Some(l) = &s.account_label {
                    v["accountLabel"] = json!(l);
                }
            }
            v
        })
        .collect();
    Ok(Json(json!({"demo": app.is_demo(), "authRequired": false, "providers": providers})))
}

async fn onboarding_connect(Extension(app): Ext, Path(provider): Path<String>, body: Option<Json<Value>>) -> R {
    let (d, a) = adapter(&app, &provider)?;
    let st = a.state();
    if !st.available {
        return Err(OnboardingError::new("not_available", st.unavailable_reason.unwrap_or_else(|| "This connector is not available on this server.".into())).into());
    }
    let raw = body.map(|b| b.0).and_then(|b| b.get("credentials").cloned()).filter(|c| !c.is_null());
    let creds = match raw {
        Some(r) => Some(clean_credentials(d, &r)?),
        None if !st.connected && d.fields.iter().any(|f| f.required) => Some(clean_credentials(d, &json!({}))?),
        None => None,
    };
    let found = a.connect(creds, app.store.devices()?).await?;
    let (session_id, keyed) = app.sessions.create(d.id, found.devices, now_ms());
    let devices: Vec<Value> = keyed
        .iter()
        .map(|(k, f)| {
            let mut v = json!({"key": k, "name": f.name, "kind": f.kind, "alreadyAdded": f.already_added});
            for (key, val) in [("model", &f.model), ("detail", &f.detail), ("existingDeviceId", &f.existing_device_id), ("mode", &f.mode)] {
                if let Some(x) = val {
                    v[key] = json!(x);
                }
            }
            if let Some(o) = f.online {
                v["online"] = json!(o);
            }
            v
        })
        .collect();
    let mut body = json!({"sessionId": session_id, "account": {"label": found.account_label}, "devices": devices});
    if !found.warnings.is_empty() {
        body["warnings"] = json!(found.warnings);
    }
    Ok(Json(body))
}

async fn onboarding_scan(Extension(app): Ext, Path(provider): Path<String>) -> R {
    let (d, a) = adapter(&app, &provider)?;
    let st = a.state();
    if !st.available {
        return Err(OnboardingError::new("not_available", st.unavailable_reason.unwrap_or_else(|| "This connector is not available on this server.".into())).into());
    }
    let devices = app.store.devices()?;
    let scan = if d.can_scan { a.scan(devices) } else { None };
    let Some(scan) = scan else {
        return Err(OnboardingError::new(
            "not_available",
            format!("{} devices cannot be searched for on the network. Enter the details instead.", d.brand),
        )
        .into());
    };
    Ok(Json(json!({"found": scan.await?})))
}

async fn onboarding_add(Extension(app): Ext, Path(provider): Path<String>, body: Option<Json<Value>>) -> R {
    let (d, a) = adapter(&app, &provider)?;
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let session_id = body.get("sessionId").and_then(Value::as_str).filter(|s| !s.is_empty());
    let session_id = session_id.ok_or_else(|| OnboardingError::new("invalid_input", "\"sessionId\" is required: call connect first.").field("sessionId"))?;
    let wanted = body.get("devices").and_then(Value::as_array).filter(|a| !a.is_empty());
    let wanted = wanted.ok_or_else(|| OnboardingError::new("invalid_input", "\"devices\" must list at least one device to add.").field("devices"))?;
    if wanted.len() > 50 {
        return Err(OnboardingError::new("invalid_input", "At most 50 devices can be added in one call.").field("devices").into());
    }
    let now = now_ms();
    let session_devices = app
        .sessions
        .with(session_id, d.id, now, |s| s.devices.clone())
        .ok_or_else(|| OnboardingError::new("session_expired", "This connection has expired (they last 15 minutes). Connect again to get a fresh list."))?;

    let mut results: Vec<Value> = vec![];
    let mut to_create: Vec<(usize, String, onboarding::FoundDevice, String)> = vec![];
    let mut seen = HashSet::new();
    for item in wanted {
        let key = item.get("key").and_then(Value::as_str).unwrap_or("").to_string();
        let name: String = item.get("name").and_then(Value::as_str).map(|n| n.trim().chars().take(80).collect()).unwrap_or_default();
        let Some((_, found)) = session_devices.iter().find(|(k, _)| *k == key) else {
            results.push(json!({"key": key, "ok": false, "name": name, "code": "invalid_input",
                "error": "This device key does not belong to this connection. Use the keys returned by connect."}));
            continue;
        };
        if !seen.insert(key.clone()) {
            continue;
        }
        if let (true, Some(eid)) = (found.already_added, &found.existing_device_id) {
            if let Some(existing) = app.store.device(eid)? {
                let started = app.collectors.status(&existing.id).map_or(false, |s| s.state == "running");
                results.push(json!({"key": key, "ok": true, "name": existing.name, "deviceId": existing.id, "started": started}));
                continue;
            }
        }
        let n = if name.is_empty() { found.name.clone() } else { name };
        to_create.push((results.len(), key.clone(), found.clone(), n.clone()));
        results.push(json!({"key": key, "ok": false, "name": n}));
    }
    let outcomes = if to_create.is_empty() { vec![] } else { a.add(to_create.iter().map(|t| (t.2.clone(), t.3.clone())).collect()).await };
    for (i, (idx, key, _, name)) in to_create.iter().enumerate() {
        match outcomes.get(i) {
            Some(Ok((device, extras))) => {
                app.store.upsert_device(device)?;
                for x in extras {
                    app.store.upsert_device(x)?;
                }
                let started = app.collectors.start(device);
                app.sessions.with(session_id, d.id, now, |s| {
                    if let Some((_, f)) = s.devices.iter_mut().find(|(k, _)| k == key) {
                        f.already_added = true;
                        f.existing_device_id = Some(device.id.clone());
                    }
                });
                let mut r = json!({"key": key, "ok": true, "name": device.name, "deviceId": device.id, "started": started});
                if !started && !onboarding::NO_COLLECTOR_TYPES.contains(&device.kind.as_str()) {
                    if let Some(e) = app.collectors.status(&device.id).and_then(|s| s.last_error) {
                        r["error"] = json!(e);
                    }
                }
                results[*idx] = r;
                tracing::info!(provider = d.id, device = %device.id, "onboarding: device added");
            }
            Some(Err(e)) => results[*idx] = json!({"key": key, "ok": false, "name": name, "code": e.code, "error": e.message}),
            None => results[*idx] = json!({"key": key, "ok": false, "name": name, "code": "failed", "error": "This device could not be prepared."}),
        }
    }
    app.devices_changed();
    Ok(Json(json!({"results": results})))
}

async fn onboarding_status(Extension(app): Ext, Query(q): Query<HashMap<String, String>>) -> R {
    let mut ids: Vec<String> = vec![];
    for id in q.get("ids").map(String::as_str).unwrap_or("").split(',').map(str::trim).filter(|s| !s.is_empty()) {
        if !ids.iter().any(|x| x == id) {
            ids.push(id.to_string());
        }
    }
    if ids.is_empty() {
        return Err(OnboardingError::new("invalid_input", "Pass the device ids to check: ?ids=<id>,<id>.").field("ids").into());
    }
    if ids.len() > 50 {
        return Err(OnboardingError::new("invalid_input", "At most 50 ids per call.").field("ids").into());
    }
    let now = now_ms();
    let mut devices = vec![];
    for id in ids {
        if let Some(d) = app.store.device(&id)? {
            let expected = if app.is_demo() { 5 } else { expected_seconds_for(&d.kind) };
            devices.push(device_status_json(&d, app.collectors.status(&id), &app.store.latest_by_device(&id)?, expected, now));
        }
    }
    Ok(Json(json!({"devices": devices})))
}

// ── Demo ─────────────────────────────────────────────────────────────────

/// Empties the simulated home (devices, readings, sign-ins). Demo servers only.
async fn demo_reset(Extension(app): Ext) -> R {
    let Some(rt) = &app.demo else { return Err(err(404, "Not found")) };
    let mut removed = 0;
    for d in app.store.devices()? {
        if d.kind == "virtual" || d.kind == "server" {
            continue;
        }
        app.collectors.stop(&d.id);
        app.store.delete_device(&d.id)?;
        removed += 1;
    }
    rt.reset();
    app.sessions.clear();
    app.devices_changed();
    Ok(Json(json!({"success": true, "removedDevices": removed})))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn dev(kind: &str, conn: Value) -> Device {
        Device { id: "d".into(), name: "D".into(), kind: kind.into(), connection_info: conn, enabled: true, last_seen: None, metadata: None }
    }

    #[test]
    fn secrets_are_stripped_and_kept_on_blank_edit() {
        let stored = dev("intelbras_camera", json!({"type":"onvif","host":"h","password":"pw"}));
        let public = public_device(stored.clone());
        assert_eq!(public.connection_info, json!({"type":"onvif","host":"h","hasPassword":true}));
        let mut edited = dev("intelbras_camera", json!({"type":"onvif","host":"h2","hasPassword":true,"password":""}));
        keep_stored_secrets(&mut edited, Some(&stored));
        assert_eq!(edited.connection_info, json!({"type":"onvif","host":"h2","password":"pw"}));
    }

    #[test]
    fn ac_presets_alone_do_not_restart_the_collectors() {
        let keys = |ks: &[&str]| ks.iter().map(|k| k.to_string()).collect::<Vec<_>>();
        assert!(!restarts_collectors(keys(&["ac_presets"]).iter()));
        assert!(restarts_collectors(keys(&["ac_presets", "electricity_price"]).iter()));
        assert!(restarts_collectors(keys(&["tuya_access_id"]).iter()));
    }

    #[tokio::test]
    async fn ac_presets_are_saved_and_read_back() {
        let mut cfg = crate::config::Config::default();
        cfg.nundb.url = "ws://127.0.0.1:9".into();
        cfg.server.rule_eval_interval_ms = 3_600_000;
        let live = nunsolar_live::Publisher::start(cfg.nundb.clone());
        let app = crate::app::App::start(cfg, nunsolar_store::Store::open_in_memory().unwrap(), live, None);
        let raw = r#"[{"name":"Work","temp":22},{"name":"Sleep","temp":16}]"#;
        let Json(saved) = put_settings(Extension(app.clone()), Json(json!({ "ac_presets": raw }))).await.ok().unwrap();
        assert_eq!(saved["ac_presets"], json!(raw));
        let Json(read) = get_settings(Extension(app)).await.ok().unwrap();
        assert_eq!(read["ac_presets"], json!(raw));
    }

    #[test]
    fn at_accepts_ms_and_iso() {
        assert_eq!(parse_at(Some("1700000000000")), Some(1_700_000_000_000));
        assert_eq!(parse_at(Some("2026-01-01T00:00:00Z")), Some(1_767_225_600_000));
        assert_eq!(parse_at(Some("")), None);
    }
}

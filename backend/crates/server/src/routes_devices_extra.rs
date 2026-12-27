//! Devices page extras: discovery (/api/discovery/*), the Tuya LAN bridge
//! overview (/api/tuya-bridge), server battery (/api/server-power*) and the
//! device watchdog (/api/device-watchdog*).
//! Handlers take `Extension<Arc<App>>` (the instance the request belongs to),
//! like crate::routes. Module-owned state: `app.ext.get::<MyState>()`.

use std::collections::{BTreeMap, HashMap};
use std::net::ToSocketAddrs;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use axum::body::Bytes;
use axum::extract::{Path, Query};
use axum::http::{header, HeaderMap, StatusCode};
use axum::response::{IntoResponse, Response};
use axum::routing::{delete, get, post};
use axum::{Extension, Json, Router};
use nunsolar_core::{event_type, now_ms, Device, EventLog, Reading, ReadingBatch};
use serde_json::{json, Value};

use crate::app::App;

type Ext = Extension<Arc<App>>;

fn err(status: u16, msg: impl Into<String>) -> Response {
    (StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), Json(json!({"error": msg.into()}))).into_response()
}

fn internal(e: anyhow::Error) -> Response {
    tracing::error!("request failed: {e:#}");
    err(500, "Internal server error")
}

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
        .route("/api/discovery/tuya", get(discovery_tuya))
        .route("/api/discovery/tuya/add", post(discovery_tuya_add))
        .route("/api/discovery/tuya/local", get(discovery_tuya_local))
        .route("/api/discovery/tuya/local/update-ip", post(discovery_tuya_local_update))
        .route("/api/discovery/ecoflow", get(discovery_ecoflow))
        .route("/api/discovery/ecoflow/add", post(discovery_ecoflow_add))
        .route("/api/tuya-bridge", get(tuya_bridge))
        .route("/api/server-power", get(server_power))
        .route("/api/server-power/report", post(server_power_report))
        .route("/api/server-power/hosts/{host}", delete(server_power_forget))
        .route("/api/device-watchdog", get(watchdog_status))
        .route("/api/device-watchdog/run", post(watchdog_run))
}

fn setting(app: &App, key: &str) -> Option<String> {
    app.store.setting(key).ok().flatten().filter(|v| !v.is_empty())
}

// ── Discovery ────────────────────────────────────────────────────────────

/// Tuya category → device type.
pub fn tuya_category_to_type(category: &str) -> &'static str {
    match category {
        "kg" | "tdq" => "tuya_switch",
        "cz" | "pc" => "tuya_plug",
        "wsdcg" | "mcs" | "ywbj" | "rqbj" | "pir" | "sj" => "tuya_sensor",
        _ => "tuya_switch",
    }
}

fn tuya_cloud_configured(app: &App) -> bool {
    setting(app, "tuya_access_key").is_some() && setting(app, "tuya_secret_key").is_some()
}

/// Lists the devices of the Tuya cloud account. The cloud listing itself comes
/// from the Tuya connector; without credentials the answer says what to set.
async fn discovery_tuya(Extension(app): Ext) -> Response {
    if !tuya_cloud_configured(&app) {
        return err(400, "Tuya credentials not configured. Set TUYA_ACCESS_KEY and TUYA_SECRET_KEY in Settings");
    }
    if app.is_demo() {
        return Json(json!([])).into_response();
    }
    err(502, "Tuya API error: cloud discovery is not available in this build; use Add device → Tuya")
}

fn new_device(name: &str, kind: &str, conn: Value) -> Device {
    Device {
        id: uuid::Uuid::new_v4().to_string(),
        name: name.to_string(),
        kind: kind.to_string(),
        connection_info: conn,
        enabled: true,
        last_seen: None,
        metadata: None,
    }
}

fn str_field<'a>(body: &'a Value, key: &str) -> &'a str {
    body.get(key).and_then(Value::as_str).unwrap_or("")
}

/// The connection of a device added from the Tuya list, or why it cannot be added.
/// `switchCode` makes it one button of a switch with several. A device with no
/// address of its own (Zigbee or Bluetooth, behind a gateway) can only be
/// reached through the cloud, and the buttons of one switch are all read the
/// same way: a new one follows `sibling`, a row of the same Tuya device.
pub fn tuya_add_connection(body: &Value, sibling: Option<&Device>, cloud_configured: bool) -> Result<Value, &'static str> {
    let (id, key, ip, category) = (str_field(body, "tuyaDeviceId"), str_field(body, "localKey"), str_field(body, "ip"), str_field(body, "category"));
    // Smoke and gas detectors are read through the cloud event log, so no alarm is skipped
    // between two polls; a smoke alarm also sleeps and never answers on the network.
    if nunsolar_tuya::is_alarm_category(category) {
        if !cloud_configured {
            return Err("Smoke and gas detectors are read through the Tuya cloud, and the Tuya cloud keys are not configured.");
        }
        return Ok(json!({"type": "tuya_cloud", "deviceId": id, "category": category}));
    }
    // Anything that is not a relay code is ignored instead of stored.
    let switch_code = Some(str_field(body, "switchCode")).filter(|c| nunsolar_tuya::is_relay_code(c));
    let cloud = ip.is_empty() || switch_code.and(sibling).map_or(false, |s| s.connection_type() == "tuya_cloud");
    if !cloud && key.is_empty() {
        return Err("This device has an address but no local key: it cannot be read on the network.");
    }
    if cloud && !cloud_configured {
        return Err("This device can only be reached through the Tuya cloud, and the Tuya cloud keys are not configured.");
    }
    let mut conn = if cloud { json!({"type": "tuya_cloud", "deviceId": id}) } else { json!({"type": "tuya_local", "deviceId": id, "localKey": key, "ip": ip}) };
    if !category.is_empty() {
        conn["category"] = json!(category);
    }
    if let Some(code) = switch_code {
        conn["switchCode"] = json!(code);
    }
    Ok(conn)
}

async fn discovery_tuya_add(Extension(app): Ext, body: Option<Json<Value>>) -> Response {
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let (id, name, kind) = (str_field(&body, "tuyaDeviceId"), str_field(&body, "name"), str_field(&body, "type"));
    if id.is_empty() || name.is_empty() {
        return err(400, "tuyaDeviceId and name are required");
    }
    let devices = app.store.devices().unwrap_or_default();
    let sibling = devices.iter().find(|d| d.kind.starts_with("tuya_") && d.conn_str("deviceId") == Some(id));
    let conn = match tuya_add_connection(&body, sibling, tuya_cloud_configured(&app)) {
        Ok(conn) => conn,
        Err(why) => return err(400, why),
    };
    let kind = if kind.is_empty() { "tuya_switch" } else { kind };
    let device = new_device(name, kind, conn);
    if let Err(e) = app.store.upsert_device(&device) {
        return internal(e);
    }
    app.collectors.start(&device);
    app.devices_changed();
    (StatusCode::CREATED, Json(serde_json::to_value(&device).unwrap_or(Value::Null))).into_response()
}

/// One Tuya UDP announcement (port 6666 carries it as plain JSON).
#[derive(Debug, Clone, PartialEq)]
pub struct TuyaAnnounce {
    pub gw_id: String,
    pub ip: String,
    pub version: String,
    pub product_key: String,
}

/// Parses an announcement: a 0x000055AA frame whose payload is JSON, or the bare JSON.
pub fn parse_tuya_announce(packet: &[u8]) -> Option<TuyaAnnounce> {
    let text = String::from_utf8_lossy(packet);
    let start = text.find('{')?;
    let end = text.rfind('}')?;
    let v: Value = serde_json::from_str(text.get(start..=end)?).ok()?;
    let gw = v.get("gwId").and_then(Value::as_str)?.to_string();
    Some(TuyaAnnounce {
        gw_id: gw,
        ip: v.get("ip").and_then(Value::as_str).unwrap_or("").to_string(),
        version: v.get("version").and_then(Value::as_str).unwrap_or("3.3").to_string(),
        product_key: v.get("productKey").and_then(Value::as_str).unwrap_or("").to_string(),
    })
}

/// Listens for Tuya broadcasts on the LAN for a few seconds.
async fn scan_tuya_lan(listen: Duration) -> anyhow::Result<Vec<TuyaAnnounce>> {
    let sock = tokio::net::UdpSocket::bind("0.0.0.0:6666").await?;
    let mut found: Vec<TuyaAnnounce> = vec![];
    let deadline = tokio::time::Instant::now() + listen;
    let mut buf = vec![0u8; 2048];
    loop {
        let left = deadline.saturating_duration_since(tokio::time::Instant::now());
        if left.is_zero() {
            break;
        }
        match tokio::time::timeout(left, sock.recv_from(&mut buf)).await {
            Ok(Ok((n, from))) => {
                if let Some(mut a) = parse_tuya_announce(&buf[..n]) {
                    if a.ip.is_empty() {
                        a.ip = from.ip().to_string();
                    }
                    if !found.iter().any(|f| f.gw_id == a.gw_id) {
                        found.push(a);
                    }
                }
            }
            Ok(Err(e)) => return Err(e.into()),
            Err(_) => break,
        }
    }
    Ok(found)
}

async fn discovery_tuya_local(Extension(app): Ext) -> Response {
    // The demo home has no real LAN to listen on.
    if app.is_demo() {
        return Json(json!([])).into_response();
    }
    let scanned = match scan_tuya_lan(Duration::from_secs(8)).await {
        Ok(s) => s,
        Err(e) => return err(500, format!("Local scan failed: {e}")),
    };
    let devices = app.store.devices().unwrap_or_default();
    let by_tuya: HashMap<&str, &Device> =
        devices.iter().filter(|d| d.kind.starts_with("tuya_")).filter_map(|d| d.conn_str("deviceId").map(|id| (id, d))).collect();
    let out: Vec<Value> = scanned
        .iter()
        .map(|s| {
            let existing = by_tuya.get(s.gw_id.as_str());
            json!({
                "tuyaDeviceId": s.gw_id,
                "ip": s.ip,
                "version": s.version,
                "productKey": s.product_key,
                "name": existing.map(|d| d.name.clone()).unwrap_or_default(),
                "localKey": existing.and_then(|d| d.conn_str("localKey")).unwrap_or(""),
                "alreadyAdded": existing.is_some(),
                "existingDeviceId": existing.map(|d| d.id.clone()),
                "connectionMode": existing.map(|d| d.connection_type().to_string()),
            })
        })
        .collect();
    Json(Value::Array(out)).into_response()
}

/// New connection info after a LAN scan: the IP (and protocol version), and
/// local mode when asked for and a local key is known.
pub fn updated_tuya_conn(conn: &Value, ip: &str, version: Option<&str>, switch_to_local: bool) -> (Value, bool) {
    let mut c = conn.clone();
    if !c.is_object() {
        c = json!({});
    }
    c["ip"] = json!(ip);
    if let Some(v) = version.filter(|v| !v.is_empty()) {
        c["protocolVersion"] = json!(v);
    }
    let has_key = c.get("localKey").and_then(Value::as_str).map_or(false, |k| !k.is_empty());
    let switched = switch_to_local && has_key;
    if switched {
        c["type"] = json!("tuya_local");
    }
    (c, switched)
}

async fn discovery_tuya_local_update(Extension(app): Ext, body: Option<Json<Value>>) -> Response {
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let tuya_id = str_field(&body, "tuyaDeviceId");
    let ip = str_field(&body, "ip");
    // The buttons of a multi-switch are several rows with the same Tuya id: all of them move together.
    let rows: Vec<Device> = app.store.devices().unwrap_or_default().into_iter().filter(|d| d.kind.starts_with("tuya_") && d.conn_str("deviceId") == Some(tuya_id)).collect();
    let Some(first_id) = rows.first().map(|d| d.id.clone()) else {
        return err(404, "Device not found");
    };
    let mut switched_any = false;
    for mut device in rows {
        let (conn, switched) = updated_tuya_conn(
            &device.connection_info,
            ip,
            body.get("version").and_then(Value::as_str),
            body.get("switchToLocal").and_then(Value::as_bool).unwrap_or(false),
        );
        switched_any |= switched;
        device.connection_info = conn;
        if let Err(e) = app.store.upsert_device(&device) {
            return internal(e);
        }
        app.collectors.start(&device);
    }
    app.devices_changed();
    Json(json!({"success": true, "deviceId": first_id, "ip": ip, "switchedToLocal": switched_any})).into_response()
}

async fn discovery_ecoflow(Extension(app): Ext) -> Response {
    if setting(&app, "ecoflow_access_key").is_none() {
        return err(400, "EcoFlow credentials not configured. Set ECOFLOW_ACCESS_KEY and ECOFLOW_SECRET_KEY in .env");
    }
    if app.is_demo() {
        return Json(json!([])).into_response();
    }
    err(502, "EcoFlow API error: discovery is not available in this build; use Add device → EcoFlow")
}

async fn discovery_ecoflow_add(Extension(app): Ext, body: Option<Json<Value>>) -> Response {
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let (serial, name) = (str_field(&body, "serialNumber"), str_field(&body, "name"));
    if serial.is_empty() || name.is_empty() {
        return err(400, "serialNumber and name are required");
    }
    let device = new_device(name, "ecoflow_delta", json!({"type": "ecoflow_api", "serialNumber": serial}));
    if let Err(e) = app.store.upsert_device(&device) {
        return internal(e);
    }
    app.collectors.start(&device);
    app.devices_changed();
    (StatusCode::CREATED, Json(serde_json::to_value(&device).unwrap_or(Value::Null))).into_response()
}

// ── Tuya LAN bridge ──────────────────────────────────────────────────────

async fn probe_tcp(ip: &str, port: u16) -> bool {
    let Some(addr) = (ip, port).to_socket_addrs().ok().and_then(|mut a| a.next()) else { return false };
    matches!(tokio::time::timeout(Duration::from_millis(1500), tokio::net::TcpStream::connect(addr)).await, Ok(Ok(_)))
}

/// Which Tuya devices are polled locally (through the bridge) and which stay on the cloud.
pub fn bridge_split(devices: &[Device]) -> (Vec<&Device>, Vec<&Device>) {
    devices.iter().filter(|d| d.kind.starts_with("tuya")).partition(|d| d.connection_type() == "tuya_local")
}

/// `{hosts, devices, cloud, cloudUsage}` from the device rows and the reachability of each.
pub fn bridge_overview(devices: &[Device], reachable: &HashMap<String, bool>, usage: Value) -> Value {
    let (local, cloud) = bridge_split(devices);
    let mut rows: Vec<Value> = local
        .iter()
        .map(|d| {
            let c = &d.connection_info;
            json!({
                "id": d.id,
                "name": d.name,
                "type": d.kind,
                "deviceId": c.get("deviceId").cloned().unwrap_or(Value::Null),
                "ip": c.get("ip").and_then(Value::as_str).unwrap_or(""),
                "port": c.get("port").and_then(Value::as_u64).unwrap_or(6668),
                "protocolVersion": c.get("protocolVersion").and_then(Value::as_str).unwrap_or("3.3"),
                "enabled": d.enabled,
                "lastSeen": d.last_seen,
                "reachable": reachable.get(&d.id).copied().unwrap_or(false),
            })
        })
        .collect();
    rows.sort_by_key(|r| r["port"].as_u64().unwrap_or(0));
    let mut hosts: Vec<(String, u32, u32)> = vec![];
    for r in &rows {
        let ip = r["ip"].as_str().unwrap_or("").to_string();
        let ok = r["reachable"].as_bool().unwrap_or(false) as u32;
        match hosts.iter_mut().find(|h| h.0 == ip) {
            Some(h) => {
                h.1 += 1;
                h.2 += ok;
            }
            None => hosts.push((ip, 1, ok)),
        }
    }
    json!({
        "hosts": hosts.iter().map(|(h, n, r)| json!({"host": h, "deviceCount": n, "reachableCount": r})).collect::<Vec<_>>(),
        "devices": rows,
        "cloud": cloud.iter().map(|d| json!({"id": d.id, "name": d.name, "type": d.kind})).collect::<Vec<_>>(),
        "cloudUsage": usage,
    })
}

async fn tuya_bridge(Extension(app): Ext) -> Response {
    let devices = match app.store.devices() {
        Ok(d) => d,
        Err(e) => return internal(e),
    };
    let demo = app.is_demo();
    let (local, _) = bridge_split(&devices);
    let probes = local.iter().map(|d| {
        let ip = d.conn_str("ip").unwrap_or("").to_string();
        let port = d.connection_info.get("port").and_then(Value::as_u64).unwrap_or(6668) as u16;
        let id = d.id.clone();
        async move {
            let ok = if ip.is_empty() || demo { false } else { probe_tcp(&ip, port).await };
            (id, ok)
        }
    });
    let reachable: HashMap<String, bool> = futures_util::future::join_all(probes).await.into_iter().collect();
    // Today's cloud spend, from the live Tuya client (null without cloud keys, and in the demo).
    let usage = if demo { Value::Null } else { nunsolar_tuya::service::cloud_usage(&crate::connectors::host_of(&app)) };
    Json(bridge_overview(&devices, &reachable, usage)).into_response()
}

// ── Server battery ───────────────────────────────────────────────────────

const STATE_KEY: &str = "server_battery_state";
const MINUTE: i64 = 60_000;
const HYSTERESIS: f64 = 2.0;
const REPEAT_STEP: f64 = 10.0;

#[derive(Debug, Clone, PartialEq, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct PowerReport {
    pub host: String,
    pub percent: f64,
    #[serde(rename = "onAC")]
    pub on_ac: Option<bool>,
    pub charging: Option<bool>,
    pub source: String,
    pub reported_at: i64,
}

#[derive(Debug, Clone, Default, PartialEq, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct HostState {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last: Option<PowerReport>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub low_alert_pct: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub low_since: Option<i64>,
    #[serde(default)]
    pub offline_notified: bool,
}

pub struct PowerSettings {
    pub enabled: bool,
    pub threshold: f64,
    pub stale_minutes: f64,
}

fn power_settings(s: &BTreeMap<String, String>) -> PowerSettings {
    let threshold =
        s.get("server_battery_alert_threshold").and_then(|v| v.parse::<f64>().ok()).filter(|v| *v > 0.0 && *v <= 100.0).unwrap_or(80.0);
    let stale_minutes =
        s.get("server_battery_stale_minutes").filter(|v| !v.is_empty()).and_then(|v| v.parse::<f64>().ok()).filter(|v| *v >= 0.0).unwrap_or(10.0);
    PowerSettings { enabled: s.get("server_battery_alerts_enabled").map_or(true, |v| v != "0"), threshold, stale_minutes }
}

fn load_hosts(app: &App) -> BTreeMap<String, HostState> {
    setting(app, STATE_KEY).and_then(|s| serde_json::from_str(&s).ok()).unwrap_or_default()
}

fn save_hosts(app: &App, hosts: &BTreeMap<String, HostState>) {
    let mut m = BTreeMap::new();
    m.insert(STATE_KEY.to_string(), serde_json::to_string(hosts).unwrap_or_default());
    let _ = app.store.set_settings(&m);
}

pub fn is_stale(last: &PowerReport, cfg: &PowerSettings, now: i64) -> bool {
    last.source == "push" && cfg.stale_minutes > 0.0 && (now - last.reported_at) as f64 > cfg.stale_minutes * MINUTE as f64
}

pub fn host_state(h: Option<&HostState>, cfg: &PowerSettings, now: i64) -> &'static str {
    match h.and_then(|h| h.last.as_ref()) {
        None => "unknown",
        Some(l) if is_stale(l, cfg, now) => "offline",
        Some(l) if l.percent < cfg.threshold => "low",
        Some(_) => "ok",
    }
}

/// Parses macOS `pmset -g batt`: `(percent, onAC, charging)`.
pub fn parse_pmset(text: &str) -> Option<(f64, Option<bool>, Option<bool>)> {
    let pct_at = text.find("%;")?;
    let digits: String = text[..pct_at].chars().rev().take_while(|c| c.is_ascii_digit()).collect::<Vec<_>>().into_iter().rev().collect();
    let percent: f64 = digits.parse().ok()?;
    let rest = &text[pct_at + 2..];
    let state = rest.split(';').next()?.trim().to_lowercase();
    let from = text.find("drawing from '").and_then(|i| text[i + 14..].split('\'').next());
    let on_ac = match from {
        Some(f) => f == "AC Power",
        None => state != "discharging",
    };
    Some((percent, Some(on_ac), Some(state == "charging")))
}

fn parse_ips(v: Option<&Value>) -> Vec<String> {
    let raw: Vec<String> = match v {
        Some(Value::Array(a)) => a.iter().filter_map(|x| x.as_str().map(str::to_string)).collect(),
        Some(Value::String(s)) => s.split(',').map(str::to_string).collect(),
        _ => vec![],
    };
    raw.into_iter()
        .map(|x| x.trim().to_string())
        .filter(|x| x.len() >= 3 && x.len() <= 45 && x.chars().all(|c| c.is_ascii_hexdigit() || c == '.' || c == ':'))
        .take(8)
        .collect()
}

fn valid_host(h: &str) -> bool {
    let mut cs = h.chars();
    matches!(cs.next(), Some(c) if c.is_ascii_alphanumeric())
        && h.len() <= 64
        && h.chars().all(|c| c.is_ascii_alphanumeric() || "._-".contains(c))
}

pub fn is_ipv4(s: &str) -> bool {
    let p: Vec<&str> = s.split('.').collect();
    p.len() == 4
        && p.iter().all(|x| !x.is_empty() && x.len() <= 3 && x.chars().all(|c| c.is_ascii_digit()) && x.parse::<u32>().map_or(false, |n| n <= 255))
}

/// Each reported IPv4, plus the /24 of private LAN addresses.
pub fn default_bridges(ips: &[String]) -> Vec<String> {
    let mut out: Vec<String> = vec![];
    for ip in ips.iter().filter(|i| is_ipv4(i)) {
        if !out.contains(ip) {
            out.push(ip.clone());
        }
        let n: Vec<u32> = ip.split('.').map(|x| x.parse().unwrap_or(0)).collect();
        let private = n[0] == 10 || (n[0] == 172 && (16..=31).contains(&n[1])) || (n[0] == 192 && n[1] == 168);
        if private {
            let net = format!("{}.{}.{}.0/24", n[0], n[1], n[2]);
            if !out.contains(&net) {
                out.push(net);
            }
        }
    }
    out
}

fn ip_to_int(ip: &str) -> u32 {
    ip.split('.').fold(0u32, |acc, x| (acc << 8) | x.parse::<u32>().unwrap_or(0))
}

/// Which bridge entry (IP, CIDR or the server's host name) covers an address.
pub fn match_bridge(address: &str, bridges: &[String], host: &str) -> Option<String> {
    let a = address.trim().to_lowercase();
    if a.is_empty() {
        return None;
    }
    let h = host.to_lowercase();
    if a == h || a.starts_with(&format!("{h}.")) {
        return Some(host.to_string());
    }
    if !is_ipv4(&a) {
        return None;
    }
    for b in bridges {
        let mut it = b.trim().splitn(2, '/');
        let net = it.next().unwrap_or("");
        if !is_ipv4(net) {
            continue;
        }
        match it.next() {
            None if net == a => return Some(b.clone()),
            None => continue,
            Some(bits) => {
                let Ok(bits) = bits.parse::<u32>() else { continue };
                if bits > 32 {
                    continue;
                }
                let mask = if bits == 0 { 0 } else { u32::MAX << (32 - bits) };
                if ip_to_int(&a) & mask == ip_to_int(net) & mask {
                    return Some(b.clone());
                }
            }
        }
    }
    None
}

fn url_host(url: &str) -> Option<String> {
    let rest = url.split("://").nth(1)?;
    let hostport = rest.split(['/', '?', '#']).next()?;
    let host = hostport.rsplit_once('@').map_or(hostport, |(_, h)| h);
    let host = host.split(':').next()?;
    (!host.is_empty()).then(|| host.to_string())
}

const BRIDGE_SERVICES: [(&str, &str); 2] = [("ollama_url", "Ollama (local AI)"), ("byd_bridge_url", "BYD car bridge")];

/// Devices and services that depend on a server (`online` of services is probed later).
pub fn bridged_by(
    host: &str,
    bridges: &[String],
    device_id: Option<&str>,
    devices: &[Device],
    settings: &BTreeMap<String, String>,
    now: i64,
) -> Vec<Value> {
    let mut items = vec![];
    for d in devices {
        if Some(d.id.as_str()) == device_id || d.kind == "server" {
            continue;
        }
        let Some(address) = d.conn_str("ip").or_else(|| d.conn_str("host")).map(str::trim).filter(|a| !a.is_empty()) else { continue };
        let Some(via) = match_bridge(address, bridges, host) else { continue };
        let online = d.enabled && d.last_seen.map_or(false, |t| now - t < 15 * MINUTE);
        let mut v = json!({"kind": "device", "id": d.id, "name": d.name, "type": d.kind, "address": address, "via": via, "online": online});
        if let Some(t) = d.last_seen {
            v["lastSeen"] = json!(t);
        }
        items.push(v);
    }
    for (key, name) in BRIDGE_SERVICES {
        let Some(url) = settings.get(key).filter(|u| !u.is_empty()) else { continue };
        let Some(h) = url_host(url) else { continue };
        if let Some(via) = match_bridge(&h, bridges, host) {
            items.push(json!({"kind": "service", "id": key, "name": name, "address": url, "via": via}));
        }
    }
    items
}

fn server_device_id(host: &str) -> String {
    format!("server-{host}")
}

fn host_status_json(app: &App, host: &str, h: Option<&HostState>, cfg: &PowerSettings, now: i64) -> Value {
    let mut v = match h.and_then(|h| h.last.as_ref()) {
        Some(l) => serde_json::to_value(l).unwrap_or(json!({})),
        None => json!({}),
    };
    v["host"] = json!(host);
    v["state"] = json!(host_state(h, cfg, now));
    if let Ok(Some(d)) = app.store.device(&server_device_id(host)) {
        v["deviceId"] = json!(d.id);
        v["bridges"] = d.connection_info.get("bridges").cloned().unwrap_or(json!([]));
        v["ips"] = d.connection_info.get("ips").cloned().unwrap_or(json!([]));
    }
    v
}

/// Service probes, cached for a minute.
#[derive(Default)]
struct ProbeCache(Mutex<HashMap<String, (i64, bool)>>);

async fn probe_url(app: &App, url: &str, now: i64) -> bool {
    let cache = app.ext.get::<ProbeCache>();
    if let Some((at, ok)) = cache.0.lock().unwrap().get(url).copied() {
        if now - at < 60_000 {
            return ok;
        }
    }
    let ok = if app.is_demo() {
        false
    } else {
        match reqwest::Client::builder().timeout(Duration::from_millis(2500)).build() {
            Ok(c) => c.get(url).send().await.is_ok(),
            Err(_) => false,
        }
    };
    cache.0.lock().unwrap().insert(url.to_string(), (now, ok));
    ok
}

async fn server_power(Extension(app): Ext) -> Response {
    let now = now_ms();
    let settings = app.store.settings().unwrap_or_default();
    let cfg = power_settings(&settings);
    let mut hosts = load_hosts(&app);
    // Evaluate on read too: a server that stopped reporting is noticed here.
    let mut changed = false;
    for (host, h) in hosts.iter_mut() {
        changed |= evaluate(&app, host, h, &cfg, &settings, now).await;
    }
    if changed {
        save_hosts(&app, &hosts);
    }
    let devices = app.store.devices().unwrap_or_default();
    let mut out = vec![];
    for (host, h) in &hosts {
        let mut v = host_status_json(&app, host, Some(h), &cfg, now);
        let bridges: Vec<String> = v
            .get("bridges")
            .and_then(Value::as_array)
            .map(|a| a.iter().filter_map(|x| x.as_str().map(str::to_string)).collect())
            .unwrap_or_default();
        let mut items = bridged_by(host, &bridges, v.get("deviceId").and_then(Value::as_str), &devices, &settings, now);
        for i in items.iter_mut().filter(|i| i["kind"] == "service") {
            let url = i["address"].as_str().unwrap_or("").to_string();
            i["online"] = json!(probe_url(&app, &url, now).await);
        }
        v["bridged"] = json!(items);
        out.push(v);
    }
    Json(json!({"enabled": cfg.enabled, "threshold": cfg.threshold, "staleMinutes": cfg.stale_minutes, "hosts": out})).into_response()
}

fn str_list(v: Option<&Value>) -> Vec<String> {
    v.and_then(Value::as_array).map(|a| a.iter().filter_map(|x| x.as_str().map(str::to_string)).collect()).unwrap_or_default()
}

/// Creates/refreshes the server's device and records its battery readings.
fn sync_device(app: &App, r: &PowerReport, ips: &[String]) {
    let id = server_device_id(&r.host);
    match app.store.device(&id) {
        Ok(None) => {
            let d = Device {
                id: id.clone(),
                name: r.host.clone(),
                kind: "server".into(),
                connection_info: json!({"type": "server", "host": r.host, "source": r.source, "ips": ips, "bridges": default_bridges(ips)}),
                enabled: true,
                last_seen: None,
                metadata: None,
            };
            let _ = app.store.upsert_device(&d);
            app.devices_changed();
        }
        Ok(Some(mut d)) => {
            let old_ips = str_list(d.connection_info.get("ips"));
            let ips_changed = !ips.is_empty() && old_ips != ips;
            if ips_changed || d.conn_str("source") != Some(r.source.as_str()) {
                let old_bridges = d.connection_info.get("bridges").map(|b| str_list(Some(b)));
                let auto = old_bridges.as_ref().map_or(true, |b| *b == default_bridges(&old_ips));
                d.connection_info["source"] = json!(r.source);
                if !ips.is_empty() {
                    d.connection_info["ips"] = json!(ips);
                    if auto {
                        d.connection_info["bridges"] = json!(default_bridges(ips));
                    }
                }
                let _ = app.store.upsert_device(&d);
                app.devices_changed();
            }
            if !d.enabled {
                return;
            }
        }
        Err(_) => return,
    }
    let mut readings = vec![Reading::new("battery_level", r.percent, Some("%"))];
    if let Some(ac) = r.on_ac {
        readings.push(Reading::new("on_ac", if ac { 1.0 } else { 0.0 }, None));
    }
    if let Some(ch) = r.charging {
        readings.push(Reading::new("charging", if ch { 1.0 } else { 0.0 }, None));
    }
    app.on_reading(ReadingBatch { device_id: id, timestamp: r.reported_at, readings });
}

/// One alert decision for a host: (event type, English, Portuguese).
pub fn power_alert(h: &mut HostState, cfg: &PowerSettings, now: i64) -> Option<(&'static str, String, String)> {
    let last = h.last.clone()?;
    if !cfg.enabled {
        return None;
    }
    let host = &last.host;
    if is_stale(&last, cfg, now) {
        if h.offline_notified {
            return None;
        }
        h.offline_notified = true;
        let ago = format_age(now - last.reported_at);
        let (plug_en, plug_pt) = if last.on_ac == Some(false) { (", unplugged", ", fora da tomada") } else { ("", "") };
        return Some((
            event_type::DEVICE_OFFLINE,
            format!("🔌❌ {host} stopped reporting {ago} ago (last battery {}%{plug_en}). It may have run out of battery or lost the network.", last.percent),
            format!("🔌❌ {host} parou de responder há {ago} (última bateria {}%{plug_pt}). Pode ter acabado a bateria ou caído a rede.", last.percent),
        ));
    }
    if h.offline_notified {
        h.offline_notified = false;
        return Some((
            event_type::DEVICE_ONLINE,
            format!("✅ {host} is reporting again (battery {}%).", last.percent),
            format!("✅ {host} voltou a responder (bateria {}%).", last.percent),
        ));
    }
    if last.percent < cfg.threshold {
        let first = h.low_alert_pct.is_none();
        if first || last.percent <= h.low_alert_pct.unwrap_or(0.0) - REPEAT_STEP {
            h.low_alert_pct = Some(last.percent);
            h.low_since.get_or_insert(now);
            let (en, pt) = if last.on_ac == Some(false) {
                (" and is UNPLUGGED — plug the charger in", " e está FORA DA TOMADA — ligue o carregador")
            } else if last.charging == Some(true) {
                (" (charging)", " (carregando)")
            } else {
                ("", "")
            };
            return Some((
                event_type::DEVICE_ERROR,
                format!("🪫 {host}: battery at {}% (alert below {}%){en}.", last.percent, cfg.threshold),
                format!("🪫 {host}: bateria em {}% (alerta abaixo de {}%){pt}.", last.percent, cfg.threshold),
            ));
        }
    } else if h.low_alert_pct.is_some() && last.percent >= (cfg.threshold + HYSTERESIS).min(100.0) {
        h.low_alert_pct = None;
        h.low_since = None;
        return Some((
            event_type::DEVICE_ONLINE,
            format!("🔋 {host}: battery back to {}%.", last.percent),
            format!("🔋 {host}: bateria de volta a {}%.", last.percent),
        ));
    }
    None
}

fn format_age(ms: i64) -> String {
    let h = ms as f64 / 3_600_000.0;
    if h >= 48.0 {
        format!("{}d", (h / 24.0).round())
    } else if h >= 1.0 {
        format!("{}h", h.round())
    } else {
        format!("{}min", ((ms as f64 / MINUTE as f64).round() as i64).max(1))
    }
}

async fn telegram_only(app: &App, settings: &BTreeMap<String, String>, text: &str) {
    if app.is_demo() {
        return;
    }
    let token = settings.get("telegram_bot_token").filter(|t| !t.is_empty());
    let chat = settings.get("telegram_chat_id").filter(|t| !t.is_empty());
    if let (Some(token), Some(chat)) = (token, chat) {
        if let Ok(http) = reqwest::Client::builder().timeout(Duration::from_secs(20)).build() {
            if let Err(e) = crate::app::send_telegram(&http, token, chat, text).await {
                tracing::warn!("Telegram notification failed: {e:#}");
            }
        }
    }
}

async fn evaluate(app: &App, host: &str, h: &mut HostState, cfg: &PowerSettings, settings: &BTreeMap<String, String>, now: i64) -> bool {
    match power_alert(h, cfg, now) {
        Some((kind, en, pt)) => {
            let text = if settings.get("locale").map(String::as_str) == Some("pt-BR") { pt } else { en };
            let pct = h.last.as_ref().map(|l| l.percent);
            let mut e = EventLog::new(kind, text.clone(), now);
            e.metadata = Some(json!({"host": host, "percent": pct, "source": "server_power"}));
            app.emit_event(e);
            telegram_only(app, settings, &text).await;
            true
        }
        None => false,
    }
}

async fn server_power_report(Extension(app): Ext, Query(q): Query<HashMap<String, String>>, headers: HeaderMap, body: Bytes) -> Response {
    let is_json = headers.get(header::CONTENT_TYPE).and_then(|v| v.to_str().ok()).map_or(false, |v| v.contains("json"));
    let text = String::from_utf8_lossy(&body).to_string();
    let parsed: Value = if is_json { serde_json::from_str(&text).unwrap_or(json!({})) } else { json!({"pmset": text}) };
    let host = parsed.get("host").and_then(Value::as_str).or(q.get("host").map(String::as_str)).unwrap_or("").trim().to_string();
    if !valid_host(&host) {
        return err(400, "host is required (letters, digits, . _ -)");
    }
    let reading = if let Some(p) = parsed.get("pmset").and_then(Value::as_str) {
        match parse_pmset(p) {
            Some(r) => r,
            None => return err(400, "could not read a battery % from pmset output"),
        }
    } else if let Some(pct) = parsed.get("percent").and_then(Value::as_f64) {
        (pct, parsed.get("onAC").and_then(Value::as_bool), parsed.get("charging").and_then(Value::as_bool))
    } else {
        return err(400, "send percent (0-100) or pmset");
    };
    if !(0.0..=100.0).contains(&reading.0) {
        return err(400, "percent must be 0-100");
    }
    let mut ips = parse_ips(parsed.get("ips"));
    if ips.is_empty() {
        ips = parse_ips(q.get("ips").map(|s| Value::String(s.clone())).as_ref());
    }
    let now = now_ms();
    let report =
        PowerReport { host: host.clone(), percent: reading.0.round(), on_ac: reading.1, charging: reading.2, source: "push".into(), reported_at: now };
    let settings = app.store.settings().unwrap_or_default();
    let cfg = power_settings(&settings);
    let mut hosts = load_hosts(&app);
    let mut h = hosts.remove(&host).unwrap_or_default();
    h.last = Some(report.clone());
    sync_device(&app, &report, &ips);
    evaluate(&app, &host, &mut h, &cfg, &settings, now).await;
    let status = host_status_json(&app, &host, Some(&h), &cfg, now);
    hosts.insert(host, h);
    save_hosts(&app, &hosts);
    Json(status).into_response()
}

async fn server_power_forget(Extension(app): Ext, Path(host): Path<String>) -> Response {
    let mut hosts = load_hosts(&app);
    if hosts.remove(&host).is_none() {
        return err(404, "unknown server");
    }
    save_hosts(&app, &hosts);
    StatusCode::NO_CONTENT.into_response()
}

// ── Device watchdog ──────────────────────────────────────────────────────

const NO_COLLECTOR_TO_RESTART: [&str; 2] = ["server", "battery_bank"];
const MAX_BACKOFF_MS: i64 = 24 * 60 * MINUTE;

#[derive(Debug, Clone, PartialEq, serde::Serialize)]
#[serde(rename_all = "camelCase")]
pub struct WatchdogEntry {
    pub device_id: String,
    pub name: String,
    pub last_seen: i64,
    pub restarts: u32,
    pub last_restart_at: i64,
    pub next_attempt_at: i64,
    pub notified: bool,
}

#[derive(Default)]
pub struct Watchdog {
    pub entries: Mutex<BTreeMap<String, WatchdogEntry>>,
    pub last_run_at: Mutex<Option<i64>>,
}

pub struct WatchdogSettings {
    pub enabled: bool,
    pub interval_ms: i64,
    pub stale_ms: i64,
}

fn watchdog_settings(s: &BTreeMap<String, String>) -> WatchdogSettings {
    let minutes = |k: &str, d: f64| s.get(k).and_then(|v| v.parse::<f64>().ok()).filter(|v| *v > 0.0).unwrap_or(d);
    WatchdogSettings {
        enabled: s.get("device_watchdog_enabled").map_or(true, |v| v != "0"),
        interval_ms: (minutes("device_watchdog_interval_minutes", 60.0) * MINUTE as f64) as i64,
        stale_ms: (minutes("device_watchdog_stale_minutes", 120.0) * MINUTE as f64) as i64,
    }
}

/// What one watchdog pass does: devices to restart and devices that came back.
#[derive(Debug, Default, PartialEq)]
pub struct WatchdogPlan {
    pub restart: Vec<WatchdogEntry>,
    pub recovered: Vec<WatchdogEntry>,
}

/// One pass over all devices (pure: updates `entries`, returns what to do).
/// Devices that never reported are skipped (misconfigured, not stuck).
pub fn watchdog_plan(devices: &[Device], entries: &mut BTreeMap<String, WatchdogEntry>, cfg: &WatchdogSettings, now: i64) -> WatchdogPlan {
    let mut plan = WatchdogPlan::default();
    let watched: Vec<&Device> = devices.iter().filter(|d| d.enabled && !NO_COLLECTOR_TO_RESTART.contains(&d.kind.as_str())).collect();
    entries.retain(|id, _| watched.iter().any(|d| &d.id == id));
    for d in watched {
        let Some(last_seen) = d.last_seen else { continue };
        if now - last_seen < cfg.stale_ms {
            if let Some(e) = entries.remove(&d.id) {
                plan.recovered.push(e);
            }
            continue;
        }
        if let Some(e) = entries.get(&d.id) {
            if now < e.next_attempt_at {
                continue;
            }
        }
        let prev = entries.get(&d.id).cloned();
        let restarts = prev.as_ref().map_or(0, |p| p.restarts) + 1;
        let backoff = cfg.interval_ms.saturating_mul(1i64 << (restarts - 1).min(30)).min(MAX_BACKOFF_MS);
        let entry = WatchdogEntry {
            device_id: d.id.clone(),
            name: d.name.clone(),
            last_seen,
            restarts,
            last_restart_at: now,
            next_attempt_at: now + backoff - MINUTE,
            notified: prev.map_or(false, |p| p.notified),
        };
        entries.insert(d.id.clone(), entry.clone());
        plan.restart.push(entry);
    }
    plan
}

fn watchdog_status_json(app: &App) -> Value {
    let settings = app.store.settings().unwrap_or_default();
    let cfg = watchdog_settings(&settings);
    let wd = app.ext.get::<Watchdog>();
    let healing: Vec<WatchdogEntry> = wd.entries.lock().unwrap().values().cloned().collect();
    let last = *wd.last_run_at.lock().unwrap();
    json!({
        "enabled": cfg.enabled,
        "intervalMinutes": cfg.interval_ms as f64 / MINUTE as f64,
        "staleMinutes": cfg.stale_ms as f64 / MINUTE as f64,
        "lastRunAt": last,
        "healing": healing,
    })
}

/// Runs one watchdog pass now ("run now"; a periodic loop calls the same).
pub async fn watchdog_tick(app: &App) -> Value {
    let settings = app.store.settings().unwrap_or_default();
    let cfg = watchdog_settings(&settings);
    if !cfg.enabled {
        return watchdog_status_json(app);
    }
    let now = now_ms();
    let devices = app.store.devices().unwrap_or_default();
    let wd = app.ext.get::<Watchdog>();
    let plan = {
        let mut entries = wd.entries.lock().unwrap();
        watchdog_plan(&devices, &mut entries, &cfg, now)
    };
    let pt = settings.get("locale").map(String::as_str) == Some("pt-BR");
    for e in &plan.restart {
        if let Some(d) = devices.iter().find(|d| d.id == e.device_id) {
            app.collectors.start(d);
        }
        let silent = format_age(now - e.last_seen);
        let mut ev =
            EventLog::new(event_type::DEVICE_ERROR, format!("Watchdog restarted \"{}\": no data for {silent} (restart #{})", e.name, e.restarts), now);
        ev.metadata = Some(json!({"deviceId": e.device_id, "lastSeen": e.last_seen, "restarts": e.restarts, "source": "device_watchdog"}));
        app.emit_event(ev);
        if e.restarts >= 2 && !e.notified {
            if let Some(x) = wd.entries.lock().unwrap().get_mut(&e.device_id) {
                x.notified = true;
            }
            let text = if pt {
                format!("⚠️ \"{}\" sem dados há {silent} — reiniciei o coletor {}× e não voltou. Verifique o dispositivo.", e.name, e.restarts)
            } else {
                format!("⚠️ \"{}\" has sent no data for {silent} — restarted its collector {}× without luck. Check the device.", e.name, e.restarts)
            };
            telegram_only(app, &settings, &text).await;
        }
    }
    for e in &plan.recovered {
        let mut ev =
            EventLog::new(event_type::DEVICE_ONLINE, format!("\"{}\" is reporting again after {} watchdog restart(s)", e.name, e.restarts), now);
        ev.metadata = Some(json!({"deviceId": e.device_id, "restarts": e.restarts, "source": "device_watchdog"}));
        app.emit_event(ev);
        if e.notified {
            let text = if pt { format!("✅ \"{}\" voltou a enviar dados.", e.name) } else { format!("✅ \"{}\" is sending data again.", e.name) };
            telegram_only(app, &settings, &text).await;
        }
    }
    *wd.last_run_at.lock().unwrap() = Some(now);
    watchdog_status_json(app)
}

async fn watchdog_status(Extension(app): Ext) -> Json<Value> {
    Json(watchdog_status_json(&app))
}

async fn watchdog_run(Extension(app): Ext) -> Json<Value> {
    Json(watchdog_tick(&app).await)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn dev(id: &str, kind: &str, conn: Value, last_seen: Option<i64>) -> Device {
        Device { id: id.into(), name: id.to_uppercase(), kind: kind.into(), connection_info: conn, enabled: true, last_seen, metadata: None }
    }

    // "Lab lights" is a Zigbee switch: no address of its own. It used to be refused
    // ("localKey and ip are required"), so a Zigbee switch could not be added at all.
    #[test]
    fn a_tuya_device_is_added_on_the_network_or_through_the_cloud_one_button_at_a_time() {
        let add = |body: Value, sibling: Option<&Device>, cloud: bool| tuya_add_connection(&body, sibling, cloud);
        // On the network, as before.
        assert_eq!(
            add(json!({"tuyaDeviceId": "t1", "localKey": "abc123", "ip": "192.168.1.50"}), None, false),
            Ok(json!({"type": "tuya_local", "deviceId": "t1", "localKey": "abc123", "ip": "192.168.1.50"}))
        );
        assert_eq!(add(json!({"tuyaDeviceId": "t1", "ip": "192.168.1.50"}), None, true), Err("This device has an address but no local key: it cannot be read on the network."));
        // No address: through the cloud, which needs the cloud keys.
        assert_eq!(
            add(json!({"tuyaDeviceId": "z1", "localKey": "k", "category": "kg"}), None, true),
            Ok(json!({"type": "tuya_cloud", "deviceId": "z1", "category": "kg"}))
        );
        assert!(add(json!({"tuyaDeviceId": "z1", "localKey": "k"}), None, false).unwrap_err().contains("cloud keys are not configured"));
        // One button of the six.
        assert_eq!(
            add(json!({"tuyaDeviceId": "eba09b", "localKey": "k", "category": "kg", "switchCode": "switch_13"}), None, true),
            Ok(json!({"type": "tuya_cloud", "deviceId": "eba09b", "category": "kg", "switchCode": "switch_13"}))
        );
        // A Wi-Fi one is read on the network, each button with its own code…
        let body = json!({"tuyaDeviceId": "gang", "localKey": "k2", "ip": "192.168.1.9", "category": "kg", "switchCode": "switch_2"});
        assert_eq!(add(body.clone(), None, false), Ok(json!({"type": "tuya_local", "deviceId": "gang", "localKey": "k2", "ip": "192.168.1.9", "category": "kg", "switchCode": "switch_2"})));
        // …unless its sibling is already read through the cloud.
        let sibling = dev("k1", "tuya_switch", json!({"type": "tuya_cloud", "deviceId": "gang", "switchCode": "switch_1"}), None);
        assert_eq!(add(body, Some(&sibling), true), Ok(json!({"type": "tuya_cloud", "deviceId": "gang", "category": "kg", "switchCode": "switch_2"})));
        // Anything that is not a relay code is ignored instead of stored.
        assert_eq!(add(json!({"tuyaDeviceId": "z1", "switchCode": "child_lock; drop"}), None, true), Ok(json!({"type": "tuya_cloud", "deviceId": "z1"})));
        // Smoke and gas detectors: the cloud, with their category and nothing else, even with a key and an address.
        for category in ["ywbj", "rqbj"] {
            assert_eq!(
                add(json!({"tuyaDeviceId": "eb46", "localKey": "k", "ip": "192.168.1.70", "category": category, "switchCode": "switch_1"}), None, true),
                Ok(json!({"type": "tuya_cloud", "deviceId": "eb46", "category": category}))
            );
            assert!(add(json!({"tuyaDeviceId": "eb46", "category": category}), None, false).unwrap_err().contains("cloud keys are not configured"));
        }
    }

    #[test]
    fn tuya_categories_map_to_types() {
        assert_eq!(tuya_category_to_type("cz"), "tuya_plug");
        assert_eq!(tuya_category_to_type("kg"), "tuya_switch");
        assert_eq!(tuya_category_to_type("sj"), "tuya_sensor");
        assert_eq!(tuya_category_to_type("weird"), "tuya_switch");
    }

    #[test]
    fn tuya_announcements_are_parsed_from_frames() {
        let mut frame = vec![0, 0, 0x55, 0xaa, 0, 0, 0, 0, 0, 0, 0, 0x13, 0, 0, 0, 0x60, 0, 0, 0, 0];
        frame.extend_from_slice(br#"{"ip":"192.168.1.50","gwId":"bf123","active":2,"productKey":"pk1","version":"3.3"}"#);
        frame.extend_from_slice(&[0, 0, 0, 0, 0, 0, 0xaa, 0x55]);
        let a = parse_tuya_announce(&frame).unwrap();
        assert_eq!(a, TuyaAnnounce { gw_id: "bf123".into(), ip: "192.168.1.50".into(), version: "3.3".into(), product_key: "pk1".into() });
        assert!(parse_tuya_announce(b"garbage").is_none());
    }

    #[test]
    fn local_update_switches_mode_only_with_a_key() {
        let (c, sw) = updated_tuya_conn(&json!({"type": "tuya_cloud", "deviceId": "x"}), "10.0.0.2", Some("3.4"), true);
        assert!(!sw);
        assert_eq!(c, json!({"type": "tuya_cloud", "deviceId": "x", "ip": "10.0.0.2", "protocolVersion": "3.4"}));
        let (c, sw) = updated_tuya_conn(&json!({"type": "tuya_cloud", "deviceId": "x", "localKey": "k"}), "10.0.0.2", None, true);
        assert!(sw);
        assert_eq!(c["type"], "tuya_local");
    }

    #[test]
    fn bridge_overview_lists_local_devices_by_port_and_cloud_ones_apart() {
        let devices = vec![
            dev("a", "tuya_plug", json!({"type": "tuya_local", "deviceId": "da", "ip": "100.1.1.1", "port": 7003}), Some(5)),
            dev("b", "tuya_switch", json!({"type": "tuya_local", "deviceId": "db", "ip": "100.1.1.1", "port": 7001, "protocolVersion": "3.4"}), None),
            dev("c", "tuya_sensor", json!({"type": "tuya_cloud", "deviceId": "dc"}), None),
            dev("d", "felicity_inverter", json!({"type": "fsolar_cloud"}), None),
        ];
        let reach: HashMap<String, bool> = [("b".to_string(), true)].into_iter().collect();
        let v = bridge_overview(&devices, &reach, Value::Null);
        assert_eq!(v["devices"][0]["id"], "b");
        assert_eq!(v["devices"][0]["port"], 7001);
        assert_eq!(v["devices"][0]["reachable"], true);
        assert_eq!(v["devices"][1]["protocolVersion"], "3.3");
        assert_eq!(v["hosts"], json!([{"host": "100.1.1.1", "deviceCount": 2, "reachableCount": 1}]));
        assert_eq!(v["cloud"], json!([{"id": "c", "name": "C", "type": "tuya_sensor"}]));
        assert_eq!(v["cloudUsage"], Value::Null);
    }

    #[test]
    fn pmset_output_is_read() {
        let ac = "Now drawing from 'AC Power'\n -InternalBattery-0 (id=6684771)\t100%; charged; 0:00 remaining present: true";
        assert_eq!(parse_pmset(ac), Some((100.0, Some(true), Some(false))));
        let batt = "Now drawing from 'Battery Power'\n -InternalBattery-0 (id=1)\t74%; discharging; 3:10 remaining";
        assert_eq!(parse_pmset(batt), Some((74.0, Some(false), Some(false))));
        assert_eq!(parse_pmset("no battery"), None);
    }

    #[test]
    fn bridges_cover_ips_subnets_and_host_names() {
        assert_eq!(
            default_bridges(&["100.108.160.34".into(), "192.168.86.25".into(), "fe80::1".into()]),
            vec!["100.108.160.34", "192.168.86.25", "192.168.86.0/24"]
        );
        let b: Vec<String> = vec!["100.108.160.34".into(), "192.168.86.0/24".into()];
        assert_eq!(match_bridge("192.168.86.21", &b, "mac-server"), Some("192.168.86.0/24".into()));
        assert_eq!(match_bridge("100.108.160.34", &b, "mac-server"), Some("100.108.160.34".into()));
        assert_eq!(match_bridge("mac-server.local", &b, "mac-server"), Some("mac-server".into()));
        assert_eq!(match_bridge("10.0.0.1", &b, "mac-server"), None);
        assert_eq!(url_host("http://mac-server:11434/api"), Some("mac-server".into()));
    }

    #[test]
    fn bridged_items_include_devices_and_services() {
        let now = 100 * MINUTE;
        let devices = vec![
            dev("cam", "intelbras_camera", json!({"type": "onvif", "host": "192.168.86.21"}), Some(now - 60 * MINUTE)),
            dev("plug", "tuya_plug", json!({"type": "tuya_local", "ip": "100.108.160.34"}), Some(now - MINUTE)),
            dev("srv", "server", json!({"type": "server", "host": "192.168.86.2"}), Some(now)),
        ];
        let mut settings = BTreeMap::new();
        settings.insert("ollama_url".to_string(), "http://mac-server:11434".to_string());
        let items = bridged_by("mac-server", &["100.108.160.34".into(), "192.168.86.0/24".into()], Some("srv"), &devices, &settings, now);
        assert_eq!(items.len(), 3);
        assert_eq!(items[0]["online"], false);
        assert_eq!(items[1]["online"], true);
        assert_eq!(items[2]["kind"], "service");
        assert_eq!(items[2]["via"], "mac-server");
    }

    fn report(pct: f64, at: i64, on_ac: Option<bool>) -> HostState {
        HostState {
            last: Some(PowerReport { host: "mac".into(), percent: pct, on_ac, charging: Some(false), source: "push".into(), reported_at: at }),
            ..Default::default()
        }
    }

    #[test]
    fn report_json_uses_the_api_field_names() {
        let v = serde_json::to_value(report(74.0, 5, Some(false)).last.unwrap()).unwrap();
        assert_eq!(v, json!({"host": "mac", "percent": 74.0, "onAC": false, "charging": false, "source": "push", "reportedAt": 5}));
    }

    #[test]
    fn low_battery_alerts_repeat_every_ten_points_and_recover_with_hysteresis() {
        let cfg = PowerSettings { enabled: true, threshold: 80.0, stale_minutes: 10.0 };
        let mut h = report(74.0, 0, Some(false));
        let (kind, en, _) = power_alert(&mut h, &cfg, 0).unwrap();
        assert_eq!(kind, event_type::DEVICE_ERROR);
        assert!(en.contains("battery at 74% (alert below 80%) and is UNPLUGGED"));
        h.last.as_mut().unwrap().percent = 70.0;
        assert!(power_alert(&mut h, &cfg, 0).is_none());
        h.last.as_mut().unwrap().percent = 64.0;
        assert!(power_alert(&mut h, &cfg, 0).is_some());
        h.last.as_mut().unwrap().percent = 81.0;
        assert!(power_alert(&mut h, &cfg, 0).is_none());
        h.last.as_mut().unwrap().percent = 82.0;
        assert_eq!(power_alert(&mut h, &cfg, 0).unwrap().0, event_type::DEVICE_ONLINE);
        assert_eq!(host_state(Some(&h), &cfg, 0), "ok");
    }

    #[test]
    fn a_silent_server_is_offline_once() {
        let cfg = PowerSettings { enabled: true, threshold: 80.0, stale_minutes: 10.0 };
        let mut h = report(90.0, 0, Some(true));
        let now = 11 * MINUTE;
        assert_eq!(host_state(Some(&h), &cfg, now), "offline");
        assert_eq!(power_alert(&mut h, &cfg, now).unwrap().0, event_type::DEVICE_OFFLINE);
        assert!(power_alert(&mut h, &cfg, now).is_none());
        h.last.as_mut().unwrap().reported_at = now;
        assert_eq!(power_alert(&mut h, &cfg, now).unwrap().0, event_type::DEVICE_ONLINE);
        assert_eq!(host_state(None, &cfg, now), "unknown");
    }

    #[test]
    fn watchdog_restarts_stale_devices_with_backoff_and_reports_recovery() {
        let cfg = WatchdogSettings { enabled: true, interval_ms: 60 * MINUTE, stale_ms: 120 * MINUTE };
        let now = 1_000 * MINUTE;
        let mut devices = vec![
            dev("stuck", "tuya_plug", json!({}), Some(now - 300 * MINUTE)),
            dev("fresh", "tuya_plug", json!({}), Some(now - MINUTE)),
            dev("never", "tuya_plug", json!({}), None),
            dev("srv", "server", json!({}), Some(0)),
        ];
        let mut entries = BTreeMap::new();
        let plan = watchdog_plan(&devices, &mut entries, &cfg, now);
        assert_eq!(plan.restart.iter().map(|e| e.device_id.as_str()).collect::<Vec<_>>(), vec!["stuck"]);
        assert_eq!(plan.restart[0].next_attempt_at, now + 59 * MINUTE);
        assert!(watchdog_plan(&devices, &mut entries, &cfg, now + 30 * MINUTE).restart.is_empty());
        let p2 = watchdog_plan(&devices, &mut entries, &cfg, now + 60 * MINUTE);
        assert_eq!(p2.restart[0].restarts, 2);
        assert_eq!(p2.restart[0].next_attempt_at, now + 60 * MINUTE + 119 * MINUTE);
        devices[0].last_seen = Some(now + 61 * MINUTE);
        let p3 = watchdog_plan(&devices, &mut entries, &cfg, now + 62 * MINUTE);
        assert_eq!(p3.recovered.len(), 1);
        assert!(entries.is_empty());
    }
}

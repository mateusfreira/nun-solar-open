//! Cameras: /api/cameras/* (events, Nest streams, ONVIF test/discover, snapshots, go2rtc proxy, counters)
//! plus the Nest account routes the Cameras page uses (/api/nest/*, /api/discovery/nest).
//! Self-contained: talks HTTP to the cameras, the go2rtc sidecar and Google's
//! Smart Device Management API directly, without the device collectors.

mod counters;
mod onvif;
mod store;

use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;

use axum::body::Body;
use axum::extract::{Path, Query, Request};
use axum::http::{header, HeaderMap, StatusCode};
use axum::response::{Html, IntoResponse, Response};
use axum::routing::{get, post};
use axum::{Extension, Json, Router};
use nunsolar_core::{now_ms, Device};
use serde::Deserialize;
use serde_json::{json, Value};
use tokio::io::{AsyncReadExt, AsyncWriteExt};

use crate::app::App;

type Ext = Extension<Arc<App>>;
type Res = Result<Response, Response>;

fn err(status: u16, msg: impl Into<String>) -> Response {
    (StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), Json(json!({"error": msg.into()}))).into_response()
}

fn ok(v: impl serde::Serialize) -> Response {
    Json(serde_json::to_value(v).unwrap_or(Value::Null)).into_response()
}

#[derive(Default)]
struct CamState {
    migrated: OnceLock<()>,
    /// Open go2rtc websocket pipes per stream.
    viewers: Mutex<HashMap<String, i64>>,
    nest_token: Mutex<Option<(String, i64)>>,
}

fn migrated(app: &App) -> Arc<CamState> {
    let st = app.ext.get::<CamState>();
    st.migrated.get_or_init(|| {
        if let Err(e) = app.store.with_conn(store::migrate) {
            tracing::error!("camera schema: {e:#}");
        }
    });
    st
}

fn db<R>(app: &App, f: impl FnOnce(&rusqlite::Connection) -> anyhow::Result<R>) -> Result<R, Response> {
    migrated(app);
    app.store.with_conn(f).map_err(|e| {
        tracing::error!("cameras: {e:#}");
        err(500, "Internal server error")
    })
}

fn media_root(app: &App) -> PathBuf {
    crate::routes_library::storage::data_dir(app).join("camera-media")
}

/// Drops camera events (and their pictures) older than `nest_media_retention_days` (default 7).
fn cleanup_media(app: &App) {
    migrated(app);
    let days: i64 = app.store.setting("nest_media_retention_days").ok().flatten().and_then(|v| v.parse().ok()).filter(|d| *d > 0).unwrap_or(7);
    let root = media_root(app);
    match app.store.with_conn(|c| store::cleanup_events(c, now_ms() - days * 86_400_000)) {
        Ok(paths) => {
            for p in paths.iter().filter(|p| !p.contains("..")) {
                let _ = std::fs::remove_file(root.join(p));
            }
        }
        Err(e) => tracing::warn!("camera media cleanup: {e:#}"),
    }
}

/// Starts the camera-counter scheduler for this instance (idempotent).
pub fn start(app: &Arc<App>) {
    migrated(app);
    counters::start_scheduler(app);
}

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
        .route("/api/cameras/events", get(list_events))
        .route("/api/cameras/events/{id}/media", get(event_media))
        .route("/api/cameras/counters", get(list_counters).post(create_counter))
        .route("/api/cameras/counters/{id}", axum::routing::put(update_counter).delete(delete_counter))
        .route("/api/cameras/counters/{id}/run", post(run_counter))
        .route("/api/cameras/onvif/test", post(onvif_test))
        .route("/api/cameras/onvif/discover", get(onvif_discover))
        .route("/api/cameras/go2rtc/status", get(go2rtc_status))
        .route("/api/cameras/go2rtc/api/ws", get(go2rtc_ws))
        .route("/api/cameras/go2rtc/api/{*rest}", get(go2rtc_proxy))
        .route("/api/cameras/{id}/snapshot.jpg", get(snapshot))
        .route("/api/cameras/{id}/stream", post(stream_start))
        .route("/api/cameras/{id}/stream/extend", post(stream_extend))
        .route("/api/cameras/{id}/stream/{session}", axum::routing::delete(stream_stop))
        .route("/api/discovery/nest", get(nest_discover))
}

// ── Events ──

#[derive(Deserialize)]
struct EventsQuery {
    #[serde(rename = "deviceId")]
    device_id: Option<String>,
    #[serde(rename = "type")]
    kind: Option<String>,
    before: Option<String>,
    limit: Option<String>,
}

async fn list_events(Extension(app): Ext, Query(q): Query<EventsQuery>) -> Res {
    let before = q.before.and_then(|b| b.parse().ok());
    let limit = q.limit.and_then(|l| l.parse().ok());
    let dev = q.device_id.filter(|d| !d.is_empty());
    let kind = q.kind.filter(|d| !d.is_empty());
    Ok(ok(db(&app, |c| store::list_events(c, dev.as_deref(), kind.as_deref(), before, limit))?))
}

async fn event_media(Extension(app): Ext, Path(id): Path<String>) -> Res {
    let ev = db(&app, |c| store::get_event(c, &id))?;
    let Some((Some(path), Some(media_type))) = ev.map(|e| (e.media_path, e.media_type)) else {
        return Err(err(404, "No media for this event"));
    };
    // media_path comes from the DB (never from user input) and is relative to the media root.
    if path.contains("..") {
        return Err(err(404, "No media for this event"));
    }
    let bytes = tokio::fs::read(media_root(&app).join(&path)).await.map_err(|_| err(404, "Media file missing (possibly cleaned up)"))?;
    Ok(([(header::CONTENT_TYPE, media_type)], bytes).into_response())
}

// ── Counters ──

fn with_running(app: &App, c: &store::Counter) -> Value {
    let mut v = json!(c);
    v["running"] = json!(app.ext.get::<counters::CounterState>().running.lock().unwrap().contains(&c.id));
    v
}

#[derive(Deserialize)]
struct CountersQuery {
    #[serde(rename = "deviceId")]
    device_id: Option<String>,
}

async fn list_counters(Extension(app): Ext, Query(q): Query<CountersQuery>) -> Res {
    counters::start_scheduler(&app);
    let list = match q.device_id.filter(|d| !d.is_empty()) {
        Some(d) => db(&app, |c| store::counters_by_device(c, &d))?,
        None => db(&app, store::list_counters)?,
    };
    Ok(ok(list.iter().map(|c| with_running(&app, c)).collect::<Vec<_>>()))
}

async fn create_counter(Extension(app): Ext, body: Option<Json<Value>>) -> Res {
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let input = counters::parse_body(&body, None).map_err(|e| err(400, e))?;
    let device = app.store.device(&input.device_id).ok().flatten().ok_or_else(|| err(400, "Camera not found"))?;
    if device.kind != "intelbras_camera" {
        return Err(err(400, "Counters need an Intelbras/ONVIF camera"));
    }
    if db(&app, |c| store::counters_by_device(c, &input.device_id))?.iter().any(|c| c.metric_name == input.metric_name) {
        return Err(err(409, format!("This camera already has a counter publishing \"{}\"", input.metric_name)));
    }
    let id = uuid::Uuid::new_v4().to_string();
    let counter = db(&app, |c| store::insert_counter(c, &id, &input))?;
    counters::start_scheduler(&app);
    Ok((StatusCode::CREATED, Json(with_running(&app, &counter))).into_response())
}

async fn update_counter(Extension(app): Ext, Path(id): Path<String>, body: Option<Json<Value>>) -> Res {
    let existing = db(&app, |c| store::get_counter(c, &id))?.ok_or_else(|| err(404, "Counter not found"))?;
    let mut body = body.map(|b| b.0).unwrap_or(json!({}));
    if !body.is_object() {
        body = json!({});
    }
    body["deviceId"] = json!(existing.device_id);
    let input = counters::parse_body(&body, Some(&existing)).map_err(|e| err(400, e))?;
    if db(&app, |c| store::counters_by_device(c, &existing.device_id))?.iter().any(|c| c.id != existing.id && c.metric_name == input.metric_name) {
        return Err(err(409, format!("This camera already has a counter publishing \"{}\"", input.metric_name)));
    }
    let updated = db(&app, |c| store::update_counter(c, &id, &input))?.ok_or_else(|| err(404, "Counter not found"))?;
    Ok(ok(with_running(&app, &updated)))
}

async fn delete_counter(Extension(app): Ext, Path(id): Path<String>) -> Res {
    db(&app, |c| store::get_counter(c, &id))?.ok_or_else(|| err(404, "Counter not found"))?;
    db(&app, |c| store::delete_counter(c, &id))?;
    Ok(StatusCode::NO_CONTENT.into_response())
}

async fn run_counter(Extension(app): Ext, Path(id): Path<String>) -> Res {
    let counter = db(&app, |c| store::get_counter(c, &id))?.ok_or_else(|| err(404, "Counter not found"))?;
    let outcome = counters::run_counter(&app, &counter, true).await;
    let mut v = outcome.to_json();
    match outcome {
        counters::Outcome::Busy => {
            v["error"] = json!("The model is busy with another request — try again in a minute");
            Err((StatusCode::SERVICE_UNAVAILABLE, Json(v)).into_response())
        }
        counters::Outcome::Error(_) => Err((StatusCode::BAD_GATEWAY, Json(v)).into_response()),
        counters::Outcome::Done { .. } => {
            if let Some(fresh) = db(&app, |c| store::get_counter(c, &id))? {
                v["counter"] = with_running(&app, &fresh);
            }
            Ok(ok(v))
        }
    }
}

// ── ONVIF ──

fn is_onvif_camera(d: &Device) -> bool {
    d.kind == "intelbras_camera" && d.connection_info.get("type").and_then(Value::as_str) == Some("onvif")
}

fn demo_camera_name(host: &str) -> String {
    nunsolar_demo::catalogue::CAMERAS.iter().find(|(h, _)| *h == host).map(|(_, n)| n.to_string()).unwrap_or_else(|| format!("Camera {host}"))
}

async fn onvif_test(Extension(app): Ext, body: Option<Json<Value>>) -> Res {
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let s = |k: &str| body.get(k).and_then(Value::as_str).unwrap_or("").trim().to_string();
    let mut password = body.get("password").and_then(Value::as_str).unwrap_or("").to_string();
    if password.is_empty() {
        if let Some(d) = Some(s("deviceId")).filter(|d| !d.is_empty()).and_then(|id| app.store.device(&id).ok().flatten()).filter(is_onvif_camera) {
            password = d.connection_info.get("password").and_then(Value::as_str).unwrap_or("").to_string();
        }
    }
    let host = s("host");
    if host.is_empty() {
        return Err(err(400, "host is required"));
    }
    if password.is_empty() {
        return Err(err(400, "password is required"));
    }
    let conn = onvif::Conn {
        host: host.clone(),
        port: body.get("port").and_then(Value::as_u64).unwrap_or(80) as u16,
        username: Some(s("username")).filter(|u| !u.is_empty()).unwrap_or_else(|| "admin".into()),
        password,
        rtsp_port: None,
    };
    if app.is_demo() {
        tokio::time::sleep(Duration::from_millis(app.cfg.demo.delay_ms.min(1500))).await;
        if conn.password.trim().eq_ignore_ascii_case("wrong") {
            return Err(err(502, "Camera did not answer: the camera refused the password (401)"));
        }
        let digits: String = host.chars().filter(|c| c.is_ascii_digit()).collect();
        let serial = format!("DEMO{}", &digits[digits.len().saturating_sub(6)..]);
        return Ok(ok(json!({
            "success": true, "manufacturer": "Intelbras", "model": "iM7 Full Color", "serial": serial, "firmware": "demo",
            "streamUri": format!("rtsp://{host}:554/cam/realmonitor?channel=1&subtype=1"),
            "snapshotUri": format!("http://{host}/cgi-bin/snapshot.cgi?channel=1"),
        })));
    }
    match onvif::probe(&conn, Duration::from_secs(10)).await {
        Ok(info) => {
            let mut v = json!(info);
            v["success"] = json!(true);
            Ok(ok(v))
        }
        Err(e) => {
            tracing::warn!(host = %host, "ONVIF test connection failed: {e}");
            Err(err(502, format!("Camera did not answer: {e}")))
        }
    }
}

async fn onvif_discover(Extension(app): Ext) -> Res {
    let found: Vec<onvif::Discovered> = if app.is_demo() {
        nunsolar_demo::catalogue::CAMERAS
            .iter()
            .map(|(h, n)| onvif::Discovered { host: h.to_string(), port: 80, xaddr: format!("http://{h}/onvif/device_service"), name: Some(n.to_string()), hardware: Some("iM7".into()) })
            .collect()
    } else {
        onvif::discover(Duration::from_secs(4)).await
    };
    let known: Vec<String> = app
        .store
        .devices()
        .unwrap_or_default()
        .into_iter()
        .filter(is_onvif_camera)
        .filter_map(|d| d.connection_info.get("host").and_then(Value::as_str).map(str::to_string))
        .collect();
    Ok(ok(found
        .into_iter()
        .map(|f| {
            let mut v = json!(f);
            v["alreadyAdded"] = json!(known.contains(&f.host));
            v
        })
        .collect::<Vec<_>>()))
}

// ── Snapshot ──

fn demo_camera_svg(name: &str, at_ms: i64) -> String {
    let time = chrono::DateTime::from_timestamp_millis(at_ms).unwrap_or_default().format("%Y-%m-%d %H:%M:%S").to_string();
    let esc = |s: &str| s.replace('&', "&amp;").replace('<', "&lt;").replace('>', "&gt;").replace('"', "&quot;");
    format!(
        r##"<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 640 360" width="640" height="360">
  <defs>
    <linearGradient id="sky" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#7dd3fc"/><stop offset="1" stop-color="#e0f2fe"/></linearGradient>
    <linearGradient id="ground" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#4d7c0f"/><stop offset="1" stop-color="#365314"/></linearGradient>
  </defs>
  <rect width="640" height="360" fill="url(#sky)"/>
  <circle cx="540" cy="70" r="34" fill="#fde047"/>
  <rect y="230" width="640" height="130" fill="url(#ground)"/>
  <rect x="90" y="150" width="190" height="110" fill="#f1f5f9"/>
  <polygon points="70,150 185,85 300,150" fill="#b45309"/>
  <rect x="160" y="195" width="46" height="65" fill="#78350f"/>
  <g fill="#1e3a8a" stroke="#93c5fd" stroke-width="2">
    <polygon points="360,235 470,235 490,285 340,285"/>
    <polygon points="480,235 590,235 610,285 500,285"/>
  </g>
  <rect width="640" height="34" fill="#000" opacity="0.45"/>
  <text x="14" y="23" font-family="monospace" font-size="16" fill="#fff">{}</text>
  <text x="626" y="23" font-family="monospace" font-size="16" fill="#fff" text-anchor="end">{} UTC</text>
  <text x="626" y="346" font-family="monospace" font-size="13" fill="#fff" text-anchor="end" opacity="0.85">DEMO · simulated camera</text>
</svg>"##,
        esc(name),
        esc(&time)
    )
}

/// JPEG of what the camera sees right now: its own endpoint first, a go2rtc frame as fallback.
async fn snapshot_for(app: &App, device: &Device) -> anyhow::Result<(Vec<u8>, String, &'static str)> {
    let conn = onvif::Conn::from_json(&device.connection_info).ok_or_else(|| anyhow::anyhow!("not an ONVIF camera"))?;
    if app.is_demo() {
        return Ok((demo_camera_svg(&demo_camera_name(&conn.host), now_ms()).into_bytes(), "image/svg+xml".into(), "camera"));
    }
    let timeout = Duration::from_secs(6);
    let mut errors: Vec<String> = Vec::new();
    match onvif::fetch_with_digest(&onvif::camera_snapshot_url(&conn), &conn.username, &conn.password, timeout).await {
        Ok(res) => {
            let ctype = res.headers().get(header::CONTENT_TYPE).and_then(|h| h.to_str().ok()).unwrap_or("").to_string();
            let status = res.status();
            if status.is_success() && ctype.starts_with("image/") {
                let bytes = res.bytes().await?.to_vec();
                return Ok((bytes, ctype.split(';').next().unwrap_or("image/jpeg").to_string(), "camera"));
            }
            errors.push(format!("camera HTTP {} {ctype}", status.as_u16()));
        }
        Err(e) => errors.push(format!("camera: {e}")),
    }
    match go2rtc_base(app) {
        Some(base) => {
            let _ = sync_streams(&base, device).await;
            let client = reqwest::Client::builder().timeout(timeout).build()?;
            match client.get(format!("{base}/api/frame.jpeg")).query(&[("src", format!("cam-{}", device.id))]).send().await {
                Ok(r) if r.status().is_success() => match go2rtc_frame(r.bytes().await?.to_vec(), &conn.host) {
                    Ok(bytes) => return Ok((bytes, "image/jpeg".into(), "go2rtc")),
                    Err(e) => errors.push(e),
                },
                Ok(r) => errors.push(format!("go2rtc: frame.jpeg → HTTP {}", r.status().as_u16())),
                Err(e) => errors.push(format!("go2rtc: {}", onvif::redact_url(&e.to_string()))),
            }
        }
        None => errors.push("go2rtc not configured".into()),
    }
    anyhow::bail!("Snapshot failed — {}", errors.join("; "))
}

/// go2rtc answers 200 with an empty body when it cannot reach the camera: that is a failure, with the reason.
fn go2rtc_frame(bytes: Vec<u8>, host: &str) -> Result<Vec<u8>, String> {
    if bytes.is_empty() {
        Err(format!("go2rtc: no picture, it cannot reach the camera at {host} (RTSP port 554)"))
    } else {
        Ok(bytes)
    }
}

async fn snapshot(Extension(app): Ext, Path(id): Path<String>) -> Res {
    let device = app.store.device(&id).ok().flatten().filter(is_onvif_camera).ok_or_else(|| err(404, "Camera not found"))?;
    match snapshot_for(&app, &device).await {
        Ok((bytes, media_type, via)) => Ok(([(header::CONTENT_TYPE, media_type.as_str()), (header::CACHE_CONTROL, "no-store"), (header::HeaderName::from_static("x-snapshot-via"), via)], bytes).into_response()),
        Err(e) => Err(err(502, e.to_string())),
    }
}

// ── go2rtc ──

fn go2rtc_base(app: &App) -> Option<String> {
    if app.is_demo() {
        return None;
    }
    let s = app.store.setting("go2rtc_url").ok().flatten().filter(|v| !v.trim().is_empty());
    let url = s.or_else(|| std::env::var("GO2RTC_URL").ok().filter(|v| !v.trim().is_empty())).unwrap_or_else(|| "http://127.0.0.1:1984".into());
    Some(url.trim().trim_end_matches('/').to_string())
}

fn stream_re() -> &'static regex::Regex {
    static R: OnceLock<regex::Regex> = OnceLock::new();
    R.get_or_init(|| regex::Regex::new(r"(?i)^cam-([0-9a-z][0-9a-z-]{2,}?)(-main)?$").expect("regex"))
}

/// `cam-<deviceId>` / `cam-<deviceId>-main` of an ONVIF camera we know → its device.
fn stream_device(app: &App, src: &str) -> Option<Device> {
    let id = src.strip_prefix("cam-")?;
    if !stream_re().is_match(src) {
        return None;
    }
    let (id, _) = match id.strip_suffix("-main") {
        Some(base) if app.store.device(base).ok().flatten().is_some() => (base.to_string(), true),
        _ => (id.to_string(), false),
    };
    app.store.device(&id).ok().flatten().filter(is_onvif_camera)
}

/// Registers (or refreshes) both RTSP streams of a camera in go2rtc. The RTSP URL carries the password: never logged.
async fn sync_streams(base: &str, device: &Device) -> anyhow::Result<()> {
    let conn = onvif::Conn::from_json(&device.connection_info).ok_or_else(|| anyhow::anyhow!("not an ONVIF camera"))?;
    let client = reqwest::Client::builder().timeout(Duration::from_secs(5)).build()?;
    for (name, subtype) in [(format!("cam-{}", device.id), 1u8), (format!("cam-{}-main", device.id), 0u8)] {
        let res = client.put(format!("{base}/api/streams")).query(&[("name", name.as_str()), ("src", onvif::build_rtsp_url(&conn, subtype).as_str())]).send().await;
        match res {
            Ok(r) if r.status().is_success() || r.status().as_u16() == 404 => {}
            Ok(r) => anyhow::bail!("go2rtc PUT api/streams → HTTP {}", r.status().as_u16()),
            Err(_) => anyhow::bail!("go2rtc unreachable"),
        }
    }
    Ok(())
}

async fn go2rtc_status(Extension(app): Ext) -> Res {
    let Some(base) = go2rtc_base(&app) else { return Ok(ok(json!({"configured": false, "up": false, "streams": []}))) };
    let client = reqwest::Client::builder().timeout(Duration::from_millis(1500)).build().map_err(|_| err(500, "http"))?;
    let res = match client.get(format!("{base}/api/streams")).send().await {
        Ok(r) if r.status().is_success() => r,
        _ => return Ok(ok(json!({"configured": true, "up": false, "streams": []}))),
    };
    let raw: Value = res.json().await.unwrap_or(json!({}));
    let streams: Vec<Value> = raw
        .as_object()
        .map(|m| {
            m.iter()
                .filter_map(|(name, s)| {
                    let c = stream_re().captures(name)?;
                    let count = |k: &str| s.get(k).and_then(Value::as_array).map_or(0, |a| a.len());
                    Some(json!({
                        "name": name, "deviceId": &c[1], "profile": if c.get(2).is_some() { "main" } else { "sub" },
                        "producers": count("producers"), "consumers": count("consumers"),
                    }))
                })
                .collect()
        })
        .unwrap_or_default();
    let viewers = migrated(&app).viewers.lock().unwrap().clone();
    Ok(ok(json!({"configured": true, "up": true, "streams": streams, "viewers": viewers})))
}

/// go2rtc paths the browser player needs (HLS segments included); nothing else is reachable.
fn proxy_path_ok(rest: &str) -> bool {
    static R: OnceLock<regex::Regex> = OnceLock::new();
    R.get_or_init(|| regex::Regex::new(r"^(frame\.jpeg|stream\.m3u8|stream\.mp4|stream\.mjpeg|hls/(playlist\.m3u8|init\.mp4|segment\.m4s|segment\.ts))$").expect("regex")).is_match(rest)
}

async fn go2rtc_proxy(Extension(app): Ext, Path(rest): Path<String>, Query(q): Query<HashMap<String, String>>) -> Res {
    if !proxy_path_ok(&rest) {
        return Err(err(404, "Not found"));
    }
    let base = go2rtc_base(&app).ok_or_else(|| err(503, "Stream server not configured"))?;
    if !rest.starts_with("hls/") {
        let device = q.get("src").and_then(|s| stream_device(&app, s)).ok_or_else(|| err(404, "Unknown stream"))?;
        let _ = sync_streams(&base, &device).await;
    }
    let params: Vec<(String, String)> = q.into_iter().filter(|(k, _)| k != "token").collect();
    let client = reqwest::Client::new();
    let res = client.get(format!("{base}/api/{rest}")).query(&params).send().await.map_err(|_| err(502, "Stream server unavailable"))?;
    if !res.status().is_success() {
        let code = if res.status().as_u16() == 404 { 404 } else { 502 };
        return Err(err(code, format!("stream server HTTP {}", res.status().as_u16())));
    }
    let ctype = res.headers().get(header::CONTENT_TYPE).cloned();
    let mut resp = Response::new(Body::from_stream(res.bytes_stream()));
    resp.headers_mut().insert(header::CACHE_CONTROL, "no-store".parse().unwrap());
    if let Some(t) = ctype {
        resp.headers_mut().insert(header::CONTENT_TYPE, t);
    }
    Ok(resp)
}

fn header_str<'a>(h: &'a HeaderMap, k: &str) -> &'a str {
    h.get(k).and_then(|v| v.to_str().ok()).unwrap_or("")
}

/// The player websocket (MSE/HLS/MJPEG signalling + media), piped byte for byte
/// to go2rtc: the upgrade handshake is forwarded, then both directions are copied.
async fn go2rtc_ws(Extension(app): Ext, mut req: Request) -> Res {
    let q: HashMap<String, String> = req.uri().query().map(|s| url_query(s)).unwrap_or_default();
    let src = q.get("src").cloned().unwrap_or_default();
    let headers = req.headers().clone();
    if !header_str(&headers, "upgrade").eq_ignore_ascii_case("websocket") {
        return Err(err(400, "Expected a websocket upgrade"));
    }
    let device = stream_device(&app, &src).ok_or_else(|| err(404, "unknown stream"))?;
    let base = go2rtc_base(&app).ok_or_else(|| err(503, "stream server not configured"))?;
    let _ = sync_streams(&base, &device).await;
    let url = reqwest::Url::parse(&base).map_err(|_| err(503, "stream server not configured"))?;
    let host = url.host_str().unwrap_or("127.0.0.1").to_string();
    let port = url.port_or_known_default().unwrap_or(1984);
    let mut upstream = tokio::time::timeout(Duration::from_secs(5), tokio::net::TcpStream::connect((host.as_str(), port)))
        .await
        .map_err(|_| err(502, "stream server unavailable"))?
        .map_err(|_| err(502, "stream server unavailable"))?;
    let path = format!("{}/api/ws?src={}", url.path().trim_end_matches('/'), crate::routes_library::storage::uri_encode(&src, false));
    let mut handshake = format!(
        "GET {path} HTTP/1.1\r\nHost: {host}:{port}\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: {}\r\nSec-WebSocket-Version: 13\r\n",
        header_str(&headers, "sec-websocket-key")
    );
    for h in ["sec-websocket-protocol", "sec-websocket-extensions"] {
        let v = header_str(&headers, h);
        if !v.is_empty() {
            handshake.push_str(&format!("{h}: {v}\r\n"));
        }
    }
    handshake.push_str("\r\n");
    upstream.write_all(handshake.as_bytes()).await.map_err(|_| err(502, "stream server unavailable"))?;
    let mut buf = Vec::with_capacity(1024);
    let head_end = loop {
        let mut chunk = [0u8; 1024];
        let n = tokio::time::timeout(Duration::from_secs(5), upstream.read(&mut chunk)).await.map_err(|_| err(502, "stream server unavailable"))?.map_err(|_| err(502, "stream server unavailable"))?;
        if n == 0 {
            return Err(err(502, "stream server unavailable"));
        }
        buf.extend_from_slice(&chunk[..n]);
        if let Some(p) = buf.windows(4).position(|w| w == b"\r\n\r\n") {
            break p + 4;
        }
        if buf.len() > 16 * 1024 {
            return Err(err(502, "stream server unavailable"));
        }
    };
    let head = String::from_utf8_lossy(&buf[..head_end]).to_string();
    let leftover = buf[head_end..].to_vec();
    if !head.starts_with("HTTP/1.1 101") {
        return Err(err(502, "stream server refused the stream"));
    }
    let mut resp = Response::builder().status(StatusCode::SWITCHING_PROTOCOLS).header(header::UPGRADE, "websocket").header(header::CONNECTION, "Upgrade");
    for line in head.lines().skip(1) {
        if let Some((k, v)) = line.split_once(':') {
            let k = k.trim().to_ascii_lowercase();
            if k.starts_with("sec-websocket-") {
                resp = resp.header(k, v.trim());
            }
        }
    }
    let on_upgrade = hyper::upgrade::on(&mut req);
    let st = migrated(&app);
    tokio::spawn(async move {
        *st.viewers.lock().unwrap().entry(src.clone()).or_insert(0) += 1;
        if let Ok(upgraded) = on_upgrade.await {
            let mut client = hyper_util::rt::TokioIo::new(upgraded);
            if client.write_all(&leftover).await.is_ok() {
                let _ = tokio::io::copy_bidirectional(&mut client, &mut upstream).await;
            }
        }
        let mut v = st.viewers.lock().unwrap();
        if let Some(n) = v.get_mut(&src) {
            *n -= 1;
            if *n <= 0 {
                v.remove(&src);
            }
        }
    });
    resp.body(Body::empty()).map_err(|_| err(500, "upgrade failed"))
}

fn url_query(s: &str) -> HashMap<String, String> {
    s.split('&')
        .filter_map(|kv| {
            let (k, v) = kv.split_once('=').unwrap_or((kv, ""));
            let dec = |x: &str| {
                let x = x.replace('+', " ");
                let b = x.as_bytes();
                let mut out = Vec::new();
                let mut i = 0;
                while i < b.len() {
                    if b[i] == b'%' && i + 2 < b.len() {
                        if let Ok(n) = u8::from_str_radix(&x[i + 1..i + 3], 16) {
                            out.push(n);
                            i += 3;
                            continue;
                        }
                    }
                    out.push(b[i]);
                    i += 1;
                }
                String::from_utf8_lossy(&out).to_string()
            };
            (!k.is_empty()).then(|| (dec(k), dec(v)))
        })
        .collect()
}

// ── Nest (Google Smart Device Management) ──

const SDM_BASE: &str = "https://smartdevicemanagement.googleapis.com/v1";
const CAMERA_SDM_TYPES: [&str; 3] = ["sdm.devices.types.CAMERA", "sdm.devices.types.DOORBELL", "sdm.devices.types.DISPLAY"];

struct NestCfg {
    client_id: String,
    client_secret: String,
    project_id: String,
    refresh_token: String,
    pubsub: bool,
}

fn nest_cfg(app: &App) -> NestCfg {
    let s = app.store.settings().unwrap_or_default();
    let g = |k: &str| if app.is_demo() { String::new() } else { s.get(k).map(|v| v.trim().to_string()).unwrap_or_default() };
    NestCfg {
        client_id: g("nest_client_id"),
        client_secret: g("nest_client_secret"),
        project_id: g("nest_project_id"),
        refresh_token: g("nest_refresh_token"),
        pubsub: !g("nest_gcp_project_id").is_empty() && !g("nest_pubsub_topic").is_empty(),
    }
}

impl NestCfg {
    fn oauth_configured(&self) -> bool {
        !self.client_id.is_empty() && !self.client_secret.is_empty() && !self.project_id.is_empty()
    }
}

fn redirect_uri(app: &App) -> String {
    format!("http://localhost:{}/api/nest/oauth/callback", app.cfg.server.port)
}

async fn token_request(params: &[(&str, &str)]) -> anyhow::Result<Value> {
    let base = std::env::var("GOOGLE_OAUTH_TOKEN_URL").unwrap_or_else(|_| "https://oauth2.googleapis.com/token".into());
    let res = reqwest::Client::new().post(base).form(params).send().await?;
    let status = res.status();
    let body: Value = res.json().await.unwrap_or(json!({}));
    if !status.is_success() {
        let e = body.get("error").and_then(Value::as_str).unwrap_or("");
        let d = body.get("error_description").and_then(Value::as_str).unwrap_or("");
        anyhow::bail!("OAuth token request failed ({}): {e} {d}", status.as_u16());
    }
    Ok(body)
}

async fn nest_access_token(app: &App, cfg: &NestCfg) -> anyhow::Result<String> {
    let st = migrated(app);
    if let Some((tok, exp)) = st.nest_token.lock().unwrap().clone() {
        if exp - 60_000 > now_ms() {
            return Ok(tok);
        }
    }
    let body = token_request(&[
        ("client_id", &cfg.client_id),
        ("client_secret", &cfg.client_secret),
        ("refresh_token", &cfg.refresh_token),
        ("grant_type", "refresh_token"),
    ])
    .await?;
    let tok = body.get("access_token").and_then(Value::as_str).ok_or_else(|| anyhow::anyhow!("no access token"))?.to_string();
    let exp = now_ms() + body.get("expires_in").and_then(Value::as_i64).unwrap_or(3600) * 1000;
    *st.nest_token.lock().unwrap() = Some((tok.clone(), exp));
    Ok(tok)
}

async fn sdm(app: &App, cfg: &NestCfg, method: reqwest::Method, url: String, body: Option<Value>) -> anyhow::Result<Value> {
    let token = nest_access_token(app, cfg).await?;
    let mut req = reqwest::Client::builder().timeout(Duration::from_secs(20)).build()?.request(method, url).bearer_auth(token);
    if let Some(b) = body {
        req = req.json(&b);
    }
    let res = req.send().await?;
    let status = res.status();
    let v: Value = res.json().await.unwrap_or(json!({}));
    if !status.is_success() {
        let msg = v.pointer("/error/message").and_then(Value::as_str).unwrap_or("request failed");
        anyhow::bail!("SDM API {}: {msg}", status.as_u16());
    }
    Ok(v)
}

async fn sdm_devices(app: &App, cfg: &NestCfg) -> anyhow::Result<Vec<Value>> {
    let v = sdm(app, cfg, reqwest::Method::GET, format!("{SDM_BASE}/enterprises/{}/devices", cfg.project_id), None).await?;
    Ok(v.get("devices").and_then(Value::as_array).cloned().unwrap_or_default())
}

async fn nest_status(Extension(app): Ext) -> Res {
    let cfg = nest_cfg(&app);
    let configured = cfg.oauth_configured();
    if !configured || cfg.refresh_token.is_empty() {
        return Ok(ok(json!({"configured": configured, "connected": false, "pubsubConfigured": cfg.pubsub})));
    }
    match sdm_devices(&app, &cfg).await {
        Ok(devs) => {
            let n = devs.iter().filter(|d| CAMERA_SDM_TYPES.contains(&d.get("type").and_then(Value::as_str).unwrap_or(""))).count();
            Ok(ok(json!({"configured": true, "connected": true, "pubsubConfigured": cfg.pubsub, "deviceCount": n})))
        }
        Err(e) => Ok(ok(json!({"configured": true, "connected": false, "pubsubConfigured": cfg.pubsub, "error": e.to_string()}))),
    }
}

fn nest_auth_url(app: &App, cfg: &NestCfg) -> String {
    let e = |s: &str| crate::routes_library::storage::uri_encode(s, false);
    format!(
        "https://nestservices.google.com/partnerconnections/{}/auth?redirect_uri={}&access_type=offline&prompt=consent&client_id={}&response_type=code&scope={}",
        cfg.project_id,
        e(&redirect_uri(app)),
        e(&cfg.client_id),
        e("https://www.googleapis.com/auth/sdm.service https://www.googleapis.com/auth/pubsub")
    )
}

async fn nest_oauth_url(Extension(app): Ext) -> Res {
    let cfg = nest_cfg(&app);
    if !cfg.oauth_configured() {
        return Err(err(400, "Set the Nest client ID, client secret and Device Access project ID in Settings first"));
    }
    Ok(ok(json!({"url": nest_auth_url(&app, &cfg)})))
}

async fn complete_oauth(app: &App, code: &str) -> anyhow::Result<()> {
    let cfg = nest_cfg(app);
    let redirect = redirect_uri(app);
    let body = token_request(&[
        ("client_id", &cfg.client_id),
        ("client_secret", &cfg.client_secret),
        ("code", code),
        ("grant_type", "authorization_code"),
        ("redirect_uri", &redirect),
    ])
    .await?;
    let refresh = body.get("refresh_token").and_then(Value::as_str).ok_or_else(|| {
        anyhow::anyhow!("Google did not return a refresh token — remove the app from your Google account permissions and connect again")
    })?;
    let mut m = std::collections::BTreeMap::new();
    m.insert("nest_refresh_token".to_string(), refresh.to_string());
    app.store.set_settings(&m)?;
    *migrated(app).nest_token.lock().unwrap() = None;
    for d in app.store.devices().unwrap_or_default().into_iter().filter(|d| d.kind == "nest_camera" && d.enabled) {
        app.collectors.start(&d);
    }
    Ok(())
}

#[derive(Deserialize)]
struct CallbackQuery {
    code: Option<String>,
    error: Option<String>,
}

async fn nest_oauth_callback(Extension(app): Ext, Query(q): Query<CallbackQuery>) -> Response {
    let esc = |s: &str| s.replace('&', "&amp;").replace('<', "&lt;").replace('>', "&gt;");
    match (q.code, q.error) {
        (Some(code), None) => match complete_oauth(&app, &code).await {
            Ok(()) => Html("<h3>Nest connected — you can close this tab and return to NunSolar.</h3>".to_string()).into_response(),
            Err(e) => Html(format!("<h3>Nest connection failed: {}</h3>", esc(&e.to_string()))).into_response(),
        },
        (_, e) => Html(format!("<h3>Nest connection failed{}</h3>", e.map(|e| format!(": {}", esc(&e))).unwrap_or_default())).into_response(),
    }
}

async fn nest_oauth_exchange(Extension(app): Ext, body: Option<Json<Value>>) -> Res {
    if !nest_cfg(&app).oauth_configured() {
        return Err(err(400, "Nest OAuth credentials not configured"));
    }
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let mut code = body.get("code").and_then(Value::as_str).map(str::to_string);
    if code.is_none() {
        if let Some(u) = body.get("url").and_then(Value::as_str) {
            let parsed = reqwest::Url::parse(u).map_err(|_| err(400, "Invalid URL"))?;
            code = parsed.query_pairs().find(|(k, _)| k == "code").map(|(_, v)| v.to_string());
        }
    }
    let code = code.filter(|c| !c.is_empty()).ok_or_else(|| err(400, "No authorization code found in the pasted URL"))?;
    complete_oauth(&app, &code).await.map_err(|e| err(502, e.to_string()))?;
    Ok(ok(json!({"success": true})))
}

async fn nest_discover(Extension(app): Ext) -> Res {
    let cfg = nest_cfg(&app);
    if !cfg.oauth_configured() || cfg.refresh_token.is_empty() {
        return Err(err(400, "Nest is not connected. Configure and connect it in Settings"));
    }
    let devs = sdm_devices(&app, &cfg).await.map_err(|e| err(502, format!("Nest API error: {e}")))?;
    let existing: Vec<String> = app
        .store
        .devices()
        .unwrap_or_default()
        .into_iter()
        .filter(|d| d.kind == "nest_camera")
        .filter_map(|d| d.connection_info.get("sdmDeviceName").and_then(Value::as_str).map(str::to_string))
        .collect();
    let out: Vec<Value> = devs
        .into_iter()
        .filter(|d| CAMERA_SDM_TYPES.contains(&d.get("type").and_then(Value::as_str).unwrap_or("")))
        .map(|d| {
            let name = d.get("name").and_then(Value::as_str).unwrap_or("").to_string();
            let traits = d.get("traits").cloned().unwrap_or(json!({}));
            let display = d
                .pointer("/parentRelations/0/displayName")
                .and_then(Value::as_str)
                .filter(|s| !s.is_empty())
                .or_else(|| traits.pointer("/sdm.devices.traits.Info/customName").and_then(Value::as_str).filter(|s| !s.is_empty()))
                .unwrap_or("Nest camera");
            let protocols = traits.get("sdm.devices.traits.CameraLiveStream").and_then(|t| t.get("supportedProtocols")).and_then(Value::as_array).cloned().unwrap_or_default();
            json!({
                "sdmDeviceName": name, "displayName": display, "type": d.get("type"),
                "traits": traits.as_object().map(|m| m.keys().cloned().collect::<Vec<_>>()).unwrap_or_default(),
                "hasWebRtc": protocols.iter().any(|p| p == "WEB_RTC"),
                "hasClipPreview": traits.get("sdm.devices.traits.CameraClipPreview").is_some(),
                "hasEventImage": traits.get("sdm.devices.traits.CameraEventImage").is_some(),
                "alreadyAdded": existing.contains(&name),
            })
        })
        .collect();
    Ok(ok(out))
}

fn nest_camera(app: &App, id: &str) -> Result<(Device, String), Response> {
    let d = app.store.device(id).ok().flatten().filter(|d| d.kind == "nest_camera").ok_or_else(|| err(404, "Camera not found"))?;
    let name = d.connection_info.get("sdmDeviceName").and_then(Value::as_str).unwrap_or("").to_string();
    Ok((d, name))
}

async fn execute(app: &App, sdm_name: &str, command: &str, params: Value) -> Result<Value, Response> {
    let cfg = nest_cfg(app);
    if !cfg.oauth_configured() || cfg.refresh_token.is_empty() {
        return Err(err(400, "Nest not connected"));
    }
    let v = sdm(app, &cfg, reqwest::Method::POST, format!("{SDM_BASE}/{sdm_name}:executeCommand"), Some(json!({"command": command, "params": params})))
        .await
        .map_err(|e| err(502, e.to_string()))?;
    Ok(v.get("results").cloned().unwrap_or(json!({})))
}

async fn stream_start(Extension(app): Ext, Path(id): Path<String>, body: Option<Json<Value>>) -> Res {
    let (_, sdm_name) = nest_camera(&app, &id)?;
    let offer = body.as_ref().and_then(|b| b.get("offerSdp")).and_then(Value::as_str).unwrap_or("").to_string();
    let cfg = nest_cfg(&app);
    if !cfg.oauth_configured() || cfg.refresh_token.is_empty() {
        return Err(err(400, "Nest not connected"));
    }
    if offer.is_empty() {
        return Err(err(400, "offerSdp is required"));
    }
    let r = execute(&app, &sdm_name, "sdm.devices.commands.CameraLiveStream.GenerateWebRtcStream", json!({"offerSdp": offer})).await?;
    Ok(ok(json!({"answerSdp": r.get("answerSdp"), "mediaSessionId": r.get("mediaSessionId"), "expiresAt": r.get("expiresAt")})))
}

async fn stream_extend(Extension(app): Ext, Path(id): Path<String>, body: Option<Json<Value>>) -> Res {
    let (_, sdm_name) = nest_camera(&app, &id)?;
    let session = body.as_ref().and_then(|b| b.get("mediaSessionId")).cloned().unwrap_or(Value::Null);
    let r = execute(&app, &sdm_name, "sdm.devices.commands.CameraLiveStream.ExtendWebRtcStream", json!({"mediaSessionId": session})).await?;
    Ok(ok(json!({"mediaSessionId": r.get("mediaSessionId"), "expiresAt": r.get("expiresAt")})))
}

async fn stream_stop(Extension(app): Ext, Path((id, session)): Path<(String, String)>) -> Res {
    let (_, sdm_name) = nest_camera(&app, &id)?;
    if let Err(e) = execute(&app, &sdm_name, "sdm.devices.commands.CameraLiveStream.StopWebRtcStream", json!({"mediaSessionId": session})).await {
        // Best effort: sessions expire after five minutes anyway.
        if e.status() == StatusCode::BAD_REQUEST {
            return Err(e);
        }
    }
    Ok(ok(json!({"success": true})))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn proxies_only_player_paths() {
        for p in ["frame.jpeg", "stream.m3u8", "stream.mp4", "stream.mjpeg", "hls/playlist.m3u8", "hls/segment.ts"] {
            assert!(proxy_path_ok(p), "{p}");
        }
        for p in ["streams", "config", "../streams", "hls/../streams", "ws"] {
            assert!(!proxy_path_ok(p), "{p}");
        }
    }

    #[test]
    fn stream_names() {
        assert!(stream_re().is_match("cam-3f2a9c1e-1111-2222-3333-444455556666"));
        assert_eq!(&stream_re().captures("cam-3f2a9c1e-1111-2222-3333-444455556666-main").unwrap()[1], "3f2a9c1e-1111-2222-3333-444455556666");
        assert!(stream_re().captures("cam-3f2a9c1e-main").unwrap().get(2).is_some());
        assert!(!stream_re().is_match("evil"));
        assert!(!stream_re().is_match("cam-x y"));
    }

    #[test]
    fn an_empty_go2rtc_frame_is_a_failure_with_the_reason() {
        let e = go2rtc_frame(Vec::new(), "192.168.86.21").unwrap_err();
        assert!(e.contains("cannot reach the camera at 192.168.86.21"), "{e}");
        assert_eq!(go2rtc_frame(vec![0xff, 0xd8], "x").unwrap(), vec![0xff, 0xd8]);
    }

    #[test]
    fn parses_queries_and_draws_the_demo_picture() {
        let q = url_query("src=cam-abc%2Dd&token=x+y");
        assert_eq!(q.get("src").map(String::as_str), Some("cam-abc-d"));
        assert_eq!(q.get("token").map(String::as_str), Some("x y"));
        let svg = demo_camera_svg("Gate <camera>", 0);
        assert!(svg.contains("Gate &lt;camera&gt;") && svg.contains("1970-01-01 00:00:00 UTC"));
    }
}

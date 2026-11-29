//! TV / Cast: /api/cast*, /tv/background.
//!
//! TVs (Chromecast / Cast-enabled) showing the TV dashboard:
//!   GET    /api/cast                       address + every saved TV with what it is doing now
//!   PUT    /api/cast/config                { baseUrl } the address the TVs load NunSolar from
//!   POST   /api/cast/scan                  { subnet? } search the network, remember what answers
//!   POST   /api/cast/devices               { host } add one TV by IP
//!   DELETE /api/cast/devices/:id
//!   POST   /api/cast/devices/:id/show      { replace?, path? } put the TV dashboard — or the dashboard page `path` — on it (409 when it is busy)
//!   POST   /api/cast/devices/:id/stop      { force? }
//!
//! The photo behind the TV dashboard (set on the TV page or in Settings → TV Dashboard):
//!   GET    /api/cast/background            { background } its address, or null
//!   PUT    /api/cast/background            body: the photo itself (image/jpeg | image/png | image/webp)
//!   DELETE /api/cast/background
//!   GET    /tv/background                  the photo, for the TV page — outside /api like /tv, so a TV needs no login
//!
//! GET /ws: the TV dashboard's liveness socket (hello, then a ping every 15 s).
//!
//! Kept in the settings table, never sent through PUT /api/settings (that route restarts every
//! collector): `cast_devices` (JSON list), `tv_base_url` (the address the TVs load NunSolar
//! from) and `cast_scan_subnets` (where TVs were found last).

mod background;
mod castv2;
mod ops;

use std::net::Ipv4Addr;
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;

use axum::body::{Body, Bytes};
use axum::extract::{Path, Query};
use axum::http::{header, HeaderMap, HeaderValue, Method, StatusCode};
use axum::response::{IntoResponse, Response};
use axum::routing::{get, post, put};
use axum::{Extension, Json, Router};
use futures_util::future::BoxFuture;
use futures_util::FutureExt;
use serde_json::{json, Value};

use crate::app::App;
use background::{TvBackground, MAX_BACKGROUND_BYTES};
use ops::{CastStatus, CastTarget, FoundCast, ShowOptions};

/// Settings the cast module owns; not for PUT /api/settings (and not shown by GET /api/settings).
#[allow(dead_code)]
pub const CAST_SETTING_KEYS: [&str; 3] = ["cast_devices", "tv_base_url", "cast_scan_subnets"];

/// The TV dashboard: the page made for TVs, and what the Energy Flow home page is shown as on one.
pub const TV_PAGE: &str = "/tv";

// Not pages: the API, the live socket, static files.
const NOT_PAGES: [&str; 4] = ["api", "ws", "assets", "local"];

/* ───────────────────────────── errors ───────────────────────────── */

#[derive(Debug, Clone, PartialEq)]
pub enum CastError {
    /// The TV is running something else (Netflix, YouTube…) and the caller did not ask to replace it.
    Busy(String),
    /// A refusal of ours, with its HTTP status.
    Status(u16, String),
    /// The TV not answering the way it should (off, moved to another address…).
    Net(String),
}

impl CastError {
    pub fn message(&self) -> String {
        match self {
            CastError::Busy(app) => format!("the TV is showing {app}"),
            CastError::Status(_, m) | CastError::Net(m) => m.clone(),
        }
    }
    fn bad(m: &str) -> Self {
        CastError::Status(400, m.to_string())
    }
}

fn fail(e: CastError) -> Response {
    match &e {
        CastError::Busy(app) => (StatusCode::CONFLICT, Json(json!({"error": e.message(), "busy": app}))).into_response(),
        CastError::Status(code, m) => {
            (StatusCode::from_u16(*code).unwrap_or(StatusCode::BAD_REQUEST), Json(json!({"error": m}))).into_response()
        }
        CastError::Net(m) => (StatusCode::BAD_GATEWAY, Json(json!({"error": format!("could not reach the TV: {m}")}))).into_response(),
    }
}

/* ───────────────────────────── the network calls ───────────────────────────── */

/// The network calls, replaceable in tests and in the demo.
pub trait CastOps: Send + Sync {
    fn status(&self, host: String) -> BoxFuture<'static, Result<CastStatus, CastError>>;
    fn show(&self, host: String, url: String, replace: bool) -> BoxFuture<'static, Result<(), CastError>>;
    fn stop(&self, host: String, force: bool) -> BoxFuture<'static, Result<bool, CastError>>;
    fn probe(&self, host: String) -> BoxFuture<'static, Option<FoundCast>>;
    fn scan(&self, prefix: String) -> BoxFuture<'static, Result<Vec<FoundCast>, CastError>>;
}

pub struct RealOps;

impl CastOps for RealOps {
    fn status(&self, host: String) -> BoxFuture<'static, Result<CastStatus, CastError>> {
        async move { ops::cast_status(&CastTarget::new(&host), 3000).await }.boxed()
    }
    fn show(&self, host: String, url: String, replace: bool) -> BoxFuture<'static, Result<(), CastError>> {
        async move { ops::show_url(&CastTarget::new(&host), &url, ShowOptions { replace, ..Default::default() }).await }.boxed()
    }
    fn stop(&self, host: String, force: bool) -> BoxFuture<'static, Result<bool, CastError>> {
        async move { ops::stop_showing(&CastTarget::new(&host), force).await }.boxed()
    }
    fn probe(&self, host: String) -> BoxFuture<'static, Option<FoundCast>> {
        async move { ops::probe_cast_device(&host, 2500, 8443, 8008).await }.boxed()
    }
    fn scan(&self, prefix: String) -> BoxFuture<'static, Result<Vec<FoundCast>, CastError>> {
        async move { Ok(ops::scan_subnet(&prefix).await) }.boxed()
    }
}

/// TV casting in demo mode: a simulated home has no TVs, and a demo must never search the real
/// network or put anything on a real screen. Every network call finds or does nothing.
pub struct DemoOps;

impl CastOps for DemoOps {
    // No answer: a TV that does not answer is shown as offline.
    fn status(&self, _host: String) -> BoxFuture<'static, Result<CastStatus, CastError>> {
        async { Err(CastError::Net("There are no TVs in the demo.".into())) }.boxed()
    }
    fn show(&self, _host: String, _url: String, _replace: bool) -> BoxFuture<'static, Result<(), CastError>> {
        async { Err(CastError::Status(409, "Casting to a TV is turned off in the demo.".into())) }.boxed()
    }
    fn stop(&self, _host: String, _force: bool) -> BoxFuture<'static, Result<bool, CastError>> {
        async { Ok(false) }.boxed()
    }
    fn probe(&self, _host: String) -> BoxFuture<'static, Option<FoundCast>> {
        async { None }.boxed()
    }
    fn scan(&self, _prefix: String) -> BoxFuture<'static, Result<Vec<FoundCast>, CastError>> {
        async { Ok(Vec::new()) }.boxed()
    }
}

/* ───────────────────────────── the service ───────────────────────────── */

pub trait Settings: Send + Sync {
    fn get(&self, key: &str) -> Option<String>;
    fn set(&self, key: &str, value: &str);
}

struct StoreSettings<'a>(&'a nunsolar_store::Store);

impl Settings for StoreSettings<'_> {
    fn get(&self, key: &str) -> Option<String> {
        self.0.setting(key).ok().flatten()
    }
    fn set(&self, key: &str, value: &str) {
        let mut m = std::collections::BTreeMap::new();
        m.insert(key.to_string(), value.to_string());
        if let Err(e) = self.0.set_settings(&m) {
            tracing::error!("cast: saving setting {key} failed: {e:#}");
        }
    }
}

/// Per-instance state of the module.
#[derive(Default)]
pub struct CastModule {
    scanning: AtomicBool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct SavedCastDevice {
    pub id: String,
    pub name: String,
    pub host: String,
    pub model: String,
}

impl SavedCastDevice {
    fn to_json(&self) -> Value {
        json!({"id": self.id, "name": self.name, "host": self.host, "model": self.model})
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct RequestOrigin {
    pub protocol: String,
    pub host: String,
}

/// A page of this dashboard, as the path a TV may be sent to — or None for anything else.
/// Deliberately narrow: one lowercase segment (every dashboard route is one), nothing a browser would
/// read as another host, no query. The server adds the address in front and the query behind, so a
/// caller can only ever choose WHICH of our own pages a TV opens.
pub fn castable_path(input: &Value) -> Option<String> {
    let s = match input {
        Value::Null => return Some(TV_PAGE.into()),
        Value::String(s) => s.as_str(),
        _ => return None,
    };
    if s.is_empty() || s == "/" {
        return Some(TV_PAGE.into());
    }
    let seg = s.strip_prefix('/')?;
    let b = seg.as_bytes();
    let ok = !b.is_empty()
        && b.len() <= 64
        && (b[0].is_ascii_lowercase() || b[0].is_ascii_digit())
        && b.iter().all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || *c == b'-');
    if !ok || NOT_PAGES.contains(&seg) {
        return None;
    }
    Some(s.to_string())
}

/// Every `\b(?:\d{1,3}\.){3}\d{1,3}\b` in the text.
fn ipv4s_in_text(text: &str) -> Vec<String> {
    let b = text.as_bytes();
    let word = |i: usize| b.get(i).map_or(false, |c| c.is_ascii_alphanumeric() || *c == b'_');
    let mut out = Vec::new();
    let mut i = 0;
    while i < b.len() {
        if !b[i].is_ascii_digit() || (i > 0 && word(i - 1)) {
            i += 1;
            continue;
        }
        let mut j = i;
        let mut ok = true;
        for octet in 0..4 {
            let start = j;
            while j < b.len() && b[j].is_ascii_digit() {
                j += 1;
            }
            if j == start || j - start > 3 {
                ok = false;
                break;
            }
            if octet < 3 {
                if b.get(j) != Some(&b'.') {
                    ok = false;
                    break;
                }
                j += 1;
            }
        }
        if ok && !word(j) {
            out.push(text[i..j].to_string());
            i = j;
        } else {
            i += 1;
        }
    }
    out
}

/// Non-internal IPv4 addresses of this machine (`os.networkInterfaces()`).
fn local_ipv4s() -> Vec<String> {
    let mut out = Vec::new();
    // SAFETY: getifaddrs/freeifaddrs as documented; the list is only read before it is freed.
    unsafe {
        let mut list: *mut libc::ifaddrs = std::ptr::null_mut();
        if libc::getifaddrs(&mut list) != 0 {
            return out;
        }
        let mut cur = list;
        while !cur.is_null() {
            let ifa = &*cur;
            if !ifa.ifa_addr.is_null()
                && (*ifa.ifa_addr).sa_family as i32 == libc::AF_INET
                && (ifa.ifa_flags as i64) & (libc::IFF_LOOPBACK as i64) == 0
            {
                let sin = &*(ifa.ifa_addr as *const libc::sockaddr_in);
                out.push(Ipv4Addr::from(u32::from_be(sin.sin_addr.s_addr)).to_string());
            }
            cur = ifa.ifa_next;
        }
        libc::freeifaddrs(list);
    }
    out
}

pub struct CastService<'a> {
    settings: &'a dyn Settings,
    ops: Arc<dyn CastOps>,
    /// Text that may hold addresses of other devices on the TVs' network (device connection settings).
    device_addresses: Vec<String>,
    /// Non-internal IPv4 addresses of the server.
    local_addresses: Vec<String>,
    scanning: &'a AtomicBool,
}

struct ScanGuard<'a>(&'a AtomicBool);
impl Drop for ScanGuard<'_> {
    fn drop(&mut self) {
        self.0.store(false, Ordering::SeqCst);
    }
}

impl<'a> CastService<'a> {
    pub fn new(
        settings: &'a dyn Settings,
        ops: Arc<dyn CastOps>,
        device_addresses: Vec<String>,
        local_addresses: Vec<String>,
        scanning: &'a AtomicBool,
    ) -> Self {
        CastService { settings, ops, device_addresses, local_addresses, scanning }
    }

    pub fn devices(&self) -> Vec<SavedCastDevice> {
        let Some(list) = self.settings.get("cast_devices").and_then(|s| serde_json::from_str::<Value>(&s).ok()) else {
            return Vec::new();
        };
        let Some(list) = list.as_array() else { return Vec::new() };
        let text = |v: Option<&Value>| match v {
            None | Some(Value::Null) => None,
            Some(Value::String(s)) => Some(s.clone()),
            Some(o) => Some(o.to_string()),
        };
        list.iter()
            .filter_map(|d| {
                let id = d.get("id")?.as_str()?.to_string();
                let host = d.get("host")?.as_str()?.to_string();
                Some(SavedCastDevice {
                    id,
                    name: text(d.get("name")).unwrap_or_else(|| host.clone()),
                    model: text(d.get("model")).unwrap_or_default(),
                    host,
                })
            })
            .collect()
    }

    fn save(&self, mut list: Vec<SavedCastDevice>) {
        list.sort_by(|a, b| ops::locale_cmp(&a.name, &b.name));
        let v: Vec<Value> = list.iter().map(SavedCastDevice::to_json).collect();
        self.settings.set("cast_devices", &Value::Array(v).to_string());
    }

    fn device(&self, id: &str) -> Result<SavedCastDevice, CastError> {
        self.devices().into_iter().find(|d| d.id == id).ok_or(CastError::Status(404, "unknown TV".into()))
    }

    /// The address TVs load the dashboard from, and how we know it.
    pub fn resolve_base(&self, origin: Option<&RequestOrigin>) -> (String, &'static str) {
        let saved = self.settings.get("tv_base_url").unwrap_or_default().trim().to_string();
        if !saved.is_empty() {
            return (saved, "setting");
        }
        // Without a saved address, the one in the browser works only when it is a plain-HTTP LAN IP:
        // TVs do not resolve names like "nun-server" and do not trust the home CA behind HTTPS.
        if let Some(o) = origin.filter(|o| o.protocol == "http") {
            let hostname = strip_port(&o.host);
            if ops::is_ipv4(hostname) && !hostname.starts_with("127.") {
                return (format!("http://{}", o.host), "request");
            }
        }
        (String::new(), "none")
    }

    /// The address a TV opens for one of our pages (default: the TV dashboard). Any other dashboard page
    /// is opened in its TV presentation (`kiosk=1`: no sidebar, nothing to click around).
    pub fn page_url(&self, origin: Option<&RequestOrigin>, path: &str) -> Option<String> {
        let (base, _) = self.resolve_base(origin);
        if base.is_empty() {
            return None;
        }
        let mut query: Vec<String> = Vec::new();
        if path != TV_PAGE {
            query.push("kiosk=1".into());
        }
        // The TV's own language setting says nothing about the house's: pass ours along.
        if let Some(l) = self.settings.get("locale").filter(|l| l == "pt-BR" || l == "en") {
            query.push(format!("lang={l}"));
        }
        let q = if query.is_empty() { String::new() } else { format!("?{}", query.join("&")) };
        Some(format!("{base}{path}{q}"))
    }

    pub fn set_base_url(&self, input: &str) -> Result<String, CastError> {
        let raw = input.trim();
        if raw.is_empty() {
            self.settings.set("tv_base_url", "");
            return Ok(String::new());
        }
        // /^[a-z][a-z0-9+.-]*:\/\//i
        let has_scheme = raw.find("://").map_or(false, |e| {
            let b = raw.as_bytes();
            e > 0 && b[0].is_ascii_alphabetic() && b[1..e].iter().all(|c| c.is_ascii_alphanumeric() || b"+.-".contains(c))
        });
        let invalid = || CastError::bad("not a valid address (example: http://192.168.1.128:3001)");
        let text = if has_scheme { raw.to_string() } else { format!("http://{raw}") };
        let url = reqwest::Url::parse(&text).map_err(|_| invalid())?;
        if url.scheme() != "http" && url.scheme() != "https" {
            return Err(CastError::bad("the address must start with http:// or https://"));
        }
        let host = url.host_str().ok_or_else(invalid)?;
        let base = match url.port() {
            Some(p) => format!("{}://{host}:{p}", url.scheme()),
            None => format!("{}://{host}", url.scheme()),
        };
        self.settings.set("tv_base_url", &base);
        Ok(base)
    }

    /// /24 networks worth searching: where TVs were found before, then every LAN we know a device on.
    pub fn subnets(&self) -> Vec<String> {
        let mut out: Vec<String> = Vec::new();
        let mut add = |ip: &str| {
            if let Some(p) = ops::subnet_prefix(ip) {
                if !out.contains(&p) {
                    out.push(p);
                }
            }
        };
        for s in self.settings.get("cast_scan_subnets").unwrap_or_default().split(',') {
            add(s);
        }
        for d in self.devices() {
            add(&d.host);
        }
        for text in &self.device_addresses {
            for ip in ipv4s_in_text(text) {
                add(&ip);
            }
        }
        for a in &self.local_addresses {
            // 172.16/12 on the server itself is almost always a Docker bridge, not the house LAN.
            if !a.starts_with("172.") {
                add(a);
            }
        }
        out.truncate(4);
        out
    }

    pub async fn overview(&self, origin: Option<&RequestOrigin>) -> Value {
        let (base, source) = self.resolve_base(origin);
        let devices = futures_util::future::join_all(self.devices().into_iter().map(|d| {
            let status = self.ops.status(d.host.clone());
            async move {
                let mut v = d.to_json();
                match status.await {
                    Ok(s) => {
                        v["state"] = json!(s.state);
                        if let Some(app) = s.app {
                            v["app"] = json!(app);
                        }
                    }
                    Err(_) => v["state"] = json!("offline"),
                }
                v
            }
        }))
        .await;
        json!({
            "pageUrl": self.page_url(origin, TV_PAGE),
            "baseUrl": base,
            "baseUrlSource": source,
            "devices": devices,
            "subnets": self.subnets(),
        })
    }

    /// Searches the given /24 (or every known one) and remembers the TVs it finds. Returns how many it saw.
    pub async fn scan(&self, subnet: Option<&str>) -> Result<usize, CastError> {
        let prefixes = match subnet.filter(|s| !s.trim().is_empty()) {
            Some(s) => vec![ops::subnet_prefix(s).ok_or_else(|| CastError::bad("search a home network like 192.168.86.0/24"))?],
            None => {
                let p = self.subnets();
                if p.is_empty() {
                    return Err(CastError::bad("tell me which network the TVs are on (example: 192.168.86.0/24)"));
                }
                p
            }
        };
        if self.scanning.compare_exchange(false, true, Ordering::SeqCst, Ordering::SeqCst).is_err() {
            return Err(CastError::Status(409, "a search is already running".into()));
        }
        let found = {
            let _guard = ScanGuard(self.scanning);
            let mut found: Vec<FoundCast> = Vec::new();
            for p in &prefixes {
                found.extend(self.ops.scan(p.clone()).await?);
            }
            found
        };

        let screens: Vec<&FoundCast> = found.iter().filter(|f| f.has_display).collect();
        if !screens.is_empty() {
            let mut by_id: Vec<SavedCastDevice> = self.devices();
            // Same TV on a new address (DHCP) keeps its entry; the address is refreshed.
            for f in &screens {
                let entry = SavedCastDevice { id: f.id.clone(), name: f.name.clone(), host: f.host.clone(), model: f.model.clone() };
                match by_id.iter_mut().find(|d| d.id == f.id) {
                    Some(d) => *d = entry,
                    None => by_id.push(entry),
                }
            }
            self.save(by_id);
            let hit = prefixes.iter().filter(|p| screens.iter().any(|f| f.host.starts_with(&format!("{p}.")))).cloned();
            let remembered: Vec<String> = self
                .settings
                .get("cast_scan_subnets")
                .unwrap_or_default()
                .split(',')
                .map(|s| s.trim().to_string())
                .filter(|s| !s.is_empty())
                .collect();
            let mut keep: Vec<String> = Vec::new();
            for s in hit.chain(remembered) {
                if !keep.contains(&s) {
                    keep.push(s);
                }
            }
            keep.truncate(4);
            self.settings.set("cast_scan_subnets", &keep.join(","));
        }
        tracing::info!(?prefixes, found = found.len(), screens = screens.len(), "Cast: searched for TVs");
        Ok(screens.len())
    }

    pub async fn add_host(&self, host: &str) -> Result<SavedCastDevice, CastError> {
        let h = host.trim();
        if !ops::is_ipv4(h) {
            return Err(CastError::bad("enter the TV's IP address (example: 192.168.86.89)"));
        }
        let found =
            self.ops.probe(h.to_string()).await.ok_or_else(|| CastError::bad(&format!("nothing at {h} answered as a Chromecast / Cast TV")))?;
        if !found.has_display {
            return Err(CastError::bad(&format!("{} is a speaker — it has no screen", found.name)));
        }
        let saved = SavedCastDevice { id: found.id, name: found.name, host: found.host, model: found.model };
        let mut list: Vec<SavedCastDevice> = self.devices().into_iter().filter(|d| d.id != saved.id).collect();
        list.push(saved.clone());
        self.save(list);
        Ok(saved)
    }

    pub fn remove(&self, id: &str) -> Result<(), CastError> {
        self.device(id)?;
        self.save(self.devices().into_iter().filter(|d| d.id != id).collect());
        Ok(())
    }

    /// Puts one of our pages on a TV: `path` is a dashboard route ("/dashboard"); none = the TV dashboard.
    pub async fn show(&self, id: &str, origin: Option<&RequestOrigin>, replace: bool, path: &Value) -> Result<String, CastError> {
        let d = self.device(id)?;
        let path = castable_path(path).ok_or_else(|| CastError::bad("that is not a page of this dashboard"))?;
        let url = self.page_url(origin, &path).ok_or_else(|| CastError::bad("set the address the TVs should load NunSolar from first"))?;
        self.ops.show(d.host.clone(), url.clone(), replace).await?;
        tracing::info!(tv = %d.name, host = %d.host, url = %url, "Cast: page sent to TV");
        Ok(url)
    }

    pub async fn stop(&self, id: &str, force: bool) -> Result<bool, CastError> {
        let d = self.device(id)?;
        let stopped = self.ops.stop(d.host.clone(), force).await?;
        tracing::info!(tv = %d.name, host = %d.host, stopped, "Cast: stop");
        Ok(stopped)
    }
}

/// `host.replace(/:\d+$/, '')`
fn strip_port(host: &str) -> &str {
    match host.rfind(':') {
        Some(i) if i + 1 < host.len() && host[i + 1..].bytes().all(|c| c.is_ascii_digit()) => &host[..i],
        _ => host,
    }
}

/* ───────────────────────────── HTTP ───────────────────────────── */

fn origin(headers: &HeaderMap) -> Option<RequestOrigin> {
    let host = headers.get(header::HOST)?.to_str().ok()?.to_string();
    let forwarded = headers
        .get("x-forwarded-proto")
        .and_then(|v| v.to_str().ok())
        .and_then(|v| v.split(',').next())
        .map(str::trim)
        .filter(|v| !v.is_empty());
    // This server speaks plain HTTP itself; HTTPS only ever arrives through a proxy.
    Some(RequestOrigin { protocol: forwarded.unwrap_or("http").to_string(), host })
}

/// The JSON body, or Null when there is none.
fn body_json(body: &Bytes) -> Result<Value, Response> {
    if body.iter().all(|b| b.is_ascii_whitespace()) {
        return Ok(Value::Null);
    }
    serde_json::from_slice(body).map_err(|_| (StatusCode::BAD_REQUEST, Json(json!({"error": "Body is not valid JSON"}))).into_response())
}

/// `String(body?.field ?? '')`
fn field_text(body: &Value, field: &str) -> String {
    match body.get(field) {
        None | Some(Value::Null) => String::new(),
        Some(Value::String(s)) => s.clone(),
        Some(v) => v.to_string(),
    }
}

/// The directory of the database: the background photo lives in `<dir>/tv/`.
fn data_dir(app: &App) -> PathBuf {
    let db = &app.cfg.server.db_path;
    let abs = std::path::absolute(db).unwrap_or_else(|_| db.clone());
    abs.parent().map(PathBuf::from).unwrap_or_else(|| PathBuf::from("."))
}

/// What a request's CastService is made of (borrowed by it for the request).
struct Parts<'a> {
    settings: StoreSettings<'a>,
    module: Arc<CastModule>,
    ops: Arc<dyn CastOps>,
    addresses: Vec<String>,
}

impl<'a> Parts<'a> {
    fn of(app: &'a App) -> Self {
        Parts {
            settings: StoreSettings(&app.store),
            module: app.ext.get::<CastModule>(),
            // Demo: no search of the real network and nothing on a real TV.
            ops: if app.is_demo() { Arc::new(DemoOps) } else { Arc::new(RealOps) },
            // Cameras, printers… already configured by IP tell us which LAN the TVs are probably on.
            addresses: app.store.devices().unwrap_or_default().into_iter().map(|d| d.connection_info.to_string()).collect(),
        }
    }
    fn service(&self) -> CastService<'_> {
        CastService::new(&self.settings, self.ops.clone(), self.addresses.clone(), local_ipv4s(), &self.module.scanning)
    }
}

type Ext = Extension<Arc<App>>;

pub async fn api_overview(svc: &CastService<'_>, origin: Option<RequestOrigin>) -> Response {
    Json(svc.overview(origin.as_ref()).await).into_response()
}

pub async fn api_config(svc: &CastService<'_>, origin: Option<RequestOrigin>, body: Value) -> Response {
    match svc.set_base_url(&field_text(&body, "baseUrl")) {
        Ok(_) => api_overview(svc, origin).await,
        Err(e) => fail(e),
    }
}

pub async fn api_scan(svc: &CastService<'_>, origin: Option<RequestOrigin>, body: Value) -> Response {
    let subnet = body.get("subnet").filter(|v| !v.is_null()).map(|v| v.as_str().map(str::to_string).unwrap_or_else(|| v.to_string()));
    match svc.scan(subnet.as_deref()).await {
        Ok(found) => {
            let mut out = serde_json::Map::new();
            out.insert("found".into(), json!(found));
            if let Value::Object(m) = svc.overview(origin.as_ref()).await {
                out.extend(m);
            }
            Json(Value::Object(out)).into_response()
        }
        Err(e) => fail(e),
    }
}

pub async fn api_add(svc: &CastService<'_>, origin: Option<RequestOrigin>, body: Value) -> Response {
    match svc.add_host(&field_text(&body, "host")).await {
        Ok(_) => api_overview(svc, origin).await,
        Err(e) => fail(e),
    }
}

pub fn api_remove(svc: &CastService<'_>, id: &str) -> Response {
    match svc.remove(id) {
        Ok(()) => StatusCode::NO_CONTENT.into_response(),
        Err(e) => fail(e),
    }
}

pub async fn api_show(svc: &CastService<'_>, id: &str, origin: Option<RequestOrigin>, body: Value) -> Response {
    let replace = body.get("replace") == Some(&Value::Bool(true));
    let path = body.get("path").cloned().unwrap_or(Value::Null);
    match svc.show(id, origin.as_ref(), replace, &path).await {
        Ok(url) => Json(json!({"url": url})).into_response(),
        Err(e) => fail(e),
    }
}

pub async fn api_stop(svc: &CastService<'_>, id: &str, body: Value) -> Response {
    match svc.stop(id, body.get("force") == Some(&Value::Bool(true))).await {
        Ok(stopped) => Json(json!({"stopped": stopped})).into_response(),
        Err(e) => fail(e),
    }
}

// Its own replies, so changing the photo never waits for every TV to report what it is doing.
fn background_current(bg: &TvBackground) -> Response {
    let url = bg.info().map(|i| format!("/tv/background?v={}", i.version));
    Json(json!({"background": url})).into_response()
}

pub fn api_background_put(bg: &TvBackground, headers: &HeaderMap, body: &[u8], too_large: bool) -> Response {
    let ctype = headers
        .get(header::CONTENT_TYPE)
        .and_then(|v| v.to_str().ok())
        .map(|v| v.split(';').next().unwrap_or("").trim().to_ascii_lowercase())
        .unwrap_or_default();
    let is_image = matches!(ctype.as_str(), "image/jpeg" | "image/png" | "image/webp");
    if is_image && too_large {
        return (StatusCode::PAYLOAD_TOO_LARGE, Json(json!({"error": "Request body is too large"}))).into_response();
    }
    if !is_image && !ctype.is_empty() && ctype != "application/json" && ctype != "text/plain" {
        return (StatusCode::UNSUPPORTED_MEDIA_TYPE, Json(json!({"error": format!("Unsupported Media Type: {ctype}")}))).into_response();
    }
    if !is_image || body.is_empty() {
        return (StatusCode::BAD_REQUEST, Json(json!({"error": "send the photo as the request body (JPEG, PNG or WebP)"}))).into_response();
    }
    match bg.save(body) {
        Ok(_) => background_current(bg),
        Err(e) => (StatusCode::BAD_REQUEST, Json(json!({"error": e}))).into_response(),
    }
}

pub fn tv_background(bg: &TvBackground, method: &Method, headers: &HeaderMap, v: Option<&str>) -> Response {
    let Some(info) = bg.info() else {
        return (StatusCode::NOT_FOUND, Json(json!({"error": "no background photo"}))).into_response();
    };
    let etag = format!("\"{}\"", info.version);
    // The page asks for the photo by version, and that address never changes its content.
    let cache = if v == Some(info.version.as_str()) { "public, max-age=31536000, immutable" } else { "no-cache" };
    let mut h = HeaderMap::new();
    h.insert(header::CONTENT_TYPE, HeaderValue::from_static(info.content_type));
    h.insert(header::ETAG, HeaderValue::from_str(&etag).expect("etag"));
    h.insert(header::CACHE_CONTROL, HeaderValue::from_static(cache));
    if headers.get(header::IF_NONE_MATCH).and_then(|x| x.to_str().ok()) == Some(etag.as_str()) {
        return (StatusCode::NOT_MODIFIED, h).into_response();
    }
    if method == Method::HEAD {
        return (StatusCode::OK, h).into_response();
    }
    match std::fs::read(&info.file) {
        Ok(bytes) => (StatusCode::OK, h, bytes).into_response(),
        Err(_) => (StatusCode::NOT_FOUND, Json(json!({"error": "no background photo"}))).into_response(),
    }
}

macro_rules! json_body {
    ($body:expr) => {
        match body_json(&$body) {
            Ok(b) => b,
            Err(r) => return r,
        }
    };
}

async fn h_overview(Extension(app): Ext, headers: HeaderMap) -> Response {
    let p = Parts::of(&app);
    api_overview(&p.service(), origin(&headers)).await
}

async fn h_config(Extension(app): Ext, headers: HeaderMap, body: Bytes) -> Response {
    let body = json_body!(body);
    let p = Parts::of(&app);
    api_config(&p.service(), origin(&headers), body).await
}

async fn h_scan(Extension(app): Ext, headers: HeaderMap, body: Bytes) -> Response {
    let body = json_body!(body);
    let p = Parts::of(&app);
    api_scan(&p.service(), origin(&headers), body).await
}

async fn h_add(Extension(app): Ext, headers: HeaderMap, body: Bytes) -> Response {
    let body = json_body!(body);
    let p = Parts::of(&app);
    api_add(&p.service(), origin(&headers), body).await
}

async fn h_remove(Extension(app): Ext, Path(id): Path<String>) -> Response {
    let p = Parts::of(&app);
    api_remove(&p.service(), &id)
}

async fn h_show(Extension(app): Ext, Path(id): Path<String>, headers: HeaderMap, body: Bytes) -> Response {
    let body = json_body!(body);
    let p = Parts::of(&app);
    api_show(&p.service(), &id, origin(&headers), body).await
}

async fn h_stop(Extension(app): Ext, Path(id): Path<String>, body: Bytes) -> Response {
    let body = json_body!(body);
    let p = Parts::of(&app);
    api_stop(&p.service(), &id, body).await
}

async fn h_background_get(Extension(app): Ext) -> Response {
    background_current(&TvBackground::new(&data_dir(&app)))
}

async fn h_background_put(Extension(app): Ext, headers: HeaderMap, body: Body) -> Response {
    // The photo arrives as the raw request body, read whole into memory (it is small).
    let (bytes, too_large) = match axum::body::to_bytes(body, MAX_BACKGROUND_BYTES).await {
        Ok(b) => (b, false),
        Err(_) => (Bytes::new(), true),
    };
    api_background_put(&TvBackground::new(&data_dir(&app)), &headers, &bytes, too_large)
}

async fn h_background_delete(Extension(app): Ext) -> Response {
    let bg = TvBackground::new(&data_dir(&app));
    bg.remove();
    background_current(&bg)
}

#[derive(serde::Deserialize)]
struct VersionQuery {
    v: Option<String>,
}

async fn h_tv_background(Extension(app): Ext, method: Method, headers: HeaderMap, Query(q): Query<VersionQuery>) -> Response {
    tv_background(&TvBackground::new(&data_dir(&app)), &method, &headers, q.v.as_deref())
}

/// Liveness socket for the TV dashboard (`/ws`, outside /api): `{"type":"hello"}` on connect, a
/// `{"type":"ping","t":<ms>}` every 15 s, incoming messages ignored, open until the client leaves.
async fn h_ws(ws: axum::extract::ws::WebSocketUpgrade) -> Response {
    use axum::extract::ws::Message;
    use futures_util::{SinkExt, StreamExt};
    ws.on_upgrade(|socket| async move {
        let (mut tx, mut rx) = socket.split();
        if tx.send(Message::Text(json!({"type": "hello"}).to_string().into())).await.is_err() {
            return;
        }
        let mut tick = tokio::time::interval(std::time::Duration::from_secs(15));
        tick.tick().await;
        loop {
            tokio::select! {
                _ = tick.tick() => {
                    let ping = json!({"type": "ping", "t": nunsolar_core::now_ms()}).to_string();
                    if tx.send(Message::Text(ping.into())).await.is_err() {
                        return;
                    }
                }
                msg = rx.next() => match msg {
                    None | Some(Err(_)) | Some(Ok(Message::Close(_))) => return,
                    Some(Ok(_)) => {}
                },
            }
        }
    })
}

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
        .route("/api/cast", get(h_overview))
        .route("/api/cast/config", put(h_config))
        .route("/api/cast/scan", post(h_scan))
        .route("/api/cast/devices", post(h_add))
        .route("/api/cast/devices/{id}", axum::routing::delete(h_remove))
        .route("/api/cast/devices/{id}/show", post(h_show))
        .route("/api/cast/devices/{id}/stop", post(h_stop))
        .route("/api/cast/background", get(h_background_get).put(h_background_put).delete(h_background_delete))
        .route("/tv/background", get(h_tv_background))
        .route("/ws", get(h_ws))
}

#[cfg(test)]
mod tests;

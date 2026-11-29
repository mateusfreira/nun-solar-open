//! Settings extras: /api/telegram/status, /api/telegram/send, Nest OAuth (/api/nest/*).
//! Handlers take `Extension<Arc<App>>` (the instance the request belongs to),
//! like crate::routes. Module-owned tables: `app.store.with_conn(...)`;
//! module-owned state: `app.ext.get::<MyState>()`.
//!
//! Telegram:
//!   GET  /api/telegram/status  bot state, allowed chats / users, the last chats that wrote to the bot
//!   POST /api/telegram/send    JSON { text?, imageBase64?, cameraDeviceId?, chatId? }
//!                              → { ok, chatId, photo, camera?, text? }
//! NunSolar Open has no inbound long-polling bot: `bot.running` and `bot.conflict`
//! are always false; `recentChats` comes from the `telegram_recent_chats` setting.
//!
//! Nest (Google Device Access):
//!   GET  /api/nest/oauth/url       → { url }  (consent page)
//!   GET  /api/nest/oauth/callback  ← Google redirect (localhost only)
//!   POST /api/nest/oauth/exchange  { url } or { code } → { success: true }
//!   GET  /api/nest/status          → { configured, connected, pubsubConfigured, deviceCount?, error? }

use std::collections::BTreeMap;
use std::future::Future;
use std::sync::{Arc, Mutex};

use axum::body::Bytes;
use axum::extract::{DefaultBodyLimit, Query};
use axum::http::{header, HeaderMap, StatusCode};
use axum::response::{Html, IntoResponse, Response};
use axum::routing::{get, post};
use axum::{Extension, Json, Router};
use base64::Engine;
use nunsolar_core::{event_type, now_ms, Device, EventLog};
use serde::Deserialize;
use serde_json::{json, Map, Value};

use crate::app::App;

type Ext = Extension<Arc<App>>;
type Settings = BTreeMap<String, String>;

/// A 10 MB image as base64 is ~13.4 MB.
const BODY_LIMIT: usize = 15 * 1024 * 1024;

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
        .route("/api/telegram/status", get(telegram_status))
        .route("/api/telegram/send", post(telegram_send))
        .route("/api/nest/oauth/url", get(nest_oauth_url))
        .route("/api/nest/oauth/callback", get(nest_oauth_callback))
        .route("/api/nest/oauth/exchange", post(nest_oauth_exchange))
        .route("/api/nest/status", get(nest_status))
        .layer(DefaultBodyLimit::max(BODY_LIMIT))
}

/// `{ error }` with a status code, like the rest of the API.
#[derive(Debug, PartialEq)]
pub struct ApiErr(pub u16, pub String);

impl ApiErr {
    fn new(status: u16, msg: impl Into<String>) -> Self {
        ApiErr(status, msg.into())
    }
}

impl IntoResponse for ApiErr {
    fn into_response(self) -> Response {
        (StatusCode::from_u16(self.0).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), Json(json!({"error": self.1}))).into_response()
    }
}

impl From<anyhow::Error> for ApiErr {
    fn from(e: anyhow::Error) -> Self {
        tracing::error!("request failed: {e:#}");
        ApiErr(500, "Internal server error".into())
    }
}

/// Error text from reqwest without the URL (Telegram URLs carry the bot token).
fn net_err(e: reqwest::Error) -> String {
    let e = e.without_url();
    if e.is_timeout() {
        "timeout".into()
    } else {
        e.to_string()
    }
}

fn non_empty(s: &Settings, k: &str) -> Option<String> {
    s.get(k).map(|v| v.trim()).filter(|v| !v.is_empty()).map(str::to_string)
}

// ── Telegram: settings ──────────────────────────────────────────────────

const TG_TOKEN: &str = "telegram_bot_token";
const TG_CHAT: &str = "telegram_chat_id";
const TG_ALLOWED: &str = "telegram_allowed_chat_ids";
const TG_ALLOWED_USERS: &str = "telegram_allowed_user_ids";
const TG_ENABLED: &str = "telegram_bot_enabled";
const TG_RECENT: &str = "telegram_recent_chats";

/// Numeric chat / user ids from a free-form list ("1, -100 2;x" → ["1","-100","2"]), deduplicated.
pub fn parse_chat_ids(v: Option<&str>) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    for part in v.unwrap_or("").split(|c: char| c.is_whitespace() || c == ',' || c == ';') {
        let digits = part.strip_prefix('-').unwrap_or(part);
        if !digits.is_empty() && digits.chars().all(|c| c.is_ascii_digit()) && !out.iter().any(|o| o == part) {
            out.push(part.to_string());
        }
    }
    out
}

/// Chats the bot answers: only those listed (deny by default).
pub fn allowed_chat_ids(s: &Settings) -> Vec<String> {
    parse_chat_ids(s.get(TG_ALLOWED).map(String::as_str))
}

pub fn allowed_user_ids(s: &Settings) -> Vec<String> {
    parse_chat_ids(s.get(TG_ALLOWED_USERS).map(String::as_str))
}

/// Default destination: telegram_chat_id, else the first allowed chat.
pub fn default_chat_id(s: &Settings) -> Option<String> {
    parse_chat_ids(s.get(TG_CHAT).map(String::as_str)).into_iter().next().or_else(|| allowed_chat_ids(s).into_iter().next())
}

/// Bot on/off: on whenever a token exists, unless switched off.
pub fn bot_enabled(s: &Settings) -> bool {
    non_empty(s, TG_TOKEN).is_some()
        && !matches!(s.get(TG_ENABLED).map(|v| v.trim().to_lowercase()).as_deref(), Some("0" | "false" | "off" | "no"))
}

pub fn read_recent_chats(s: &Settings) -> Vec<Value> {
    match s.get(TG_RECENT).map(|v| serde_json::from_str::<Value>(v)) {
        Some(Ok(Value::Array(a))) => a.into_iter().filter(|c| c.get("id").map_or(false, Value::is_string)).collect(),
        _ => vec![],
    }
}

pub fn telegram_status_body(s: &Settings) -> Value {
    json!({
        "configured": non_empty(s, TG_TOKEN).is_some(),
        "defaultChatId": default_chat_id(s),
        "allowedChatIds": allowed_chat_ids(s),
        "allowedUserIds": allowed_user_ids(s),
        "bot": { "enabled": bot_enabled(s), "running": false, "conflict": false },
        "recentChats": read_recent_chats(s),
    })
}

async fn telegram_status(Extension(app): Ext) -> Result<Json<Value>, ApiErr> {
    Ok(Json(telegram_status_body(&app.store.settings()?)))
}

// ── Telegram: send ──────────────────────────────────────────────────────

pub const MAX_IMAGE_BYTES: usize = 10 * 1024 * 1024;
pub const TEXT_MAX: usize = 4096;
pub const CAPTION_MAX: usize = 1024;
const SNAPSHOT_TYPES: &[&str] = &["intelbras_camera", "onvif_camera", "bambu_printer"];

#[derive(Debug, Default, PartialEq)]
pub struct SendFields {
    pub text: Option<String>,
    pub chat_id: Option<String>,
    pub camera_device_id: Option<String>,
    pub image: Option<Vec<u8>>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Photo {
    pub bytes: Vec<u8>,
    pub media_type: &'static str,
}

/// "data:image/png;base64,AAAA" or bare base64 → bytes (empty when not valid base64).
pub fn decode_base64_image(v: &str) -> Vec<u8> {
    let payload = v
        .strip_prefix("data:")
        .and_then(|rest| rest.find(";base64,").map(|i| (&rest[..i], &rest[i + 8..])))
        .filter(|(mime, _)| !mime.is_empty() && mime.chars().all(|c| c.is_alphanumeric() || "_/+.-".contains(c)))
        .map_or(v, |(_, data)| data);
    let cleaned: String = payload
        .chars()
        .filter(|c| !c.is_whitespace())
        .map(|c| match c {
            '-' => '+',
            '_' => '/',
            c => c,
        })
        .collect();
    let engine = base64::engine::GeneralPurpose::new(
        &base64::alphabet::STANDARD,
        base64::engine::GeneralPurposeConfig::new()
            .with_decode_padding_mode(base64::engine::DecodePaddingMode::Indifferent)
            .with_decode_allow_trailing_bits(true),
    );
    engine.decode(cleaned).unwrap_or_default()
}

/// Image type from the first bytes: only JPEG, PNG and WebP are accepted.
pub fn sniff_image_type(b: &[u8]) -> Option<&'static str> {
    if b.starts_with(&[0xff, 0xd8, 0xff]) {
        Some("image/jpeg")
    } else if b.starts_with(&[0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]) {
        Some("image/png")
    } else if b.len() >= 12 && &b[0..4] == b"RIFF" && &b[8..12] == b"WEBP" {
        Some("image/webp")
    } else {
        None
    }
}

fn trimmed(v: Option<&Value>) -> Option<String> {
    v.and_then(Value::as_str).map(str::trim).filter(|s| !s.is_empty()).map(str::to_string)
}

/// Request validation (the route's part): JSON body → fields, or a 400.
pub fn parse_send_body(b: &Value) -> Result<SendFields, ApiErr> {
    let empty = Map::new();
    let o = b.as_object().unwrap_or(&empty);
    if let Some(img) = o.get("imageBase64") {
        if !img.is_string() {
            return Err(ApiErr::new(400, "imageBase64 must be a string"));
        }
    }
    let image = trimmed(o.get("imageBase64")).map(|s| decode_base64_image(&s));
    let f = SendFields { text: trimmed(o.get("text")), chat_id: trimmed(o.get("chatId")), camera_device_id: trimmed(o.get("cameraDeviceId")), image };
    if let Some(img) = &f.image {
        if img.is_empty() {
            return Err(ApiErr::new(400, "image is empty or not valid base64"));
        }
        if img.len() > MAX_IMAGE_BYTES {
            return Err(ApiErr::new(400, "image is larger than 10 MB"));
        }
    }
    if f.text.is_none() && f.image.is_none() && f.camera_device_id.is_none() {
        return Err(ApiErr::new(400, "nothing to send: give text, an image or a camera"));
    }
    if f.text.as_ref().map_or(false, |t| t.chars().count() > TEXT_MAX) {
        return Err(ApiErr::new(400, format!("text is longer than {TEXT_MAX} characters")));
    }
    Ok(f)
}

fn clip(s: &str, max: usize) -> String {
    if s.chars().count() > max {
        s.chars().take(max - 1).chain(std::iter::once('…')).collect()
    } else {
        s.to_string()
    }
}

/// Minimal Telegram Bot API client. Errors carry the method and Telegram's
/// description, never the token.
pub struct TelegramApi<'a> {
    pub http: &'a reqwest::Client,
    pub base: String,
    pub token: String,
}

impl TelegramApi<'_> {
    async fn finish(method: &str, res: Result<reqwest::Response, reqwest::Error>) -> Result<(), String> {
        let res = res.map_err(|e| format!("Telegram {method}: {}", net_err(e)))?;
        let status = res.status();
        let data: Value = res.json().await.unwrap_or(Value::Null);
        if !status.is_success() || data.get("ok") != Some(&Value::Bool(true)) {
            let why = data
                .get("description")
                .and_then(Value::as_str)
                .map(str::to_string)
                .unwrap_or_else(|| status.canonical_reason().unwrap_or("").to_string());
            return Err(format!("Telegram {method} {}: {why}", status.as_u16()));
        }
        Ok(())
    }

    fn url(&self, method: &str) -> String {
        format!("{}/bot{}/{method}", self.base.trim_end_matches('/'), self.token)
    }

    pub async fn send_message(&self, chat_id: &str, text: &str) -> Result<(), String> {
        let res = self.http.post(self.url("sendMessage")).json(&json!({"chat_id": chat_id, "text": clip(text, TEXT_MAX)})).send().await;
        Self::finish("sendMessage", res).await
    }

    pub async fn send_photo(&self, chat_id: &str, photo: &Photo, caption: &str) -> Result<(), String> {
        let (ctype, body) = photo_form(chat_id, photo, caption);
        let res = self
            .http
            .post(self.url("sendPhoto"))
            .header(header::CONTENT_TYPE, ctype)
            .timeout(std::time::Duration::from_secs(60))
            .body(body)
            .send()
            .await;
        Self::finish("sendPhoto", res).await
    }
}

/// multipart/form-data body for sendPhoto: chat_id, caption?, photo (file).
pub fn photo_form(chat_id: &str, photo: &Photo, caption: &str) -> (String, Vec<u8>) {
    let boundary = format!("nunsolar-{}", uuid::Uuid::new_v4().simple());
    let mut body = Vec::with_capacity(photo.bytes.len() + 512);
    let mut field = |name: &str, value: &str| {
        body.extend_from_slice(format!("--{boundary}\r\nContent-Disposition: form-data; name=\"{name}\"\r\n\r\n{value}\r\n").as_bytes());
    };
    field("chat_id", chat_id);
    if !caption.is_empty() {
        field("caption", &clip(caption, CAPTION_MAX));
    }
    let ext = match photo.media_type {
        "image/png" => "png",
        "image/webp" => "webp",
        _ => "jpg",
    };
    body.extend_from_slice(
        format!(
            "--{boundary}\r\nContent-Disposition: form-data; name=\"photo\"; filename=\"photo.{ext}\"\r\nContent-Type: {}\r\n\r\n",
            photo.media_type
        )
        .as_bytes(),
    );
    body.extend_from_slice(&photo.bytes);
    body.extend_from_slice(format!("\r\n--{boundary}--\r\n").as_bytes());
    (format!("multipart/form-data; boundary={boundary}"), body)
}

/// Everything the sender needs besides the request; a seam for tests.
pub struct SendCtx<'a, D, SnapFn, Audit> {
    pub settings: &'a Settings,
    pub device: D,
    pub snapshot: SnapFn,
    pub audit: Audit,
    pub http: &'a reqwest::Client,
    pub api_base: String,
    /// Demo instance: validate everything, send nothing.
    pub dry_run: bool,
}

/// The sender: picks the chat, builds the photo (upload or camera), sends, audits.
pub async fn send_telegram_request<D, SnapFn, Fut, Audit>(ctx: SendCtx<'_, D, SnapFn, Audit>, req: SendFields) -> Result<Value, ApiErr>
where
    D: Fn(&str) -> Option<Device>,
    SnapFn: FnOnce(Device) -> Fut,
    Fut: Future<Output = Result<Photo, String>>,
    Audit: Fn(bool, String, Value),
{
    let s = ctx.settings;
    let token = non_empty(s, TG_TOKEN).ok_or_else(|| ApiErr::new(400, "Telegram bot token not configured"))?;
    let chat_id = req
        .chat_id
        .clone()
        .or_else(|| default_chat_id(s))
        .ok_or_else(|| ApiErr::new(400, "No Telegram chat configured — set telegram_chat_id"))?;
    if req.chat_id.is_some() {
        // Sending: the alert chat (telegram_chat_id) or an explicitly allowed chat.
        let alert_chats = parse_chat_ids(s.get(TG_CHAT).map(String::as_str));
        if !allowed_chat_ids(s).contains(&chat_id) && !alert_chats.contains(&chat_id) {
            return Err(ApiErr::new(400, format!("chat {chat_id} is not one of the allowed chats")));
        }
    }

    let text = req.text.as_deref().unwrap_or("").trim().to_string();
    let mut camera: Option<Value> = None;
    let mut camera_name = String::new();
    let photo = if let Some(bytes) = req.image {
        if bytes.len() > MAX_IMAGE_BYTES {
            return Err(ApiErr::new(400, "image is larger than 10 MB"));
        }
        let media_type = sniff_image_type(&bytes).ok_or_else(|| ApiErr::new(400, "image must be JPEG, PNG or WebP"))?;
        Some(Photo { bytes, media_type })
    } else if let Some(id) = req.camera_device_id.as_deref() {
        let device = (ctx.device)(id)
            .filter(|d| SNAPSHOT_TYPES.contains(&d.kind.as_str()))
            .ok_or_else(|| ApiErr::new(400, format!("no camera {id}")))?;
        camera = Some(json!({"id": device.id, "name": device.name, "type": device.kind}));
        camera_name = device.name.clone();
        let (dev_id, dev_name) = (device.id.clone(), device.name.clone());
        match (ctx.snapshot)(device).await {
            Ok(p) => Some(p),
            Err(e) => {
                (ctx.audit)(
                    false,
                    format!("Telegram photo failed: {dev_name} — {e}"),
                    json!({"source": "dashboard", "channel": "telegram", "chatId": chat_id, "cameraDeviceId": dev_id, "userId": null}),
                );
                return Err(ApiErr::new(502, format!("camera snapshot failed: {e}")));
            }
        }
    } else {
        None
    };
    if text.is_empty() && photo.is_none() {
        return Err(ApiErr::new(400, "nothing to send: give text, an image or a camera"));
    }

    let mut meta = json!({"source": "dashboard", "channel": "telegram", "chatId": chat_id, "userId": null});
    if let Some(c) = &camera {
        meta["cameraDeviceId"] = c["id"].clone();
    }
    if photo.is_some() {
        meta["photo"] = json!(true);
    }
    if !text.is_empty() {
        meta["text"] = json!(text.chars().take(200).collect::<String>());
    }

    if ctx.dry_run {
        tracing::info!("demo: Telegram {} not sent", if photo.is_some() { "photo" } else { "message" });
    } else {
        let api = TelegramApi { http: ctx.http, base: ctx.api_base, token };
        let sent = match &photo {
            Some(p) => api.send_photo(&chat_id, p, if text.is_empty() { &camera_name } else { &text }).await,
            None => api.send_message(&chat_id, &text).await,
        };
        if let Err(msg) = sent {
            (ctx.audit)(false, format!("Telegram message failed — {msg}"), meta);
            return Err(ApiErr::new(502, msg));
        }
    }
    let what = if photo.is_some() { "photo" } else { "message" };
    let cam = if camera.is_some() { format!(" ({camera_name})") } else { String::new() };
    (ctx.audit)(true, format!("Telegram {what} sent{cam}"), meta);

    let mut out = json!({"ok": true, "chatId": chat_id, "photo": photo.is_some()});
    if let Some(c) = camera {
        out["camera"] = c;
    }
    if !text.is_empty() {
        out["text"] = json!(text);
    }
    Ok(out)
}

/// A camera's current picture. NunSolar Open has no camera snapshot support yet
/// (crate::routes_cameras is still a stub), so `cameraDeviceId` answers 502 with this reason.
async fn camera_snapshot(_app: Arc<App>, _device: Device) -> Result<Photo, String> {
    Err("camera snapshots are not supported by this server yet".into())
}

fn telegram_api_base() -> String {
    std::env::var("TELEGRAM_API_BASE").ok().filter(|b| !b.is_empty()).unwrap_or_else(|| "https://api.telegram.org".into())
}

async fn telegram_send(Extension(app): Ext, headers: HeaderMap, body: Bytes) -> Result<Json<Value>, ApiErr> {
    let ct = headers.get(header::CONTENT_TYPE).and_then(|v| v.to_str().ok()).unwrap_or("");
    if ct.starts_with("multipart/form-data") {
        return Err(ApiErr::new(400, "multipart uploads are not supported: send JSON with imageBase64"));
    }
    let json: Value = if body.iter().all(u8::is_ascii_whitespace) {
        json!({})
    } else {
        serde_json::from_slice(&body).map_err(|_| ApiErr::new(400, "invalid JSON body"))?
    };
    let mut fields = parse_send_body(&json)?;
    if fields.image.is_some() {
        fields.camera_device_id = None;
    }
    let settings = app.store.settings()?;
    let http = http_client(&app);
    let ctx = SendCtx {
        settings: &settings,
        device: |id: &str| app.store.device(id).ok().flatten(),
        snapshot: |d: Device| camera_snapshot(app.clone(), d),
        audit: |ok: bool, msg: String, meta: Value| {
            let mut e = EventLog::new(if ok { event_type::ACTION_EXECUTED } else { event_type::ACTION_FAILED }, msg, now_ms());
            e.metadata = Some(meta);
            app.emit_event(e);
        },
        http: &http,
        api_base: telegram_api_base(),
        dry_run: app.is_demo(),
    };
    let out = send_telegram_request(ctx, fields).await;
    if let Err(ApiErr(s, m)) = &out {
        if *s >= 500 {
            tracing::warn!("Telegram send failed: {m}");
        }
    }
    out.map(Json)
}

// ── Nest OAuth ───────────────────────────────────────────────────────────

const NEST_TOKEN_URL: &str = "https://oauth2.googleapis.com/token";
const NEST_SDM_BASE: &str = "https://smartdevicemanagement.googleapis.com/v1";
const NEST_SCOPES: &str = "https://www.googleapis.com/auth/sdm.service https://www.googleapis.com/auth/pubsub";
const CAMERA_SDM_TYPES: &[&str] = &["sdm.devices.types.CAMERA", "sdm.devices.types.DOORBELL", "sdm.devices.types.DISPLAY"];

/// Nest settings (Settings page keys; NEST_* environment variables as fallback).
#[derive(Debug, Clone, Default, PartialEq)]
pub struct NestCfg {
    pub client_id: String,
    pub client_secret: String,
    /// Device Access Console project id (not the GCP project id).
    pub project_id: String,
    pub gcp_project_id: String,
    pub pubsub_topic: String,
    pub refresh_token: String,
}

impl NestCfg {
    pub fn from_settings(s: &Settings, env: impl Fn(&str) -> Option<String>) -> Self {
        let get = |key: &str, var: &str| non_empty(s, key).or_else(|| env(var).filter(|v| !v.is_empty())).unwrap_or_default();
        NestCfg {
            client_id: get("nest_client_id", "NEST_CLIENT_ID"),
            client_secret: get("nest_client_secret", "NEST_CLIENT_SECRET"),
            project_id: get("nest_project_id", "NEST_PROJECT_ID"),
            gcp_project_id: get("nest_gcp_project_id", "NEST_GCP_PROJECT_ID"),
            pubsub_topic: get("nest_pubsub_topic", "NEST_PUBSUB_TOPIC"),
            refresh_token: get("nest_refresh_token", "NEST_REFRESH_TOKEN"),
        }
    }

    pub fn oauth_configured(&self) -> bool {
        !self.client_id.is_empty() && !self.client_secret.is_empty() && !self.project_id.is_empty()
    }

    pub fn pubsub_configured(&self) -> bool {
        !self.gcp_project_id.is_empty() && !self.pubsub_topic.is_empty()
    }
}

/// Google endpoints (overridable in tests).
#[derive(Debug, Clone)]
pub struct NestEndpoints {
    pub token_url: String,
    pub sdm_base: String,
}

impl Default for NestEndpoints {
    fn default() -> Self {
        NestEndpoints { token_url: NEST_TOKEN_URL.into(), sdm_base: NEST_SDM_BASE.into() }
    }
}

/// Google only allows plain-http redirects on localhost; from another machine
/// the user pastes the redirected URL into /api/nest/oauth/exchange instead.
pub fn nest_redirect_uri(port: u16) -> String {
    format!("http://localhost:{port}/api/nest/oauth/callback")
}

/// Google partner-connections consent URL.
pub fn nest_auth_url(cfg: &NestCfg, redirect_uri: &str) -> String {
    let base = format!("https://nestservices.google.com/partnerconnections/{}/auth", cfg.project_id);
    let params = [
        ("redirect_uri", redirect_uri),
        ("access_type", "offline"),
        ("prompt", "consent"),
        ("client_id", cfg.client_id.as_str()),
        ("response_type", "code"),
        ("scope", NEST_SCOPES),
    ];
    match reqwest::Url::parse_with_params(&base, &params) {
        Ok(u) => u.to_string(),
        Err(_) => base,
    }
}

/// The authorization code from `{ code }` or a pasted redirect `{ url }`.
pub fn extract_oauth_code(body: &Value) -> Result<String, ApiErr> {
    if let Some(code) = body.get("code").and_then(Value::as_str).filter(|c| !c.is_empty()) {
        return Ok(code.to_string());
    }
    let mut code = None;
    if let Some(url) = body.get("url").and_then(Value::as_str).filter(|u| !u.is_empty()) {
        let u = reqwest::Url::parse(url.trim()).map_err(|_| ApiErr::new(400, "Invalid URL"))?;
        code = u.query_pairs().find(|(k, _)| k == "code").map(|(_, v)| v.into_owned());
    }
    code.filter(|c| !c.is_empty()).ok_or_else(|| ApiErr::new(400, "No authorization code found in the pasted URL"))
}

#[derive(Debug, Clone, PartialEq)]
pub struct OAuthTokens {
    pub access_token: String,
    pub refresh_token: Option<String>,
    pub expires_at: i64,
}

async fn token_request(http: &reqwest::Client, url: &str, params: &[(&str, &str)]) -> Result<OAuthTokens, String> {
    let res = http.post(url).form(params).send().await.map_err(|e| format!("OAuth token request failed: {}", net_err(e)))?;
    let status = res.status();
    let body: Value = res.json().await.unwrap_or_else(|_| json!({}));
    if !status.is_success() {
        let s = |k: &str| body.get(k).and_then(Value::as_str).unwrap_or("").to_string();
        return Err(format!("OAuth token request failed ({}): {} {}", status.as_u16(), s("error"), s("error_description")).trim().to_string());
    }
    let expires_in = body.get("expires_in").and_then(Value::as_f64).unwrap_or(3600.0);
    Ok(OAuthTokens {
        access_token: body.get("access_token").and_then(Value::as_str).unwrap_or("").to_string(),
        refresh_token: body.get("refresh_token").and_then(Value::as_str).map(str::to_string),
        expires_at: now_ms() + (expires_in * 1000.0) as i64,
    })
}

pub async fn nest_exchange_code(
    http: &reqwest::Client,
    ep: &NestEndpoints,
    cfg: &NestCfg,
    code: &str,
    redirect_uri: &str,
) -> Result<OAuthTokens, String> {
    token_request(
        http,
        &ep.token_url,
        &[
            ("client_id", &cfg.client_id),
            ("client_secret", &cfg.client_secret),
            ("code", code),
            ("grant_type", "authorization_code"),
            ("redirect_uri", redirect_uri),
        ],
    )
    .await
}

pub async fn nest_refresh(http: &reqwest::Client, ep: &NestEndpoints, cfg: &NestCfg) -> Result<OAuthTokens, String> {
    let t = token_request(
        http,
        &ep.token_url,
        &[
            ("client_id", &cfg.client_id),
            ("client_secret", &cfg.client_secret),
            ("refresh_token", &cfg.refresh_token),
            ("grant_type", "refresh_token"),
        ],
    )
    .await?;
    // Google usually omits refresh_token on refresh: keep the current one.
    Ok(OAuthTokens { refresh_token: t.refresh_token.or_else(|| Some(cfg.refresh_token.clone())), ..t })
}

pub async fn nest_list_devices(http: &reqwest::Client, ep: &NestEndpoints, project_id: &str, access_token: &str) -> Result<Vec<Value>, String> {
    let url = format!("{}/enterprises/{project_id}/devices", ep.sdm_base.trim_end_matches('/'));
    let res = http.get(url).bearer_auth(access_token).send().await.map_err(|e| format!("SDM request failed: {}", net_err(e)))?;
    let status = res.status();
    let body: Value = res.json().await.unwrap_or_else(|_| json!({}));
    if !status.is_success() {
        let msg = body
            .pointer("/error/message")
            .and_then(Value::as_str)
            .map(str::to_string)
            .unwrap_or_else(|| status.canonical_reason().unwrap_or("").to_string());
        return Err(format!("SDM request failed ({}): {msg}", status.as_u16()));
    }
    Ok(body.get("devices").and_then(Value::as_array).cloned().unwrap_or_default())
}

/// Cached access token, keyed by the refresh token it came from.
#[derive(Default)]
struct NestState {
    token: Mutex<Option<(String, OAuthTokens)>>,
}

/// A valid access token: cached, or refreshed when within 5 min of expiry.
/// Also returns the new refresh token when Google rotated it.
async fn nest_access_token(state: &NestState, http: &reqwest::Client, ep: &NestEndpoints, cfg: &NestCfg) -> Result<(String, Option<String>), String> {
    if let Some((rt, t)) = state.token.lock().unwrap().as_ref() {
        if *rt == cfg.refresh_token && t.expires_at - 5 * 60 * 1000 > now_ms() {
            return Ok((t.access_token.clone(), None));
        }
    }
    let t = nest_refresh(http, ep, cfg).await?;
    let rotated = t.refresh_token.clone().filter(|r| *r != cfg.refresh_token);
    let access = t.access_token.clone();
    *state.token.lock().unwrap() = Some((rotated.clone().unwrap_or_else(|| cfg.refresh_token.clone()), t));
    Ok((access, rotated))
}

/// `{ configured, connected, pubsubConfigured, deviceCount?, error? }`.
async fn nest_status_body(state: &NestState, http: &reqwest::Client, ep: &NestEndpoints, cfg: &NestCfg, persist: impl FnOnce(&str)) -> Value {
    let configured = cfg.oauth_configured();
    let pubsub = cfg.pubsub_configured();
    if !configured || cfg.refresh_token.is_empty() {
        return json!({"configured": configured, "connected": false, "pubsubConfigured": pubsub});
    }
    let result = async {
        let (access, rotated) = nest_access_token(state, http, ep, cfg).await?;
        if let Some(r) = rotated {
            persist(&r);
        }
        nest_list_devices(http, ep, &cfg.project_id, &access).await
    }
    .await;
    match result {
        Ok(devices) => {
            let count = devices
                .iter()
                .filter(|d| d.get("type").and_then(Value::as_str).map_or(false, |t| CAMERA_SDM_TYPES.contains(&t)))
                .count();
            json!({"configured": true, "connected": true, "pubsubConfigured": pubsub, "deviceCount": count})
        }
        Err(e) => {
            tracing::warn!("Nest status check failed: {e}");
            json!({"configured": true, "connected": false, "pubsubConfigured": pubsub, "error": e})
        }
    }
}

/// Per-instance HTTP client (App's own client is private to app.rs).
#[derive(Default)]
struct Http(std::sync::OnceLock<reqwest::Client>);

fn http_client(app: &App) -> reqwest::Client {
    app.ext
        .get::<Http>()
        .0
        .get_or_init(|| reqwest::Client::builder().timeout(std::time::Duration::from_secs(30)).build().expect("http client"))
        .clone()
}

fn nest_cfg(app: &App) -> anyhow::Result<NestCfg> {
    Ok(NestCfg::from_settings(&app.store.settings()?, |k| std::env::var(k).ok()))
}

fn set_setting(app: &App, key: &str, value: &str) -> anyhow::Result<()> {
    app.store.set_settings(&BTreeMap::from([(key.to_string(), value.to_string())]))
}

async fn nest_oauth_url(Extension(app): Ext) -> Result<Json<Value>, ApiErr> {
    let cfg = nest_cfg(&app)?;
    if !cfg.oauth_configured() {
        return Err(ApiErr::new(400, "Set the Nest client ID, client secret and Device Access project ID in Settings first"));
    }
    Ok(Json(json!({"url": nest_auth_url(&cfg, &nest_redirect_uri(app.cfg.server.port))})))
}

/// Exchanges the code, stores the refresh token, starts the Nest camera collectors.
async fn complete_oauth(app: &App, cfg: &NestCfg, code: &str) -> Result<(), String> {
    let http = http_client(app);
    let tokens = nest_exchange_code(&http, &NestEndpoints::default(), cfg, code, &nest_redirect_uri(app.cfg.server.port)).await?;
    let refresh = tokens.refresh_token.clone().filter(|r| !r.is_empty()).ok_or_else(|| {
        "Google did not return a refresh token — remove the app from your Google account permissions and connect again".to_string()
    })?;
    set_setting(app, "nest_refresh_token", &refresh).map_err(|e| e.to_string())?;
    *app.ext.get::<NestState>().token.lock().unwrap() = Some((refresh, tokens));
    if !app.is_demo() {
        for d in app.store.devices().unwrap_or_default() {
            if d.kind == "nest_camera" && d.enabled {
                app.collectors.start(&d);
            }
        }
    }
    tracing::info!("Nest Google account connected");
    Ok(())
}

#[derive(Deserialize)]
struct CallbackQuery {
    code: Option<String>,
    error: Option<String>,
}

fn html_escape(s: &str) -> String {
    s.replace('&', "&amp;").replace('<', "&lt;").replace('>', "&gt;").replace('"', "&quot;")
}

async fn nest_oauth_callback(Extension(app): Ext, Query(q): Query<CallbackQuery>) -> Html<String> {
    let code = match (q.error.as_deref(), q.code.as_deref()) {
        (None, Some(c)) if !c.is_empty() => c.to_string(),
        (err, _) => return Html(format!("<h3>Nest connection failed{}</h3>", err.map(|e| format!(": {}", html_escape(e))).unwrap_or_default())),
    };
    let result = match nest_cfg(&app) {
        Ok(cfg) if cfg.oauth_configured() => complete_oauth(&app, &cfg, &code).await,
        Ok(_) => Err("Nest OAuth credentials not configured".into()),
        Err(e) => Err(e.to_string()),
    };
    match result {
        Ok(()) => Html("<h3>Nest connected — you can close this tab and return to NunSolar.</h3>".into()),
        Err(e) => {
            tracing::error!("Nest OAuth callback failed: {e}");
            Html(format!("<h3>Nest connection failed: {}</h3>", html_escape(&e)))
        }
    }
}

async fn nest_oauth_exchange(Extension(app): Ext, body: Bytes) -> Result<Json<Value>, ApiErr> {
    let cfg = nest_cfg(&app)?;
    if !cfg.oauth_configured() {
        return Err(ApiErr::new(400, "Nest OAuth credentials not configured"));
    }
    let body: Value = serde_json::from_slice(&body).unwrap_or_else(|_| json!({}));
    let code = extract_oauth_code(&body)?;
    match complete_oauth(&app, &cfg, &code).await {
        Ok(()) => Ok(Json(json!({"success": true}))),
        Err(e) => {
            tracing::error!("Nest OAuth exchange failed: {e}");
            Err(ApiErr::new(502, e))
        }
    }
}

async fn nest_status(Extension(app): Ext) -> Result<Json<Value>, ApiErr> {
    let cfg = nest_cfg(&app)?;
    let http = http_client(&app);
    let state = app.ext.get::<NestState>();
    let body = nest_status_body(&state, &http, &NestEndpoints::default(), &cfg, |r| {
        if let Err(e) = set_setting(&app, "nest_refresh_token", r) {
            tracing::warn!("storing the rotated Nest refresh token failed: {e:#}");
        }
    })
    .await;
    Ok(Json(body))
}

// ── Tests ────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;
    use axum::extract::State;
    use std::sync::Mutex as StdMutex;

    fn settings(pairs: &[(&str, &str)]) -> Settings {
        pairs.iter().map(|(k, v)| (k.to_string(), v.to_string())).collect()
    }

    fn device(id: &str, kind: &str, name: &str) -> Device {
        Device { id: id.into(), name: name.into(), kind: kind.into(), connection_info: json!({}), enabled: true, last_seen: None, metadata: None }
    }

    const PNG: &[u8] = &[0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0, 0, 0, 13];

    // ── mock HTTP server ──

    type Calls = Arc<StdMutex<Vec<(String, String, Vec<u8>)>>>;

    #[derive(Clone, Default)]
    struct Mock {
        /// (path [+ auth], content-type, body) per request.
        calls: Calls,
        /// (status, JSON body) answered for every request.
        reply: Arc<StdMutex<(u16, Value)>>,
    }

    impl Mock {
        fn calls(&self) -> Vec<(String, String, Vec<u8>)> {
            self.calls.lock().unwrap().clone()
        }
    }

    async fn mock_handle(State(m): State<Mock>, uri: axum::http::Uri, headers: HeaderMap, body: Bytes) -> Response {
        let ct = headers.get(header::CONTENT_TYPE).and_then(|v| v.to_str().ok()).unwrap_or("").to_string();
        let auth = headers.get(header::AUTHORIZATION).and_then(|v| v.to_str().ok()).map(|a| format!(" [{a}]")).unwrap_or_default();
        m.calls.lock().unwrap().push((format!("{}{auth}", uri.path()), ct, body.to_vec()));
        let (s, v) = m.reply.lock().unwrap().clone();
        (StatusCode::from_u16(s).unwrap(), Json(v)).into_response()
    }

    async fn mock_server(status: u16, reply: Value) -> (String, Mock) {
        let m = Mock { reply: Arc::new(StdMutex::new((status, reply))), ..Default::default() };
        let app = Router::new().fallback(mock_handle).with_state(m.clone());
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = listener.local_addr().unwrap();
        tokio::spawn(async move { axum::serve(listener, app).await.unwrap() });
        (format!("http://{addr}"), m)
    }

    type Audits = Arc<StdMutex<Vec<(bool, String, Value)>>>;

    async fn send(s: &Settings, base: &str, req: SendFields, snap: Result<Photo, String>, dry_run: bool) -> (Result<Value, ApiErr>, Audits) {
        let audits: Audits = Default::default();
        let a = audits.clone();
        let http = reqwest::Client::new();
        let devices = [device("cam1", "intelbras_camera", "Garage"), device("plug", "tuya_plug", "Plug")];
        let ctx = SendCtx {
            settings: s,
            device: |id: &str| devices.iter().find(|d| d.id == id).cloned(),
            snapshot: |_d: Device| async move { snap },
            audit: move |ok: bool, m: String, meta: Value| a.lock().unwrap().push((ok, m, meta)),
            http: &http,
            api_base: base.to_string(),
            dry_run,
        };
        (send_telegram_request(ctx, req).await, audits)
    }

    fn text(t: &str) -> SendFields {
        SendFields { text: Some(t.into()), ..Default::default() }
    }

    // ── telegram settings / status ──

    #[test]
    fn chat_ids_are_numeric_and_deduplicated() {
        assert_eq!(parse_chat_ids(Some(" 123, -100456;abc 123\n7 -x")), vec!["123", "-100456", "7"]);
        assert!(parse_chat_ids(None).is_empty());
    }

    #[test]
    fn deny_by_default_and_bot_defaults_on_with_a_token() {
        let s = settings(&[("telegram_bot_token", "t"), ("telegram_chat_id", "42")]);
        assert!(allowed_chat_ids(&s).is_empty());
        assert_eq!(default_chat_id(&s).as_deref(), Some("42"));
        assert!(bot_enabled(&s));
        assert!(!bot_enabled(&settings(&[("telegram_bot_token", "t"), ("telegram_bot_enabled", " Off ")])));
        assert!(!bot_enabled(&settings(&[("telegram_bot_enabled", "true")])));
        assert_eq!(default_chat_id(&settings(&[("telegram_allowed_chat_ids", "9, 8")])).as_deref(), Some("9"));
    }

    #[test]
    fn status_reports_bot_allowed_lists_and_recent_chats() {
        let recent = json!([{"id": "-1001", "type": "group", "name": "Home", "lastAt": 5, "allowed": false, "fromId": "7"}, {"id": 3}, "junk"]);
        let s = settings(&[
            ("telegram_bot_token", "t"),
            ("telegram_allowed_chat_ids", "1,2"),
            ("telegram_allowed_user_ids", "7"),
            ("telegram_recent_chats", &recent.to_string()),
        ]);
        assert_eq!(
            telegram_status_body(&s),
            json!({
                "configured": true,
                "defaultChatId": "1",
                "allowedChatIds": ["1", "2"],
                "allowedUserIds": ["7"],
                "bot": {"enabled": true, "running": false, "conflict": false},
                "recentChats": [recent[0].clone()],
            })
        );
        let empty = telegram_status_body(&Settings::new());
        assert_eq!(empty["configured"], json!(false));
        assert_eq!(empty["defaultChatId"], Value::Null);
        assert_eq!(empty["recentChats"], json!([]));
        assert_eq!(empty["bot"]["enabled"], json!(false));
    }

    // ── request validation ──

    #[test]
    fn base64_images_decode_from_data_urls_and_bare_strings() {
        assert_eq!(decode_base64_image("data:image/png;base64,iVBORw0KGgo="), PNG[..8].to_vec());
        assert_eq!(decode_base64_image("iVBORw0K\nGgo"), PNG[..8].to_vec());
        assert!(decode_base64_image("!!!not base64!!!").is_empty());
        assert_eq!(sniff_image_type(PNG), Some("image/png"));
        assert_eq!(sniff_image_type(&[0xff, 0xd8, 0xff, 0xe0]), Some("image/jpeg"));
        assert_eq!(sniff_image_type(b"RIFF\0\0\0\0WEBPVP8 "), Some("image/webp"));
        assert_eq!(sniff_image_type(b"GIF89a"), None);
    }

    #[test]
    fn body_validation_errors_are_400() {
        let e = |b: Value| parse_send_body(&b).unwrap_err();
        assert_eq!(e(json!({})), ApiErr::new(400, "nothing to send: give text, an image or a camera"));
        assert_eq!(e(json!({"text": "   "})).1, "nothing to send: give text, an image or a camera");
        assert_eq!(e(json!({"imageBase64": 5})), ApiErr::new(400, "imageBase64 must be a string"));
        assert_eq!(e(json!({"imageBase64": "@@@"})), ApiErr::new(400, "image is empty or not valid base64"));
        assert_eq!(e(json!({"text": "x".repeat(4097)})), ApiErr::new(400, "text is longer than 4096 characters"));
        let ok = parse_send_body(&json!({"text": " hi ", "chatId": " 5 ", "cameraDeviceId": "cam1"})).unwrap();
        assert_eq!(ok, SendFields { text: Some("hi".into()), chat_id: Some("5".into()), camera_device_id: Some("cam1".into()), image: None });
    }

    // ── sender ──

    #[tokio::test]
    async fn sends_text_to_the_default_chat_and_audits_it() {
        let (base, mock) = mock_server(200, json!({"ok": true, "result": {}})).await;
        let s = settings(&[("telegram_bot_token", "SECRET"), ("telegram_chat_id", "42")]);
        let (out, audits) = send(&s, &base, text("hello"), Err("unused".into()), false).await;
        assert_eq!(out.unwrap(), json!({"ok": true, "chatId": "42", "photo": false, "text": "hello"}));
        let calls = mock.calls();
        assert_eq!(calls.len(), 1);
        assert_eq!(calls[0].0, "/botSECRET/sendMessage");
        let sent: Value = serde_json::from_slice(&calls[0].2).unwrap();
        assert_eq!(sent, json!({"chat_id": "42", "text": "hello"}));
        let a = audits.lock().unwrap();
        assert_eq!(a.len(), 1);
        assert!(a[0].0);
        assert_eq!(a[0].1, "Telegram message sent");
        assert_eq!(a[0].2["source"], json!("dashboard"));
        assert_eq!(a[0].2["text"], json!("hello"));
    }

    #[tokio::test]
    async fn sends_an_uploaded_image_as_a_photo_to_another_allowed_chat() {
        let (base, mock) = mock_server(200, json!({"ok": true})).await;
        let s = settings(&[("telegram_bot_token", "T"), ("telegram_chat_id", "42"), ("telegram_allowed_chat_ids", "-100")]);
        let req = SendFields { text: Some("look".into()), chat_id: Some("-100".into()), image: Some(PNG.to_vec()), ..Default::default() };
        let (out, _) = send(&s, &base, req, Err("unused".into()), false).await;
        assert_eq!(out.unwrap(), json!({"ok": true, "chatId": "-100", "photo": true, "text": "look"}));
        let calls = mock.calls();
        assert_eq!(calls[0].0, "/botT/sendPhoto");
        assert!(calls[0].1.starts_with("multipart/form-data; boundary="));
        let body = &calls[0].2;
        let as_text = String::from_utf8_lossy(body);
        assert!(as_text.contains("name=\"chat_id\"\r\n\r\n-100\r\n"));
        assert!(as_text.contains("name=\"caption\"\r\n\r\nlook\r\n"));
        assert!(as_text.contains("filename=\"photo.png\"\r\nContent-Type: image/png"));
        assert!(body.windows(PNG.len()).any(|w| w == PNG));
    }

    #[tokio::test]
    async fn a_camera_snapshot_is_captioned_with_the_camera_name() {
        let (base, mock) = mock_server(200, json!({"ok": true})).await;
        let s = settings(&[("telegram_bot_token", "T"), ("telegram_chat_id", "42")]);
        let jpeg = Photo { bytes: vec![0xff, 0xd8, 0xff, 1, 2], media_type: "image/jpeg" };
        let req = SendFields { camera_device_id: Some("cam1".into()), ..Default::default() };
        let (out, audits) = send(&s, &base, req, Ok(jpeg), false).await;
        assert_eq!(
            out.unwrap(),
            json!({"ok": true, "chatId": "42", "photo": true, "camera": {"id": "cam1", "name": "Garage", "type": "intelbras_camera"}})
        );
        assert!(String::from_utf8_lossy(&mock.calls()[0].2).contains("name=\"caption\"\r\n\r\nGarage\r\n"));
        let a = audits.lock().unwrap();
        assert_eq!(a[0].1, "Telegram photo sent (Garage)");
        assert_eq!(a[0].2["cameraDeviceId"], json!("cam1"));
    }

    #[tokio::test]
    async fn sender_errors() {
        let base = "http://127.0.0.1:9"; // never reached
        let s = settings(&[("telegram_bot_token", "T"), ("telegram_chat_id", "42")]);
        let none = || Err::<Photo, String>(String::new());
        let (r, _) = send(&Settings::new(), base, text("x"), none(), false).await;
        assert_eq!(r.unwrap_err(), ApiErr::new(400, "Telegram bot token not configured"));
        let (r, _) = send(&settings(&[("telegram_bot_token", "T")]), base, text("x"), none(), false).await;
        assert_eq!(r.unwrap_err(), ApiErr::new(400, "No Telegram chat configured — set telegram_chat_id"));
        let (r, _) = send(&s, base, SendFields { chat_id: Some("99".into()), ..text("x") }, none(), false).await;
        assert_eq!(r.unwrap_err(), ApiErr::new(400, "chat 99 is not one of the allowed chats"));
        let (r, _) = send(&s, base, SendFields { image: Some(b"GIF89a".to_vec()), ..Default::default() }, none(), false).await;
        assert_eq!(r.unwrap_err(), ApiErr::new(400, "image must be JPEG, PNG or WebP"));
        let (r, _) = send(&s, base, SendFields { camera_device_id: Some("plug".into()), ..Default::default() }, none(), false).await;
        assert_eq!(r.unwrap_err(), ApiErr::new(400, "no camera plug"));
        let (r, _) = send(&s, base, SendFields { camera_device_id: Some("nope".into()), ..Default::default() }, none(), false).await;
        assert_eq!(r.unwrap_err(), ApiErr::new(400, "no camera nope"));
    }

    #[tokio::test]
    async fn a_camera_that_does_not_answer_is_502_and_audited() {
        let s = settings(&[("telegram_bot_token", "T"), ("telegram_chat_id", "42")]);
        let req = SendFields { camera_device_id: Some("cam1".into()), ..Default::default() };
        let (r, audits) = send(&s, "http://127.0.0.1:9", req, Err("timeout".into()), false).await;
        assert_eq!(r.unwrap_err(), ApiErr::new(502, "camera snapshot failed: timeout"));
        let a = audits.lock().unwrap();
        assert!(!a[0].0);
        assert_eq!(a[0].1, "Telegram photo failed: Garage — timeout");
    }

    #[tokio::test]
    async fn telegram_refusing_is_502_audited_and_never_leaks_the_token() {
        let (base, _mock) = mock_server(400, json!({"ok": false, "description": "Bad Request: chat not found"})).await;
        let s = settings(&[("telegram_bot_token", "SECRET-TOKEN"), ("telegram_chat_id", "42")]);
        let (r, audits) = send(&s, &base, text("x"), Err(String::new()), false).await;
        assert_eq!(r.unwrap_err(), ApiErr::new(502, "Telegram sendMessage 400: Bad Request: chat not found"));
        {
            let a = audits.lock().unwrap();
            assert!(!a[0].0 && a[0].1.contains("chat not found") && !a[0].1.contains("SECRET-TOKEN"));
        }

        // Network failure: the error names the method, not the URL (which holds the token).
        let (r, _) = send(&s, "http://127.0.0.1:9", text("x"), Err(String::new()), false).await;
        let e = r.unwrap_err();
        assert_eq!(e.0, 502);
        assert!(e.1.starts_with("Telegram sendMessage: ") && !e.1.contains("SECRET-TOKEN"), "{}", e.1);
    }

    #[tokio::test]
    async fn demo_instances_validate_but_send_nothing() {
        let s = settings(&[("telegram_bot_token", "T"), ("telegram_chat_id", "42")]);
        let (r, audits) = send(&s, "http://127.0.0.1:9", text("hi"), Err(String::new()), true).await;
        assert_eq!(r.unwrap(), json!({"ok": true, "chatId": "42", "photo": false, "text": "hi"}));
        assert!(audits.lock().unwrap()[0].0);
    }

    #[test]
    fn long_captions_are_clipped() {
        let (_, body) = photo_form("1", &Photo { bytes: PNG.to_vec(), media_type: "image/png" }, &"a".repeat(2000));
        let t = String::from_utf8_lossy(&body);
        assert!(t.contains(&format!("{}…\r\n", "a".repeat(CAPTION_MAX - 1))));
        assert!(!t.contains(&"a".repeat(CAPTION_MAX)));
    }

    // ── Nest ──

    fn nest_settings(extra: &[(&str, &str)]) -> NestCfg {
        let mut s = settings(&[("nest_client_id", "cid"), ("nest_client_secret", "csecret"), ("nest_project_id", "proj-1")]);
        s.extend(settings(extra));
        NestCfg::from_settings(&s, |_| None)
    }

    #[test]
    fn nest_config_from_settings_with_env_fallback() {
        let cfg = NestCfg::from_settings(&settings(&[("nest_client_id", " a "), ("nest_project_id", "")]), |k| match k {
            "NEST_PROJECT_ID" => Some("env-proj".into()),
            "NEST_CLIENT_SECRET" => Some("env-secret".into()),
            _ => None,
        });
        assert_eq!((cfg.client_id.as_str(), cfg.client_secret.as_str(), cfg.project_id.as_str()), ("a", "env-secret", "env-proj"));
        assert!(cfg.oauth_configured());
        assert!(!cfg.pubsub_configured());
        assert!(!NestCfg::from_settings(&Settings::new(), |_| None).oauth_configured());
        assert!(nest_settings(&[("nest_gcp_project_id", "g"), ("nest_pubsub_topic", "t")]).pubsub_configured());
    }

    #[test]
    fn nest_consent_url() {
        let url = nest_auth_url(&nest_settings(&[]), &nest_redirect_uri(3001));
        let u = reqwest::Url::parse(&url).unwrap();
        assert_eq!(u.host_str(), Some("nestservices.google.com"));
        assert_eq!(u.path(), "/partnerconnections/proj-1/auth");
        let q: BTreeMap<String, String> = u.query_pairs().into_owned().collect();
        assert_eq!(q["client_id"], "cid");
        assert_eq!(q["redirect_uri"], "http://localhost:3001/api/nest/oauth/callback");
        assert_eq!(q["access_type"], "offline");
        assert_eq!(q["prompt"], "consent");
        assert_eq!(q["response_type"], "code");
        assert_eq!(q["scope"], NEST_SCOPES);
    }

    #[test]
    fn oauth_code_from_body_or_pasted_url() {
        assert_eq!(extract_oauth_code(&json!({"code": "abc"})).unwrap(), "abc");
        assert_eq!(
            extract_oauth_code(&json!({"url": "http://localhost:3001/api/nest/oauth/callback?state=x&code=4%2F0Ab&scope=y"})).unwrap(),
            "4/0Ab"
        );
        assert_eq!(extract_oauth_code(&json!({"url": "not a url"})).unwrap_err(), ApiErr::new(400, "Invalid URL"));
        assert_eq!(
            extract_oauth_code(&json!({"url": "http://localhost/?error=denied"})).unwrap_err(),
            ApiErr::new(400, "No authorization code found in the pasted URL")
        );
        assert_eq!(extract_oauth_code(&json!({})).unwrap_err().0, 400);
    }

    #[tokio::test]
    async fn code_exchange_posts_the_form_and_reads_tokens() {
        let (base, mock) = mock_server(200, json!({"access_token": "AT", "refresh_token": "RT", "expires_in": 3599})).await;
        let ep = NestEndpoints { token_url: format!("{base}/token"), sdm_base: base.clone() };
        let http = reqwest::Client::new();
        let t = nest_exchange_code(&http, &ep, &nest_settings(&[]), "the-code", "http://localhost:3001/cb").await.unwrap();
        assert_eq!((t.access_token.as_str(), t.refresh_token.as_deref()), ("AT", Some("RT")));
        assert!(t.expires_at > now_ms() + 3_500_000);
        let calls = mock.calls();
        assert_eq!(calls[0].1, "application/x-www-form-urlencoded");
        let form: BTreeMap<String, String> =
            reqwest::Url::parse(&format!("http://x/?{}", String::from_utf8_lossy(&calls[0].2))).unwrap().query_pairs().into_owned().collect();
        assert_eq!(form["grant_type"], "authorization_code");
        assert_eq!(form["code"], "the-code");
        assert_eq!(form["client_secret"], "csecret");
        assert_eq!(form["redirect_uri"], "http://localhost:3001/cb");

        *mock.reply.lock().unwrap() = (400, json!({"error": "invalid_grant", "error_description": "Bad Request"}));
        let e = nest_exchange_code(&http, &ep, &nest_settings(&[]), "x", "r").await.unwrap_err();
        assert_eq!(e, "OAuth token request failed (400): invalid_grant Bad Request");
    }

    #[tokio::test]
    async fn nest_status_not_configured_or_not_connected() {
        let http = reqwest::Client::new();
        let ep = NestEndpoints { token_url: "http://127.0.0.1:9/token".into(), sdm_base: "http://127.0.0.1:9".into() };
        let st = NestState::default();
        let v = nest_status_body(&st, &http, &ep, &NestCfg::default(), |_| {}).await;
        assert_eq!(v, json!({"configured": false, "connected": false, "pubsubConfigured": false}));
        let v = nest_status_body(&st, &http, &ep, &nest_settings(&[("nest_gcp_project_id", "g"), ("nest_pubsub_topic", "t")]), |_| {}).await;
        assert_eq!(v, json!({"configured": true, "connected": false, "pubsubConfigured": true}));
    }

    #[tokio::test]
    async fn nest_status_counts_cameras_and_caches_the_access_token() {
        let reply = json!({
            "access_token": "AT", "expires_in": 3600,
            "devices": [
                {"name": "enterprises/proj-1/devices/a", "type": "sdm.devices.types.CAMERA"},
                {"name": "enterprises/proj-1/devices/b", "type": "sdm.devices.types.DOORBELL"},
                {"name": "enterprises/proj-1/devices/c", "type": "sdm.devices.types.THERMOSTAT"}
            ]
        });
        let (base, mock) = mock_server(200, reply).await;
        let ep = NestEndpoints { token_url: format!("{base}/token"), sdm_base: format!("{base}/v1") };
        let cfg = nest_settings(&[("nest_refresh_token", "RT")]);
        let st = NestState::default();
        let http = reqwest::Client::new();
        let persisted = StdMutex::new(Vec::<String>::new());
        let v = nest_status_body(&st, &http, &ep, &cfg, |r| persisted.lock().unwrap().push(r.into())).await;
        assert_eq!(v, json!({"configured": true, "connected": true, "pubsubConfigured": false, "deviceCount": 2}));
        let v2 = nest_status_body(&st, &http, &ep, &cfg, |_| {}).await;
        assert_eq!(v2["deviceCount"], json!(2));
        let paths: Vec<String> = mock.calls().into_iter().map(|c| c.0).collect();
        assert_eq!(paths, vec!["/token", "/v1/enterprises/proj-1/devices [Bearer AT]", "/v1/enterprises/proj-1/devices [Bearer AT]"]);
        assert!(persisted.lock().unwrap().is_empty(), "refresh token was not rotated");
    }

    #[tokio::test]
    async fn nest_status_reports_errors_and_rotated_refresh_tokens() {
        let (base, mock) = mock_server(200, json!({"access_token": "AT2", "refresh_token": "RT-NEW"})).await;
        let ep = NestEndpoints { token_url: format!("{base}/token"), sdm_base: format!("{base}/v1") };
        let cfg = nest_settings(&[("nest_refresh_token", "RT")]);
        let http = reqwest::Client::new();

        // Google rotates the refresh token: it is persisted, then SDM refuses.
        let st = NestState::default();
        let persisted = StdMutex::new(Vec::<String>::new());
        *mock.reply.lock().unwrap() = (200, json!({"access_token": "AT2", "refresh_token": "RT-NEW"}));
        let token = nest_access_token(&st, &http, &ep, &cfg).await.unwrap();
        assert_eq!(token, ("AT2".to_string(), Some("RT-NEW".to_string())));
        *mock.reply.lock().unwrap() = (403, json!({"error": {"message": "The caller does not have permission"}}));
        let cfg_new = NestCfg { refresh_token: "RT-NEW".into(), ..cfg.clone() };
        let v = nest_status_body(&st, &http, &ep, &cfg_new, |r| persisted.lock().unwrap().push(r.into())).await;
        assert_eq!(
            v,
            json!({"configured": true, "connected": false, "pubsubConfigured": false, "error": "SDM request failed (403): The caller does not have permission"})
        );
        assert!(persisted.lock().unwrap().is_empty(), "cached token reused, no refresh");

        // Persist callback on rotation through the status path.
        let st2 = NestState::default();
        *mock.reply.lock().unwrap() = (200, json!({"access_token": "AT3", "refresh_token": "RT-3", "devices": []}));
        let v = nest_status_body(&st2, &http, &ep, &cfg, |r| persisted.lock().unwrap().push(r.into())).await;
        assert_eq!(v["deviceCount"], json!(0));
        assert_eq!(*persisted.lock().unwrap(), vec!["RT-3".to_string()]);

        // The token endpoint refusing.
        *mock.reply.lock().unwrap() = (400, json!({"error": "invalid_grant"}));
        let v = nest_status_body(&NestState::default(), &http, &ep, &cfg, |_| {}).await;
        assert_eq!(v["error"], json!("OAuth token request failed (400): invalid_grant"));
    }
}

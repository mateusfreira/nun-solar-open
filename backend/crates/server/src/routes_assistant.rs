//! Freira assistant: /api/assistant* (HTTP + WebSocket), voice samples.
//! Handlers take `Extension<Arc<App>>` (the instance the request belongs to),
//! like crate::routes. Module-owned tables: `app.store.with_conn(...)`;
//! module-owned state: `app.ext.get::<MyState>()`.
//!
//!   Tier 1  intent engine (instant, no model)
//!   Tier 3  Ollama with tool calling (or Claude when selected)
//!
//!   POST /api/assistant              { message, history?, provider?, lang?, skipTier1?, lastDevice?, confirm? }
//!                                    → { reply, actions, tier, ms, lang, model? }
//!   WS   /api/assistant/ws           client → { type:'ask', id, text, history?, lang?, provider?, skipTier1?, lastDevice? }
//!                                             { type:'confirm', id, tool, confirmToken } | { type:'abort', id } | { type:'ping' }
//!                                    server → intent / status / tool / confirm / token / answer / done (+ id, tier, ms)
//!   POST /api/assistant/tools/{name} { args?, confirmToken?, lang?, withAnswer?, fromModel? } → tool result
//!   GET  /api/assistant/tools        tool schemas
//!   POST /api/assistant/model-prompt { text, lang?, skipTier1?, lastDevice? } → prompt for a browser model
//!   POST /api/assistant/stt?lang=    body: 16 kHz mono WAV → { text, ms, lang? }

mod answers;
mod catalog;
mod energy;
mod guards;
mod intents;
mod llm;
#[allow(dead_code)] // plain_text / plain_message: for speech and Telegram replies
mod markdown;
mod pipeline;
mod stt;
mod support;
mod text;
mod tools;
mod topics;
mod voice;

#[cfg(test)]
mod tests_core;
#[cfg(test)]
mod tests_server;

use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Arc;
use std::time::Duration;

use axum::body::Bytes;
use axum::extract::ws::{Message, WebSocket, WebSocketUpgrade};
use axum::extract::{DefaultBodyLimit, Path, Query};
use axum::http::{header, HeaderMap, StatusCode};
use axum::response::{IntoResponse, Response};
use axum::routing::{get, post};
use axum::{Extension, Json, Router};
use futures_util::{SinkExt, StreamExt};
use serde_json::{json, Map, Value};
use tokio::sync::mpsc;

use crate::app::App;
use pipeline::{run_assistant, PipelineDeps, Provider, Request};
use support::{Abort, ConfirmStore, Slots};
use text::Lang;
use tools::{ToolDeps, ToolOpts};

type Ext = Extension<Arc<App>>;

/// HTTP clients shared by the assistant (Telegram, models, whisper).
pub struct Clients {
    pub short: reqwest::Client,
    pub long: reqwest::Client,
}

impl Default for Clients {
    fn default() -> Self {
        Clients {
            short: reqwest::Client::builder().timeout(Duration::from_secs(20)).build().expect("http client"),
            long: reqwest::Client::builder().connect_timeout(Duration::from_secs(10)).build().expect("http client"),
        }
    }
}

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
        .route("/api/assistant", post(ask))
        .route("/api/assistant/tools", get(list_tools))
        .route("/api/assistant/tools/{name}", post(run_tool))
        .route("/api/assistant/model-prompt", post(model_prompt))
        .route("/api/assistant/stt", post(stt_route).layer(DefaultBodyLimit::max(10 * 1024 * 1024)))
        .route("/api/assistant/ws", get(ws_route))
        .route("/api/assistant/voice-samples", get(voice_list))
        .route("/api/assistant/voice-samples/download.zip", get(voice_zip))
        .route("/api/assistant/voice-samples/{id}", post(voice_save).delete(voice_delete).layer(DefaultBodyLimit::max(voice::MAX_WAV)))
        .route("/api/assistant/voice-samples/{id}/audio", get(voice_audio))
        .route("/api/assistant/voice-models", get(voice_models))
        .route("/api/assistant/voice-models/{file}", get(voice_model_file))
}

/* ── configuration (read per request so Settings changes apply at once) ── */

fn env(k: &str) -> Option<String> {
    std::env::var(k).ok().filter(|v| !v.trim().is_empty())
}

fn setting_or_env(app: &App, key: &str, env_key: &str) -> Option<String> {
    app.store.setting(key).ok().flatten().filter(|v| !v.trim().is_empty()).or_else(|| env(env_key))
}

/// ASSISTANT_DRY_RUN=1, and always in demo mode: device commands / rule runs are
/// validated and described but nothing is sent.
fn dry_run(app: &App) -> bool {
    app.is_demo() || matches!(std::env::var("ASSISTANT_DRY_RUN").as_deref(), Ok("1") | Ok("true"))
}

fn llm_for(app: &App) -> pipeline::Llm {
    let provider = if setting_or_env(app, "assistant_provider", "ASSISTANT_PROVIDER").as_deref() == Some("claude") { Provider::Claude } else { Provider::Local };
    let mut llm = pipeline::Llm {
        provider,
        ollama_url: setting_or_env(app, "ollama_url", "OLLAMA_URL").unwrap_or_else(|| "http://127.0.0.1:11434".into()).trim().trim_end_matches('/').to_string(),
        ollama_model: setting_or_env(app, "ollama_model", "OLLAMA_MODEL").unwrap_or_else(|| "qwen3.5-4t:4b".into()).trim().to_string(),
        anthropic_api_key: setting_or_env(app, "anthropic_api_key", "ANTHROPIC_API_KEY").unwrap_or_default(),
        anthropic_model: setting_or_env(app, "anthropic_model", "ANTHROPIC_MODEL").unwrap_or_else(|| "claude-sonnet-5".into()),
        anthropic_base: env("ANTHROPIC_API_BASE").unwrap_or_else(|| "https://api.anthropic.com".into()),
    };
    if app.is_demo() {
        // No credentials and no homelab model in a demo (unroutable on purpose).
        llm.anthropic_api_key.clear();
        llm.ollama_url = "http://127.0.0.1:9".into();
    }
    llm
}

fn whisper_url(app: &App) -> String {
    if app.is_demo() {
        return String::new();
    }
    setting_or_env(app, "whisper_url", "WHISPER_URL").unwrap_or_default().trim().trim_end_matches('/').to_string()
}

fn tool_deps(app: &Arc<App>) -> ToolDeps {
    ToolDeps { app: app.clone(), tz: app.timezone(), dry_run: dry_run(app), confirm: app.ext.get::<ConfirmStore>(), now: None }
}

fn pipeline_deps(app: &Arc<App>) -> PipelineDeps {
    PipelineDeps {
        tools: tool_deps(app),
        llm: llm_for(app),
        slots: app.ext.get::<Slots>(),
        http: app.ext.get::<Clients>().long.clone(),
        ollama_timeout: Duration::from_secs(150),
        max_tool_rounds: 3,
        slot_wait: Duration::from_secs(25),
    }
}

fn data_dir(app: &App) -> PathBuf {
    let p = &app.cfg.server.db_path;
    let abs = if p.is_absolute() { p.clone() } else { std::env::current_dir().unwrap_or_default().join(p) };
    abs.parent().map(PathBuf::from).unwrap_or_else(|| PathBuf::from("."))
}

/* ── request parsing ─────────────────────────────────────────────────── */

fn lang_of(v: Option<&Value>) -> Option<Lang> {
    Lang::parse(v.and_then(Value::as_str))
}

fn provider_of(v: Option<&Value>) -> Option<Provider> {
    match v.and_then(Value::as_str) {
        Some("local") => Some(Provider::Local),
        Some("claude") => Some(Provider::Claude),
        _ => None,
    }
}

fn device_of(v: Option<&Value>) -> Option<(String, String)> {
    let v = v?;
    let id = v.get("id")?.as_str()?.to_string();
    let name = v.get("name").map(answers::js_string).filter(|_| v.get("name").map_or(false, |n| !n.is_null())).unwrap_or_default();
    Some((id, name))
}

/// Prior turns as plain text (tool blocks are dropped), the last 8.
fn history_of(v: Option<&Value>) -> Vec<(String, String)> {
    let turns: Vec<(String, String)> = v
        .and_then(Value::as_array)
        .map(|a| {
            a.iter()
                .filter_map(|h| {
                    let role = h.get("role")?.as_str()?;
                    let content = h.get("content")?.as_str()?;
                    ((role == "user" || role == "assistant") && !content.trim().is_empty()).then(|| (role.to_string(), content.to_string()))
                })
                .collect()
        })
        .unwrap_or_default();
    let skip = turns.len().saturating_sub(8);
    turns.into_iter().skip(skip).collect()
}

fn error(status: u16, msg: impl Into<String>) -> Response {
    (StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), Json(json!({"error": msg.into()}))).into_response()
}

fn outcome_json(o: &pipeline::Outcome) -> Value {
    let mut v = json!({"reply": o.reply, "actions": o.actions, "tier": o.tier, "ms": o.ms, "lang": o.lang.as_str()});
    if let Some(m) = &o.model {
        v["model"] = json!(m);
    }
    v
}

/* ── handlers ────────────────────────────────────────────────────────── */

async fn ask(Extension(app): Ext, body: Option<Json<Value>>) -> Response {
    let body = body.map(|b| b.0).unwrap_or(json!({}));
    let confirm = body.get("confirm").and_then(|c| Some((c.get("tool")?.as_str()?.to_string(), c.get("confirmToken")?.as_str()?.to_string())));
    let message = body.get("message").and_then(Value::as_str).filter(|m| !m.is_empty());
    if confirm.is_none() && message.is_none() {
        return error(400, "message is required");
    }
    let req = Request {
        text: message.unwrap_or("").to_string(),
        history: history_of(body.get("history")),
        lang: lang_of(body.get("lang")),
        user: None,
        confirm,
        last_device: device_of(body.get("lastDevice")),
        skip_tier1: body.get("skipTier1") == Some(&json!(true)),
        provider: provider_of(body.get("provider")),
        abort: Arc::new(Abort::default()),
        events: None,
    };
    let o = run_assistant(&pipeline_deps(&app), &req).await;
    Json(outcome_json(&o)).into_response()
}

async fn list_tools() -> Json<Value> {
    Json(Value::Array(support::tool_defs().into_iter().chain(support::extra_tool_defs()).collect()))
}

async fn run_tool(Extension(app): Ext, Path(name): Path<String>, body: Option<Json<Value>>) -> Response {
    if !tools::TOOL_NAMES.contains(&name.as_str()) {
        return error(404, format!("unknown tool {name}"));
    }
    let body = body.map(|b| b.0).unwrap_or(json!({}));
    let lang = lang_of(body.get("lang"));
    let args: Map<String, Value> = body.get("args").and_then(Value::as_object).cloned().unwrap_or_default();
    let opts = ToolOpts {
        user: None,
        confirm_token: body.get("confirmToken").and_then(Value::as_str).map(str::to_string),
        lang,
        from_model: body.get("fromModel") == Some(&json!(true)),
    };
    let deps = tool_deps(&app);
    let result = tools::execute_tool(&deps, &name, &args, &opts).await;
    if body.get("withAnswer").map_or(true, |w| w != &json!(true)) {
        return Json(result).into_response();
    }
    let answer = answers::render_answer(&name, &Value::Object(args), &result, lang.unwrap_or(Lang::Pt), &deps.tz);
    Json(json!({"answer": answer, "data": result})).into_response()
}

async fn model_prompt(Extension(app): Ext, body: Option<Json<Value>>) -> Response {
    let body = body.map(|b| b.0).unwrap_or(json!({}));
    let Some(text) = body.get("text").and_then(Value::as_str).filter(|t| !t.is_empty()) else { return error(400, "text is required") };
    let v = pipeline::model_prompt(&tool_deps(&app), text, lang_of(body.get("lang")), body.get("skipTier1") == Some(&json!(true)), device_of(body.get("lastDevice")));
    Json(v).into_response()
}

async fn stt_route(Extension(app): Ext, Query(q): Query<HashMap<String, String>>, body: Bytes) -> Response {
    let url = whisper_url(&app);
    if url.is_empty() {
        return error(503, "voz indisponível: WHISPER_URL não configurado");
    }
    if body.len() < 44 {
        return error(400, "send a WAV body (Content-Type: audio/wav)");
    }
    let lang = Lang::parse(q.get("lang").map(String::as_str));
    match stt::transcribe(&app.ext.get::<Clients>().long, &url, &body, lang, Duration::from_secs(30)).await {
        Ok(v) => Json(v).into_response(),
        Err((status, msg)) => {
            tracing::warn!("assistant stt failed: {msg}");
            error(status, msg)
        }
    }
}

/* ── WebSocket ───────────────────────────────────────────────────────── */

async fn ws_route(Extension(app): Ext, ws: WebSocketUpgrade) -> Response {
    ws.on_upgrade(move |socket| serve_ws(app, socket))
}

async fn serve_ws(app: Arc<App>, socket: WebSocket) {
    let (mut sink, mut stream) = socket.split();
    let (out_tx, mut out_rx) = mpsc::unbounded_channel::<String>();
    let (in_tx, in_rx) = mpsc::unbounded_channel::<String>();
    let writer = tokio::spawn(async move {
        while let Some(m) = out_rx.recv().await {
            if sink.send(Message::Text(m.into())).await.is_err() {
                break;
            }
        }
    });
    let session = tokio::spawn(serve_session(app, in_rx, out_tx));
    while let Some(Ok(msg)) = stream.next().await {
        match msg {
            Message::Text(t) => {
                if in_tx.send(t.to_string()).is_err() {
                    break;
                }
            }
            Message::Binary(b) => {
                if in_tx.send(String::from_utf8_lossy(&b).into_owned()).is_err() {
                    break;
                }
            }
            Message::Close(_) => break,
            _ => {}
        }
    }
    drop(in_tx);
    let _ = session.await;
    writer.abort();
}

/// One socket: turns run concurrently, one abort handle per turn id, every event tagged with its id.
/// When the socket closes, every running turn is aborted (frees the local model).
async fn serve_session(app: Arc<App>, mut incoming: mpsc::UnboundedReceiver<String>, out: mpsc::UnboundedSender<String>) {
    let turns: Arc<std::sync::Mutex<HashMap<String, Arc<Abort>>>> = Arc::default();
    let send = |out: &mpsc::UnboundedSender<String>, v: Value| {
        let _ = out.send(v.to_string());
    };
    let mut anon = 0u64;
    while let Some(raw) = incoming.recv().await {
        let Ok(msg) = serde_json::from_str::<Value>(&raw) else {
            send(&out, json!({"type": "error", "error": "invalid JSON"}));
            continue;
        };
        let id = msg.get("id").cloned().unwrap_or(Value::Null);
        let kind = msg.get("type").and_then(Value::as_str).unwrap_or("");
        if kind == "ping" {
            send(&out, json!({"type": "pong", "id": id}));
            continue;
        }
        if kind == "abort" {
            if let Some(a) = turns.lock().unwrap().get(&id.to_string()) {
                a.abort();
            }
            continue;
        }
        let text = msg.get("text").and_then(Value::as_str).filter(|t| !t.trim().is_empty());
        let is_ask = kind == "ask" && text.is_some();
        let confirm = (kind == "confirm")
            .then(|| Some((msg.get("tool")?.as_str()?.to_string(), msg.get("confirmToken")?.as_str()?.to_string())))
            .flatten();
        if !is_ask && confirm.is_none() {
            send(&out, json!({"type": "error", "id": id, "error": "expected { type: \"ask\", text } or { type: \"confirm\", tool, confirmToken }"}));
            continue;
        }
        let abort = Arc::new(Abort::default());
        let key = if id.is_null() {
            anon += 1;
            format!("\u{0}anon{anon}")
        } else {
            id.to_string()
        };
        turns.lock().unwrap().insert(key.clone(), abort.clone());
        let (ev_tx, mut ev_rx) = mpsc::unbounded_channel::<Value>();
        let req = Request {
            text: if is_ask { text.unwrap_or("").to_string() } else { String::new() },
            history: history_of(msg.get("history")),
            lang: lang_of(msg.get("lang")),
            user: None,
            confirm,
            last_device: device_of(msg.get("lastDevice")),
            skip_tier1: msg.get("skipTier1") == Some(&json!(true)),
            provider: provider_of(msg.get("provider")),
            abort: abort.clone(),
            events: Some(ev_tx),
        };
        let out2 = out.clone();
        let id2 = id.clone();
        let forward = tokio::spawn(async move {
            while let Some(mut e) = ev_rx.recv().await {
                e["id"] = id2.clone();
                let _ = out2.send(e.to_string());
            }
        });
        let deps = pipeline_deps(&app);
        let turns2 = turns.clone();
        tokio::spawn(async move {
            run_assistant(&deps, &req).await;
            drop(req);
            let _ = forward.await;
            let mut t = turns2.lock().unwrap();
            if t.get(&key).map_or(false, |a| Arc::ptr_eq(a, &abort)) {
                t.remove(&key);
            }
        });
    }
    for a in turns.lock().unwrap().values() {
        a.abort();
    }
}

/* ── voice samples ───────────────────────────────────────────────────── */

fn voices(app: &App) -> voice::Voices {
    voice::Voices { data_dir: data_dir(app) }
}

fn res_err((status, msg): (u16, String)) -> Response {
    error(status, msg)
}

async fn voice_list(Extension(app): Ext, Query(q): Query<HashMap<String, String>>) -> Response {
    match voice::Voices::speaker_of(q.get("speaker").map(String::as_str)) {
        Some(s) => Json(voices(&app).list(&s)).into_response(),
        None => error(400, "bad speaker"),
    }
}

async fn voice_zip(Extension(app): Ext, Query(q): Query<HashMap<String, String>>) -> Response {
    match voices(&app).dataset_zip(q.get("speaker").map(String::as_str)) {
        Ok((name, bytes)) => {
            ([(header::CONTENT_TYPE, "application/zip".to_string()), (header::CONTENT_DISPOSITION, format!("attachment; filename=\"{name}\""))], bytes).into_response()
        }
        Err(e) => res_err(e),
    }
}

async fn voice_save(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<HashMap<String, String>>, headers: HeaderMap, body: Bytes) -> Response {
    let is_wav = headers.get(header::CONTENT_TYPE).and_then(|v| v.to_str().ok()).map_or(false, |ct| ct.split(';').next().unwrap_or("").trim().eq_ignore_ascii_case("audio/wav"));
    match voices(&app).save(&id, q.get("speaker").map(String::as_str), q.get("lang").map(String::as_str), q.get("text").map(String::as_str), is_wav, &body) {
        Ok(v) => Json(v).into_response(),
        Err(e) => res_err(e),
    }
}

async fn voice_audio(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<HashMap<String, String>>) -> Response {
    match voices(&app).audio(&id, q.get("speaker").map(String::as_str)) {
        Ok(b) => ([(header::CONTENT_TYPE, "audio/wav")], b).into_response(),
        Err(e) => res_err(e),
    }
}

async fn voice_delete(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<HashMap<String, String>>) -> Response {
    match voices(&app).delete(&id, q.get("speaker").map(String::as_str)) {
        Ok(v) => Json(v).into_response(),
        Err(e) => res_err(e),
    }
}

async fn voice_models(Extension(app): Ext) -> Json<Value> {
    Json(voices(&app).models())
}

async fn voice_model_file(Extension(app): Ext, Path(file): Path<String>) -> Response {
    match voices(&app).model_file(&file) {
        Ok((ct, b)) => ([(header::CONTENT_TYPE, ct)], b).into_response(),
        Err(e) => res_err(e),
    }
}

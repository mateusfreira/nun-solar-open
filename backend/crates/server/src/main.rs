//! NunSolar server.

mod app;
mod collectors;
mod config;
mod connectors;
mod demo;
mod onboarding;
mod routes;
mod routes_energy;
mod routes_dashboard;
mod routes_devices_extra;
mod routes_settings_extra;
mod routes_library;
mod routes_maintenance;
mod routes_cameras;
mod routes_cast;
mod routes_assistant;
mod routes_offgrid;
mod routes_payback;
mod energy_forecast;

use std::net::SocketAddr;
use std::path::PathBuf;
use std::sync::Arc;

use anyhow::{bail, Context, Result};
use axum::body::Body;
use axum::extract::{Request, State};
use axum::http::{header, HeaderMap, StatusCode};
use axum::middleware::{self, Next};
use axum::response::{IntoResponse, Response};
use axum::routing::{get, post};
use axum::{Json, Router};
use nunsolar_core::{event_type, EventLog};
use nunsolar_live::Publisher;
use nunsolar_store::{Store, DEMO_APPLICATION_ID};
use serde_json::json;
use tokio::sync::Mutex;
use tower_http::services::{ServeDir, ServeFile};

use crate::app::App;
use crate::config::Config;
use crate::demo::DemoRuntime;

const DEMO_COOKIE: &str = "nunsolar_demo";
const DEMO_COOKIE_SET: &str = "nunsolar_demo=1; Path=/; SameSite=Lax; Max-Age=14400";
const DEMO_COOKIE_CLEAR: &str = "nunsolar_demo=; Path=/; SameSite=Lax; Max-Age=0";

/// The main instance, plus the Getting-started demo instance started on demand.
struct Instances {
    main: Arc<App>,
    demo: Mutex<Option<Arc<App>>>,
    cfg: Config,
}

fn has_demo_cookie(headers: &HeaderMap) -> bool {
    headers
        .get_all(header::COOKIE)
        .iter()
        .filter_map(|v| v.to_str().ok())
        .flat_map(|v| v.split(';'))
        .any(|p| p.trim() == format!("{DEMO_COOKIE}=1"))
}

/// Opens the database, refusing to mix a demo with real data.
fn open_store(path: &std::path::Path, demo: bool) -> Result<Store> {
    let store = Store::open(path)?;
    let is_demo_db = store.application_id()? == DEMO_APPLICATION_ID;
    if demo && !is_demo_db {
        if !store.is_empty()? {
            bail!("refusing to run the demo on {}: it holds a real installation's data", path.display());
        }
        store.set_application_id(DEMO_APPLICATION_ID)?;
    }
    if !demo && is_demo_db {
        bail!("{} is a demo database; start with NUNSOLAR_DEMO=1 or use another DB_PATH", path.display());
    }
    Ok(store)
}

async fn start_instance(cfg: Config, store: Store, live: Publisher) -> Arc<App> {
    let demo = cfg.demo.enabled.then(|| DemoRuntime::new(cfg.demo.clone()));
    let seed_full = cfg.demo.seed_full;
    let app = App::start(cfg, store, live, demo);
    if let (Some(rt), true) = (&app.demo, seed_full) {
        if app.store.devices().map_or(false, |d| d.is_empty()) {
            for d in rt.full_home_devices() {
                let _ = app.store.upsert_device(&d);
            }
        }
        // The same home's Library items, with their warranties, tasks and history.
        routes_maintenance::seed_demo(&app);
    }
    app.start_all_collectors();
    if !app.cfg.server.read_only {
        routes_cameras::start(&app);
        routes_dashboard::start(&app);
        routes_maintenance::start(&app);
        // Main-bank forecast learned from the batteries' BMS (not in the simulated demo home).
        if !app.is_demo() {
            energy_forecast::start(&app);
        }
    }
    app
}

impl Instances {
    /// Starts (or returns) the separate demo instance used by Getting started.
    async fn demo_instance(&self) -> Result<Arc<App>> {
        let mut slot = self.demo.lock().await;
        if let Some(app) = slot.as_ref() {
            return Ok(app.clone());
        }
        let dir = std::env::temp_dir().join(format!("nunsolar-demo-session-{}", self.cfg.server.port));
        let _ = std::fs::remove_dir_all(&dir);
        let mut cfg = self.cfg.clone();
        cfg.demo.enabled = true;
        cfg.demo.seed_full = false;
        cfg.server.db_path = dir.join("nunsolar.db");
        cfg.nundb.key_prefix = format!("{}demo.", self.cfg.nundb.key_prefix);
        let store = open_store(&cfg.server.db_path, true)?;
        let live = Publisher::start(cfg.nundb.clone());
        let app = start_instance(cfg, store, live).await;
        *slot = Some(app.clone());
        Ok(app)
    }
}

/// Routes every /api request to the instance it belongs to: the demo when the
/// browser carries the demo cookie (except the demo-session routes themselves).
async fn select_instance(State(inst): State<Arc<Instances>>, mut req: Request, next: Next) -> Response {
    let path = req.uri().path();
    let session_route = path == "/api/demo-session" || path.starts_with("/api/demo-session/");
    let app = if !session_route && has_demo_cookie(req.headers()) && !inst.main.is_demo() {
        match inst.demo_instance().await {
            Ok(a) => a,
            Err(e) => {
                tracing::error!("demo instance: {e:#}");
                return (
                    StatusCode::SERVICE_UNAVAILABLE,
                    Json(json!({"error": "The demo could not be started. Try again in a moment.", "code": "demo_unavailable"})),
                )
                    .into_response();
            }
        }
    } else {
        inst.main.clone()
    };
    req.extensions_mut().insert(app);
    next.run(req).await
}

async fn demo_session(State(inst): State<Arc<Instances>>, headers: HeaderMap) -> Json<serde_json::Value> {
    Json(json!({"available": !inst.main.is_demo(), "active": has_demo_cookie(&headers)}))
}

async fn demo_session_start(State(inst): State<Arc<Instances>>, body: Option<Json<serde_json::Value>>) -> Response {
    if inst.main.is_demo() {
        return (
            StatusCode::SERVICE_UNAVAILABLE,
            Json(json!({"error": "This server cannot host a demo: it is already running as one.", "code": "demo_unavailable"})),
        )
            .into_response();
    }
    let fresh = body.and_then(|b| b.get("fresh").and_then(|f| f.as_bool())) != Some(false);
    let app = match inst.demo_instance().await {
        Ok(a) => a,
        Err(e) => {
            tracing::error!("demo session: could not start: {e:#}");
            return (
                StatusCode::SERVICE_UNAVAILABLE,
                Json(json!({"error": "The demo could not be started. Try again in a moment.", "code": "demo_unavailable"})),
            )
                .into_response();
        }
    };
    if fresh {
        for d in app.store.devices().unwrap_or_default() {
            app.collectors.stop(&d.id);
            let _ = app.store.delete_device(&d.id);
        }
        if let Some(rt) = &app.demo {
            rt.reset();
        }
        app.sessions.clear();
        app.devices_changed();
    }
    ([(header::SET_COOKIE, DEMO_COOKIE_SET)], Json(json!({"ok": true}))).into_response()
}

async fn demo_session_stop() -> Response {
    ([(header::SET_COOKIE, DEMO_COOKIE_CLEAR)], Json(json!({"ok": true}))).into_response()
}

fn router(inst: Arc<Instances>, frontend: PathBuf) -> Router {
    let index = frontend.join("index.html");
    let tv = frontend.join("tv.html");
    let api = routes::api()
        .route("/api/demo-session", get(demo_session))
        .route("/api/demo-session/start", post(demo_session_start))
        .route("/api/demo-session/stop", post(demo_session_stop))
        .route("/api/{*rest}", axum::routing::any(|| async { (StatusCode::NOT_FOUND, Json(json!({"error": "Not found"}))) }))
        .layer(middleware::from_fn_with_state(inst.clone(), select_instance))
        .with_state(inst);
    Router::new()
        .merge(api)
        .route_service("/tv", ServeFile::new(tv.clone()))
        .route_service("/tv/", ServeFile::new(tv))
        .fallback_service(ServeDir::new(&frontend).fallback(ServeFile::new(index)))
        .layer(middleware::from_fn(no_cache_html))
}

/// HTML must never be cached: a new build has to show up on reload.
async fn no_cache_html(req: Request<Body>, next: Next) -> Response {
    let mut res = next.run(req).await;
    let is_html = res.headers().get(header::CONTENT_TYPE).and_then(|v| v.to_str().ok()).map_or(false, |v| v.starts_with("text/html"));
    if is_html {
        res.headers_mut().insert(header::CACHE_CONTROL, "no-cache".parse().unwrap());
    }
    res
}

#[tokio::main]
async fn main() -> Result<()> {
    tracing_subscriber::fmt()
        .with_env_filter(tracing_subscriber::EnvFilter::try_from_env("LOG_LEVEL").unwrap_or_else(|_| "info".into()))
        .init();
    let cfg = Config::load()?;
    let defaults = cfg.default_nundb_secrets();
    if !defaults.is_empty() {
        tracing::warn!(
            "NunDB is using the published default secrets for {}. Anyone who can reach the NunDB port can log in: set them in .env or nunsolar.toml before exposing NunSolar beyond your home network.",
            defaults.join(", ")
        );
    }
    let store =
        open_store(&cfg.server.db_path, cfg.demo.enabled).with_context(|| format!("opening {}", cfg.server.db_path.display()))?;

    let ids: Vec<String> = store.devices()?.into_iter().map(|d| d.id).collect();
    let report = nunsolar_live::bootstrap(&cfg.nundb, &ids).await.context("NunDB bootstrap (live updates)")?;
    tracing::info!(created_db = report.created_db, db = %cfg.nundb.db, "NunDB ready at {}", cfg.nundb.url);
    let live = Publisher::start(cfg.nundb.clone());

    let main_app = start_instance(cfg.clone(), store, live).await;
    main_app.emit_event(EventLog::new(event_type::SYSTEM_START, "NunSolar started", nunsolar_core::now_ms()));
    let inst = Arc::new(Instances { main: main_app, demo: Mutex::new(None), cfg: cfg.clone() });

    let addr: SocketAddr = format!("{}:{}", cfg.server.bind, cfg.server.port).parse()?;
    let listener = tokio::net::TcpListener::bind(addr).await.with_context(|| format!("binding {addr}"))?;
    tracing::info!("NunSolar listening on http://{addr} (demo: {})", cfg.demo.enabled);
    axum::serve(listener, router(inst, cfg.server.frontend_dir.clone()))
        .with_graceful_shutdown(async {
            let _ = tokio::signal::ctrl_c().await;
        })
        .await?;
    Ok(())
}

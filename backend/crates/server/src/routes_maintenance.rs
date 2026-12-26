//! Maintenance and warranty: /api/maintenance/*. Extends the Offgrid Library
//! items (there is no second inventory) with when and where each one was
//! bought and until when its warranty lasts. The purchase data can be typed,
//! or read from a receipt / warranty photo by a model (local first, see
//! `receipt`). Each item also has its recurring tasks and the history of what
//! was done (see `tasks`), with photos kept in the Library (see `photos`), and
//! the Maintenance page shows the whole house at once (see `overview`). Once
//! an hour what is due and the warranties about to end become events and
//! Telegram messages (see `reminders`). Nothing here turns a device on or off.
//!
//! Dates are `YYYY-MM-DD` strings: the house's local day, no time. "Today" is
//! the current date in the house timezone, and the date math takes it as a
//! parameter.

mod demo;
mod overview;
mod photos;
mod receipt;
mod reminders;
mod repo;
mod tasks;
mod templates;

use std::sync::{Arc, Mutex, OnceLock};

use axum::body::Bytes;
use axum::extract::rejection::BytesRejection;
use axum::extract::{DefaultBodyLimit, Path, Query};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::routing::{delete, get, post, put};
use axum::{Extension, Json, Router};
use chrono::{Months, NaiveDate};
use nunsolar_core::now_ms;
use serde::Deserialize;
use serde_json::{json, Value};

use crate::app::App;
use crate::routes_library::{self as library, llm};
pub use demo::seed as seed_demo;
use photos::Photos;
pub use reminders::start;
pub(crate) use repo::{delete_document_rows, delete_item_rows};
use repo::{Log, Ownership, Task};

type Ext = Extension<Arc<App>>;

pub const WARRANTY_SOURCES: [&str; 3] = ["catalog", "receipt", "typed"];
pub const MAX_WARRANTY_MONTHS: i64 = 600;
const MAX_STORE_CHARS: usize = 120;
/// A warranty with this many days left, or fewer, is "ending".
const ENDING_DAYS: i64 = 90;

/// Module state: schema created once, the reminders started once.
#[derive(Default)]
struct MaintState {
    migrated: OnceLock<()>,
    reminding: OnceLock<()>,
    /// Stands in for the real model call of the receipt reader (unit tests).
    model: Mutex<Option<receipt::ModelCall>>,
    /// Stands in for Telegram in the reminders (unit tests).
    telegram: Mutex<Option<reminders::Telegram>>,
}

fn state(app: &App) -> Arc<MaintState> {
    let st = app.ext.get::<MaintState>();
    st.migrated.get_or_init(|| {
        if let Err(e) = app.store.with_conn(repo::migrate) {
            tracing::error!("maintenance schema: {e:#}");
        }
    });
    st
}

fn db<R>(app: &App, f: impl FnOnce(&rusqlite::Connection) -> anyhow::Result<R>) -> Result<R, Response> {
    state(app);
    app.store.with_conn(f).map_err(|e| {
        tracing::error!("maintenance: {e:#}");
        err(500, "Internal server error")
    })
}

fn err(status: u16, msg: impl Into<String>) -> Response {
    (StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), Json(json!({"error": msg.into()}))).into_response()
}

fn ok(v: impl serde::Serialize) -> Response {
    Json(serde_json::to_value(v).unwrap_or(Value::Null)).into_response()
}

type Res = Result<Response, Response>;

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
        .route("/api/maintenance/overview", get(overview::get_overview))
        .route("/api/maintenance/items/{id}", get(get_item))
        .route("/api/maintenance/items/{id}/ownership", put(put_ownership))
        .route("/api/maintenance/items/{id}/receipt", post(read_receipt).layer(DefaultBodyLimit::max(receipt::MAX_BYTES + 1024)))
        .route("/api/maintenance/templates", get(tasks::list_templates))
        .route("/api/maintenance/tasks", post(tasks::create_task))
        .route("/api/maintenance/tasks/{id}", put(tasks::update_task).delete(tasks::delete_task))
        .route("/api/maintenance/tasks/{id}/done", post(tasks::done_task))
        .route("/api/maintenance/logs", post(tasks::create_log))
        .route("/api/maintenance/logs/{id}", delete(tasks::delete_log))
        .route("/api/maintenance/logs/{id}/photos", post(photos::add_photo).layer(DefaultBodyLimit::max(library::MAX_UPLOAD_BYTES + 1024)))
}

/// A JSON object body. It is read here, not by the Json extractor, so a
/// missing or broken one is answered as `{error}` too.
fn body_object(body: &Bytes) -> Result<Value, Response> {
    serde_json::from_slice::<Value>(body).ok().filter(Value::is_object).ok_or_else(|| err(400, "Bad Request"))
}

// ── Dates ──

/// A real calendar day written as `YYYY-MM-DD` (`2025-02-30` is not one).
pub fn parse_date(s: &str) -> Option<NaiveDate> {
    let b = s.as_bytes();
    let shaped = b.len() == 10 && b.iter().enumerate().all(|(i, c)| if i == 4 || i == 7 { *c == b'-' } else { c.is_ascii_digit() });
    if !shaped {
        return None;
    }
    NaiveDate::from_ymd_opt(s[0..4].parse().ok()?, s[5..7].parse().ok()?, s[8..10].parse().ok()?)
}

pub fn format_date(d: NaiveDate) -> String {
    d.format("%Y-%m-%d").to_string()
}

/// `date` plus calendar months; the day is clamped to the last day of the
/// target month (31 January + 1 month = 28 or 29 February).
pub fn add_months(date: NaiveDate, months: u32) -> NaiveDate {
    date.checked_add_months(Months::new(months)).unwrap_or(date)
}

/// The days left of a warranty that ends on `end`, seen from `today`
/// (negative = ended), and the status that follows.
pub fn warranty_state(end: NaiveDate, today: NaiveDate) -> (i64, &'static str) {
    let days_left = (end - today).num_days();
    let status = if days_left < 0 {
        "expired"
    } else if days_left <= ENDING_DAYS {
        "ending"
    } else {
        "active"
    };
    (days_left, status)
}

/// `{until, daysLeft, status}` of a warranty that ends on `until`, seen from `today`.
pub fn warranty(until: Option<&str>, today: NaiveDate) -> Value {
    let Some(end) = until.and_then(parse_date) else { return json!({"until": null, "daysLeft": null, "status": "none"}) };
    let (days_left, status) = warranty_state(end, today);
    json!({"until": format_date(end), "daysLeft": days_left, "status": status})
}

/// The current date in the house timezone (not UTC, not the server's zone).
fn today(app: &App) -> NaiveDate {
    parse_date(&crate::routes_dashboard::date_in_tz(&app.timezone(), now_ms())).unwrap_or_default()
}

// ── Purchase and warranty ──

/// A JSON number that is a whole number (`24` and `24.0`, not `24.5`).
pub fn whole_number(v: &Value) -> Option<i64> {
    v.as_i64().or_else(|| v.as_f64().filter(|f| f.fract() == 0.0 && f.abs() < 1e15).map(|f| f as i64))
}

/// A string field where null, missing and "" all mean "not given". `Err` when it is not a string.
fn optional_text(body: &Value, key: &str) -> Result<Option<String>, ()> {
    match body.get(key) {
        None | Some(Value::Null) => Ok(None),
        Some(Value::String(s)) if s.is_empty() => Ok(None),
        Some(Value::String(s)) => Ok(Some(s.clone())),
        Some(_) => Err(()),
    }
}

fn optional_date(body: &Value, key: &str, message: &'static str) -> Result<Option<NaiveDate>, &'static str> {
    match optional_text(body, key) {
        Ok(None) => Ok(None),
        Ok(Some(s)) => parse_date(&s).map(Some).ok_or(message),
        Err(()) => Err(message),
    }
}

/// Checks a PUT body (a full replace: a missing field means null / empty)
/// and works out the warranty end. The checks run in the documented order.
pub fn parse_ownership(body: &Value) -> Result<Ownership, &'static str> {
    let purchased_at = optional_date(body, "purchasedAt", "purchasedAt must be a date (YYYY-MM-DD)")?;
    let sent_until = optional_date(body, "warrantyUntil", "warrantyUntil must be a date (YYYY-MM-DD)")?;
    let store = match body.get("store") {
        None | Some(Value::Null) => Some(String::new()),
        Some(Value::String(s)) => Some(s.trim().to_string()),
        Some(_) => None,
    };
    let store = store.filter(|s| s.chars().count() <= MAX_STORE_CHARS).ok_or("store must be at most 120 characters")?;
    let price = match body.get("price") {
        None | Some(Value::Null) => None,
        Some(v) => Some(v.as_f64().filter(|p| v.is_number() && p.is_finite() && *p >= 0.0).ok_or("price must be a number, 0 or more")?),
    };
    let warranty_months = match body.get("warrantyMonths") {
        None | Some(Value::Null) => None,
        Some(v) => Some(
            Some(v)
                .filter(|v| v.is_number())
                .and_then(whole_number)
                .filter(|m| (0..=MAX_WARRANTY_MONTHS).contains(m))
                .ok_or("warrantyMonths must be a whole number from 0 to 600")?,
        ),
    };
    if warranty_months.is_some() && purchased_at.is_none() {
        return Err("purchasedAt is required when warrantyMonths is given");
    }
    let warranty_source = match body.get("warrantySource") {
        None | Some(Value::Null) => "typed".to_string(),
        Some(v) => v.as_str().filter(|s| WARRANTY_SOURCES.contains(s)).ok_or("warrantySource must be one of: catalog, receipt, typed")?.to_string(),
    };
    // Months win over an end date sent in the same body.
    let warranty_until = match (warranty_months, purchased_at) {
        (Some(months), Some(bought)) => Some(add_months(bought, months as u32)),
        _ => sent_until,
    };
    Ok(Ownership {
        purchased_at: purchased_at.map(format_date),
        store,
        price,
        warranty_months,
        warranty_until: warranty_until.map(format_date),
        warranty_source,
        catalog_id: optional_text(body, "catalogId").unwrap_or(None),
        receipt_document_id: optional_text(body, "receiptDocumentId").unwrap_or(None),
        updated_at: 0,
    })
}

/// What GET and PUT answer: the purchase, the warranty and the tasks seen
/// from `today`, and the history with its photos. Tasks and logs come in the
/// order they are given.
pub fn item_view(item_id: &str, ownership: Option<&Ownership>, item_tasks: &[Task], item_logs: &[Log], photos: &Photos, today: NaiveDate) -> Value {
    json!({
        "itemId": item_id,
        "today": format_date(today),
        "ownership": ownership,
        "warranty": warranty(ownership.and_then(|o| o.warranty_until.as_deref()), today),
        "tasks": item_tasks.iter().map(|t| tasks::task_view(t, today)).collect::<Vec<_>>(),
        "logs": item_logs.iter().map(|log| photos::log_view(log, photos)).collect::<Vec<_>>(),
    })
}

/// The view of an item as it is saved now.
fn answer_item(app: &App, item_id: &str) -> Res {
    let (ownership, item_tasks, item_logs) = db(app, |c| Ok((repo::get_ownership(c, item_id)?, repo::item_tasks(c, item_id)?, repo::item_logs(c, item_id)?)))?;
    let photos = photos::photos_of(app, &item_logs)?;
    Ok(ok(item_view(item_id, ownership.as_ref(), &item_tasks, &item_logs, &photos, today(app))))
}

fn library_item(app: &App, id: &str) -> Result<library::Item, Response> {
    library::find_item(app, id)?.ok_or_else(|| err(404, "Item not found"))
}

async fn get_item(Extension(app): Ext, Path(id): Path<String>) -> Res {
    let item = library_item(&app, &id)?;
    answer_item(&app, &item.id)
}

async fn put_ownership(Extension(app): Ext, Path(id): Path<String>, body: Bytes) -> Res {
    let item = library_item(&app, &id)?;
    let body = body_object(&body)?;
    let input = parse_ownership(&body).map_err(|e| err(400, e))?;
    let saved = db(&app, |c| repo::put_ownership(c, &item.id, &input))?;
    tracing::info!(item = %item.id, until = ?saved.warranty_until, "Maintenance: ownership saved");
    answer_item(&app, &item.id)
}

// ── Receipt ──

#[derive(Deserialize)]
struct ReceiptQuery {
    filename: Option<String>,
}

/// Reads the purchase data from the uploaded file. Saves nothing.
async fn read_receipt(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<ReceiptQuery>, body: Result<Bytes, BytesRejection>) -> Res {
    let item = library_item(&app, &id)?;
    let filename = q.filename.unwrap_or_default().trim().to_string();
    if filename.is_empty() {
        return Err(err(400, "filename is required"));
    }
    let Some(mime) = receipt::mime_for(&filename) else {
        return Err(err(400, "Unsupported file type — use PDF, PNG, JPG or WEBP"));
    };
    let too_large = || err(413, "File is larger than 20 MB");
    let body = body.map_err(|e| if e.status() == StatusCode::PAYLOAD_TOO_LARGE { too_large() } else { err(e.status().as_u16(), e.body_text()) })?;
    if body.is_empty() {
        return Err(err(400, "Empty file"));
    }
    if body.len() > receipt::MAX_BYTES {
        return Err(too_large());
    }
    let call = state(&app).model.lock().unwrap_or_else(|p| p.into_inner()).clone().unwrap_or_else(|| receipt::model_call(&app));
    let claude_configured = !llm::settings(&app).api_key.is_empty();
    let material = receipt::material(&app, mime, &body).await;
    let prompt = |text: Option<&str>| receipt::user_prompt(&item.name, &item.brand, &item.model, &filename, text);
    match receipt::read(&call, claude_configured, material, prompt).await {
        Ok(found) => {
            tracing::info!(item = %item.id, provider = %found["provider"], "Maintenance: receipt read");
            Ok(ok(found))
        }
        Err((status, message)) => Err(err(status, message)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use nunsolar_live::Publisher;
    use nunsolar_store::Store;

    use crate::config::Config;

    pub(super) fn d(s: &str) -> NaiveDate {
        parse_date(s).unwrap()
    }

    #[test]
    fn adding_months_clamps_to_the_end_of_the_month() {
        let add = |date: &str, months: u32| format_date(add_months(d(date), months));
        assert_eq!(add("2025-01-31", 1), "2025-02-28");
        assert_eq!(add("2024-01-31", 1), "2024-02-29", "leap year");
        assert_eq!(add("2025-03-10", 24), "2027-03-10");
        assert_eq!(add("2025-12-15", 2), "2026-02-15");
        assert_eq!(add("2025-03-10", 0), "2025-03-10");
    }

    #[test]
    fn warranty_status_from_a_pinned_today() {
        let today = d("2026-01-01");
        assert_eq!(warranty(Some("2026-01-01"), today), json!({"until": "2026-01-01", "daysLeft": 0, "status": "ending"}));
        assert_eq!(warranty(Some("2026-04-01"), today), json!({"until": "2026-04-01", "daysLeft": 90, "status": "ending"}));
        assert_eq!(warranty(Some("2026-04-02"), today), json!({"until": "2026-04-02", "daysLeft": 91, "status": "active"}));
        assert_eq!(warranty(Some("2025-12-31"), today), json!({"until": "2025-12-31", "daysLeft": -1, "status": "expired"}));
        assert_eq!(warranty(None, today), json!({"until": null, "daysLeft": null, "status": "none"}));
    }

    #[test]
    fn only_real_calendar_days_are_dates() {
        assert_eq!(parse_date("2024-02-29"), NaiveDate::from_ymd_opt(2024, 2, 29));
        for bad in ["2025-02-30", "2025-02-29", "2025-13-01", "2025-00-10", "2025-3-10", "10/03/2025", "2025-03-10T00:00:00Z", " 2025-03-10", "", "+025-03-10"] {
            assert_eq!(parse_date(bad), None, "{bad}");
        }
    }

    fn full() -> Value {
        json!({"purchasedAt": "2025-03-10", "store": "Loja Solar Exemplo", "price": 4890, "warrantyMonths": 24, "warrantyUntil": null, "warrantySource": "typed", "catalogId": null, "receiptDocumentId": null})
    }

    fn with(key: &str, value: Value) -> Value {
        let mut body = full();
        body[key] = value;
        body
    }

    #[test]
    fn each_validation_message() {
        let message = |body: Value| parse_ownership(&body).unwrap_err();
        assert_eq!(message(with("purchasedAt", json!("10/03/2025"))), "purchasedAt must be a date (YYYY-MM-DD)");
        assert_eq!(message(with("purchasedAt", json!("2025-02-30"))), "purchasedAt must be a date (YYYY-MM-DD)");
        assert_eq!(message(with("warrantyUntil", json!("2027-02-30"))), "warrantyUntil must be a date (YYYY-MM-DD)");
        assert_eq!(message(with("store", json!("x".repeat(121)))), "store must be at most 120 characters");
        assert_eq!(message(with("price", json!(-1))), "price must be a number, 0 or more");
        assert_eq!(message(with("price", json!("4890"))), "price must be a number, 0 or more");
        assert_eq!(message(with("warrantyMonths", json!(601))), "warrantyMonths must be a whole number from 0 to 600");
        assert_eq!(message(with("warrantyMonths", json!(-1))), "warrantyMonths must be a whole number from 0 to 600");
        assert_eq!(message(with("warrantyMonths", json!(1.5))), "warrantyMonths must be a whole number from 0 to 600");
        assert_eq!(message(with("purchasedAt", Value::Null)), "purchasedAt is required when warrantyMonths is given");
        assert_eq!(message(with("purchasedAt", json!(""))), "purchasedAt is required when warrantyMonths is given");
        assert_eq!(message(with("warrantySource", json!("guess"))), "warrantySource must be one of: catalog, receipt, typed");
    }

    #[test]
    fn the_checks_run_in_the_documented_order() {
        let mut body = json!({"purchasedAt": "x", "warrantyUntil": "x", "store": "x".repeat(121), "price": -1, "warrantyMonths": 601, "warrantySource": "x"});
        let order = [
            ("purchasedAt", Value::Null, "purchasedAt must be a date (YYYY-MM-DD)"),
            ("warrantyUntil", Value::Null, "warrantyUntil must be a date (YYYY-MM-DD)"),
            ("store", json!(""), "store must be at most 120 characters"),
            ("price", json!(1), "price must be a number, 0 or more"),
            ("warrantyMonths", json!(12), "warrantyMonths must be a whole number from 0 to 600"),
            ("purchasedAt", json!("2025-03-10"), "purchasedAt is required when warrantyMonths is given"),
            ("warrantySource", json!("catalog"), "warrantySource must be one of: catalog, receipt, typed"),
        ];
        for (key, fixed, message) in order {
            assert_eq!(parse_ownership(&body).unwrap_err(), message);
            body[key] = fixed;
        }
        assert!(parse_ownership(&body).is_ok());
    }

    #[test]
    fn months_win_over_a_sent_end_date_and_no_months_keeps_it() {
        let o = parse_ownership(&with("warrantyUntil", json!("2030-01-01"))).unwrap();
        assert_eq!((o.warranty_months, o.warranty_until.as_deref()), (Some(24), Some("2027-03-10")));
        let mut body = with("warrantyUntil", json!("2030-01-01"));
        body["warrantyMonths"] = Value::Null;
        let o = parse_ownership(&body).unwrap();
        assert_eq!((o.warranty_months, o.warranty_until.as_deref()), (None, Some("2030-01-01")));
        let o = parse_ownership(&json!({"purchasedAt": "2024-01-31", "warrantyMonths": 1.0})).unwrap();
        assert_eq!((o.warranty_months, o.warranty_until.as_deref()), (Some(1), Some("2024-02-29")));
    }

    #[test]
    fn a_missing_field_means_null_or_empty() {
        let o = parse_ownership(&json!({})).unwrap();
        assert_eq!(
            o,
            Ownership {
                purchased_at: None,
                store: String::new(),
                price: None,
                warranty_months: None,
                warranty_until: None,
                warranty_source: "typed".into(),
                catalog_id: None,
                receipt_document_id: None,
                updated_at: 0
            }
        );
        let o = parse_ownership(&json!({"purchasedAt": "", "warrantyUntil": "", "catalogId": "", "receiptDocumentId": "", "store": "  Loja  ", "price": 0})).unwrap();
        assert_eq!((o.purchased_at, o.warranty_until, o.catalog_id, o.receipt_document_id), (None, None, None, None));
        assert_eq!((o.store.as_str(), o.price), ("Loja", Some(0.0)));
        let o = parse_ownership(&json!({"catalogId": "felicity-ivem5048", "receiptDocumentId": "doc1", "warrantySource": "catalog"})).unwrap();
        assert_eq!((o.catalog_id.as_deref(), o.receipt_document_id.as_deref(), o.warranty_source.as_str()), (Some("felicity-ivem5048"), Some("doc1"), "catalog"));
    }

    // ── over HTTP, on a real instance with an in-memory database ──

    fn config() -> Config {
        let mut cfg = Config::default();
        cfg.nundb.url = "ws://127.0.0.1:9".into();
        cfg.server.rule_eval_interval_ms = 3_600_000;
        cfg
    }

    pub(super) fn new_app() -> Arc<App> {
        let cfg = config();
        let live = Publisher::start(cfg.nundb.clone());
        App::start(cfg, Store::open_in_memory().unwrap(), live, None)
    }

    /// An instance in demo mode. Its Library files go to a folder of their own
    /// under the system's temporary one (the demo always keeps them on disk).
    pub(super) fn new_demo_app() -> Arc<App> {
        new_demo_app_in(std::env::temp_dir().join(format!("nunsolar-maint-test-{}", uuid::Uuid::new_v4())))
    }

    /// The same, with the Library files under `dir` (the database stays in memory).
    pub(super) fn new_demo_app_in(dir: std::path::PathBuf) -> Arc<App> {
        let mut cfg = config();
        cfg.demo.enabled = true;
        cfg.server.db_path = dir.join("nunsolar.db");
        let live = Publisher::start(cfg.nundb.clone());
        let demo = crate::demo::DemoRuntime::new(cfg.demo.clone());
        App::start(cfg, Store::open_in_memory().unwrap(), live, Some(demo))
    }

    pub(super) async fn serve(app: Arc<App>) -> String {
        let router = library::router::<()>().merge(super::router()).layer(Extension(app));
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = format!("http://{}", listener.local_addr().unwrap());
        tokio::spawn(async move { axum::serve(listener, router).await.unwrap() });
        url
    }

    pub(super) async fn new_item(http: &reqwest::Client, url: &str) -> String {
        let item: Value = http
            .post(format!("{url}/api/library/items"))
            .json(&json!({"name": "Inversor", "category": "inverter", "brand": "Felicity", "model": "IVEM5048"}))
            .send()
            .await
            .unwrap()
            .json()
            .await
            .unwrap();
        item["id"].as_str().unwrap().to_string()
    }

    pub(super) async fn answer(r: reqwest::Response) -> (u16, Value) {
        (r.status().as_u16(), r.json().await.unwrap())
    }

    /// The API of a running instance, as the tests of the child modules call it.
    pub(super) struct Api {
        pub http: reqwest::Client,
        pub url: String,
    }

    impl Api {
        pub async fn send(&self, method: &str, path: &str, body: Option<Value>) -> (u16, Value) {
            let request = self.http.request(method.parse().unwrap(), format!("{}{path}", self.url));
            let response = match body {
                Some(body) => request.json(&body).send().await.unwrap(),
                None => request.send().await.unwrap(),
            };
            let status = response.status().as_u16();
            if status == 204 {
                return (status, Value::Null);
            }
            (status, response.json().await.unwrap())
        }
        pub async fn get(&self, path: &str) -> (u16, Value) {
            self.send("GET", path, None).await
        }
        pub async fn post(&self, path: &str, body: Value) -> (u16, Value) {
            self.send("POST", path, Some(body)).await
        }
        pub async fn put(&self, path: &str, body: Value) -> (u16, Value) {
            self.send("PUT", path, Some(body)).await
        }
        pub async fn delete(&self, path: &str) -> (u16, Value) {
            self.send("DELETE", path, None).await
        }
        pub async fn item(&self, id: &str) -> Value {
            self.get(&format!("/api/maintenance/items/{id}")).await.1
        }
    }

    /// A running instance (also returned, to reach its database), its API and the house's today.
    pub(super) async fn start() -> (Arc<App>, Api, NaiveDate) {
        let app = new_app();
        let today = today(&app);
        let url = serve(app.clone()).await;
        (app, Api { http: reqwest::Client::new(), url }, today)
    }

    pub(super) fn day(date: NaiveDate, plus: i64) -> String {
        format_date(date + chrono::Duration::days(plus))
    }

    pub(super) fn ids(list: &Value) -> Vec<&str> {
        list.as_array().unwrap().iter().map(|v| v["id"].as_str().unwrap()).collect()
    }

    fn fake_model(app: &App, reply: &'static str) -> Arc<Mutex<Vec<&'static str>>> {
        let asked = Arc::new(Mutex::new(vec![]));
        let log = asked.clone();
        let call: receipt::ModelCall = Arc::new(move |req: receipt::ModelRequest| {
            log.lock().unwrap().push(req.provider);
            Box::pin(async move { Ok(reply.to_string()) })
        });
        *state(app).model.lock().unwrap() = Some(call);
        asked
    }

    #[tokio::test]
    async fn an_item_with_nothing_saved_then_put_and_get_round_trip() {
        let app = new_app();
        let url = serve(app.clone()).await;
        let http = reqwest::Client::new();
        let id = new_item(&http, &url).await;
        let (status, body) = answer(http.get(format!("{url}/api/maintenance/items/{id}")).send().await.unwrap()).await;
        assert_eq!(status, 200);
        let house_day = format_date(today(&app));
        assert_eq!(body, json!({"itemId": id, "today": house_day, "ownership": null, "warranty": {"until": null, "daysLeft": null, "status": "none"}, "tasks": [], "logs": []}));

        let mut sent = full();
        sent["store"] = json!("  Loja Solar Exemplo ");
        sent["warrantySource"] = json!("receipt");
        sent["warrantyUntil"] = json!("2030-01-01");
        let (status, saved) = answer(http.put(format!("{url}/api/maintenance/items/{id}/ownership")).json(&sent).send().await.unwrap()).await;
        assert_eq!(status, 200);
        let o = &saved["ownership"];
        assert_eq!(
            (&o["purchasedAt"], &o["store"], &o["price"], &o["warrantyMonths"], &o["warrantyUntil"], &o["warrantySource"], &o["catalogId"], &o["receiptDocumentId"]),
            (&json!("2025-03-10"), &json!("Loja Solar Exemplo"), &json!(4890.0), &json!(24), &json!("2027-03-10"), &json!("receipt"), &Value::Null, &Value::Null)
        );
        assert!(o["updatedAt"].as_i64().unwrap() > 1_700_000_000_000);
        let days_left = (d("2027-03-10") - today(&app)).num_days();
        assert_eq!(saved["warranty"]["until"], json!("2027-03-10"));
        assert_eq!(saved["warranty"]["daysLeft"], json!(days_left));
        assert_eq!((&saved["itemId"], &saved["today"], &saved["tasks"], &saved["logs"]), (&json!(id), &json!(house_day), &json!([]), &json!([])));
        let (status, got) = answer(http.get(format!("{url}/api/maintenance/items/{id}")).send().await.unwrap()).await;
        assert_eq!((status, got), (200, saved));

        // A full replace: what is not sent is cleared.
        let (_, cleared) = answer(http.put(format!("{url}/api/maintenance/items/{id}/ownership")).json(&json!({"store": "Outra loja"})).send().await.unwrap()).await;
        assert_eq!(cleared["ownership"]["purchasedAt"], Value::Null);
        assert_eq!(cleared["ownership"]["warrantySource"], json!("typed"));
        assert_eq!(cleared["warranty"], json!({"until": null, "daysLeft": null, "status": "none"}));
    }

    #[tokio::test]
    async fn a_bad_body_is_a_400_with_the_message_and_saves_nothing() {
        let app = new_app();
        let url = serve(app.clone()).await;
        let http = reqwest::Client::new();
        let id = new_item(&http, &url).await;
        let (status, body) = answer(http.put(format!("{url}/api/maintenance/items/{id}/ownership")).json(&with("purchasedAt", json!("2025-02-30"))).send().await.unwrap()).await;
        assert_eq!((status, body), (400, json!({"error": "purchasedAt must be a date (YYYY-MM-DD)"})));
        for broken in ["{bad json", "", "[]", "\"2025-03-10\""] {
            let r = http.put(format!("{url}/api/maintenance/items/{id}/ownership")).header("content-type", "application/json").body(broken).send().await.unwrap();
            assert_eq!(answer(r).await, (400, json!({"error": "Bad Request"})), "{broken}");
        }
        let (_, got) = answer(http.get(format!("{url}/api/maintenance/items/{id}")).send().await.unwrap()).await;
        assert_eq!(got["ownership"], Value::Null);
    }

    #[tokio::test]
    async fn an_unknown_item_is_a_404_on_get_put_and_receipt() {
        let app = new_app();
        let asked = fake_model(&app, "{}");
        let url = serve(app).await;
        let http = reqwest::Client::new();
        let missing = json!({"error": "Item not found"});
        assert_eq!(answer(http.get(format!("{url}/api/maintenance/items/nope")).send().await.unwrap()).await, (404, missing.clone()));
        assert_eq!(answer(http.put(format!("{url}/api/maintenance/items/nope/ownership")).json(&full()).send().await.unwrap()).await, (404, missing.clone()));
        assert_eq!(answer(http.post(format!("{url}/api/maintenance/items/nope/receipt?filename=nota.png")).body(vec![1u8, 2, 3]).send().await.unwrap()).await, (404, missing));
        assert!(asked.lock().unwrap().is_empty());
    }

    #[tokio::test]
    async fn deleting_the_library_item_removes_its_ownership_row() {
        let app = new_app();
        let url = serve(app.clone()).await;
        let http = reqwest::Client::new();
        let (id, other) = (new_item(&http, &url).await, new_item(&http, &url).await);
        for item in [&id, &other] {
            assert_eq!(http.put(format!("{url}/api/maintenance/items/{item}/ownership")).json(&full()).send().await.unwrap().status(), 200);
        }
        let rows = |item: &str| app.store.with_conn(|c| c.query_row("SELECT COUNT(*) FROM maint_ownership WHERE item_id = ?", [item], |r| r.get::<_, i64>(0))).unwrap();
        assert_eq!((rows(&id), rows(&other)), (1, 1));
        assert_eq!(http.delete(format!("{url}/api/library/items/{id}")).send().await.unwrap().status(), 204);
        assert_eq!((rows(&id), rows(&other)), (0, 1));
        assert_eq!(http.get(format!("{url}/api/maintenance/items/{id}")).send().await.unwrap().status(), 404);
    }

    #[tokio::test]
    async fn deleting_an_item_works_when_maintenance_was_never_used() {
        let app = new_app();
        let url = serve(app).await;
        let http = reqwest::Client::new();
        let id = new_item(&http, &url).await;
        assert_eq!(http.delete(format!("{url}/api/library/items/{id}")).send().await.unwrap().status(), 204);
    }

    #[tokio::test]
    async fn the_receipt_route_checks_the_file_then_answers_what_the_model_found() {
        let app = new_app();
        let asked = fake_model(&app, r#"{"purchasedAt":"2025-03-10","store":"Loja Solar Exemplo","price":4890.0,"warrantyMonths":24,"warrantyUntil":null}"#);
        let url = serve(app.clone()).await;
        let http = reqwest::Client::new();
        let id = new_item(&http, &url).await;
        let post = |query: &str, body: Vec<u8>| http.post(format!("{url}/api/maintenance/items/{id}/receipt{query}")).body(body).send();
        let png = vec![0x89u8, 0x50, 0x4e, 0x47];
        assert_eq!(answer(post("", png.clone()).await.unwrap()).await, (400, json!({"error": "filename is required"})));
        assert_eq!(answer(post("?filename=", png.clone()).await.unwrap()).await, (400, json!({"error": "filename is required"})));
        let unsupported = json!({"error": "Unsupported file type — use PDF, PNG, JPG or WEBP"});
        assert_eq!(answer(post("?filename=nota.docx", png.clone()).await.unwrap()).await, (400, unsupported.clone()));
        assert_eq!(answer(post("?filename=nota", png.clone()).await.unwrap()).await, (400, unsupported));
        assert_eq!(answer(post("?filename=nota.png", vec![]).await.unwrap()).await, (400, json!({"error": "Empty file"})));
        let too_large = json!({"error": "File is larger than 20 MB"});
        assert_eq!(answer(post("?filename=nota.png", vec![0u8; receipt::MAX_BYTES + 1]).await.unwrap()).await, (413, too_large.clone()));
        assert_eq!(answer(post("?filename=nota.png", vec![0u8; receipt::MAX_BYTES + 4096]).await.unwrap()).await, (413, too_large));
        assert!(asked.lock().unwrap().is_empty(), "no model is asked about a refused file");

        let (status, body) = answer(post("?filename=nota.PNG", png).await.unwrap()).await;
        assert_eq!(status, 200);
        assert_eq!(
            body,
            json!({"provider": "ollama", "fields": {"purchasedAt": "2025-03-10", "store": "Loja Solar Exemplo", "price": 4890.0, "warrantyMonths": 24, "warrantyUntil": null}})
        );
        assert_eq!(*asked.lock().unwrap(), ["ollama"]);
        // Reading saves nothing.
        let (_, got) = answer(http.get(format!("{url}/api/maintenance/items/{id}")).send().await.unwrap()).await;
        assert_eq!(got["ownership"], Value::Null);
        let docs: Value = http.get(format!("{url}/api/library/items/{id}")).send().await.unwrap().json().await.unwrap();
        assert_eq!(docs["documents"], json!([]));
    }
}

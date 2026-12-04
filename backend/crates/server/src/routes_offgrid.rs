//! Off-grid Start (the planner's game for people who have only their bills):
//! city search, the real weather of past months, reading bills with the
//! configured model, and the saved plan.
//!
//! - `GET  /api/planner/geocode?q=&lang=`: Open-Meteo geocoding (free, no key).
//! - `GET  /api/planner/climate?lat=&lon=&from=YYYY-MM&to=YYYY-MM`: the
//!   Open-Meteo archive, cached per month for good (past weather does not change).
//! - `POST /api/planner/bills/read?filename=`: a bill photo or PDF in the body;
//!   answers the months it lists. Saves nothing.
//! - `GET/PUT /api/planner/offgrid`: the plan, in the `offgrid_plan` setting.

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::Duration;

use axum::body::Bytes;
use axum::extract::{DefaultBodyLimit, Query};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::routing::{get, post};
use axum::{Extension, Json, Router};
use chrono::{Datelike, Duration as Days, NaiveDate, Utc};
use futures_util::future::BoxFuture;
use nunsolar_store::Store;
use rusqlite::{params, OptionalExtension};
use serde::Deserialize;
use serde_json::{json, Value};

use crate::app::App;
use crate::routes_dashboard::{forecast_upsert, Fetch};
use crate::routes_library::llm;

type Ext = Extension<Arc<App>>;

const MAX_BILL_BYTES: usize = 10 * 1024 * 1024;
const MAX_PLAN_BYTES: usize = 512 * 1024;
const MAX_MONTHS: usize = 36;
/// The archive is a few days behind today.
const ARCHIVE_LAG_DAYS: i64 = 6;

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
        .route("/api/planner/geocode", get(geocode))
        .route("/api/planner/climate", get(climate))
        .route("/api/planner/bills/read", post(read_bill).layer(DefaultBodyLimit::max(MAX_BILL_BYTES + 1024)))
        .route("/api/planner/offgrid", get(get_plan).put(put_plan).layer(DefaultBodyLimit::max(MAX_PLAN_BYTES + 1024)))
}

fn err(status: u16, msg: impl Into<String>) -> Response {
    (StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), Json(json!({"error": msg.into()}))).into_response()
}

fn http_fetch(timeout: Duration) -> impl Fn(String) -> BoxFuture<'static, Result<Value, String>> + Send + Sync {
    let http = reqwest::Client::builder().timeout(timeout).build().expect("http client");
    move |url: String| -> BoxFuture<'static, Result<Value, String>> {
        let http = http.clone();
        Box::pin(async move {
            let res = http.get(&url).send().await.map_err(|e| e.to_string())?;
            if !res.status().is_success() {
                return Err(format!("HTTP {}", res.status().as_u16()));
            }
            res.json::<Value>().await.map_err(|e| e.to_string())
        })
    }
}

// ── Geocode ──────────────────────────────────────────────────────────────

#[derive(Deserialize)]
struct GeoQuery {
    q: Option<String>,
    lang: Option<String>,
}

/// Open-Meteo geocoding answer → `[{name, admin, country, lat, lon}]`.
pub fn geocode_results(data: &Value) -> Value {
    let list = data.get("results").and_then(Value::as_array).cloned().unwrap_or_default();
    Value::Array(
        list.iter()
            .filter_map(|r| {
                Some(json!({
                    "name": r.get("name")?.as_str()?,
                    "admin": r.get("admin1").and_then(Value::as_str).unwrap_or(""),
                    "country": r.get("country").and_then(Value::as_str).unwrap_or(""),
                    "lat": r.get("latitude")?.as_f64()?,
                    "lon": r.get("longitude")?.as_f64()?,
                }))
            })
            .collect(),
    )
}

async fn geocode(Extension(app): Ext, Query(q): Query<GeoQuery>) -> Response {
    let name = q.q.unwrap_or_default().trim().to_string();
    if name.chars().count() < 2 {
        return err(400, "Type at least 2 letters of the city");
    }
    if app.is_demo() {
        return Json(json!([{"name": "Nova Lima", "admin": "Minas Gerais", "country": "Brasil", "lat": -19.98, "lon": -43.85}])).into_response();
    }
    let lang = match q.lang.as_deref() {
        Some(l) if l.to_lowercase().starts_with("pt") => "pt",
        _ => "en",
    };
    let Ok(url) = reqwest::Url::parse_with_params(
        "https://geocoding-api.open-meteo.com/v1/search",
        &[("name", name.as_str()), ("count", "6"), ("language", lang), ("format", "json")],
    ) else {
        return err(400, "Invalid city name");
    };
    let fetch = http_fetch(Duration::from_secs(10));
    match fetch(url.to_string()).await {
        Ok(data) => Json(geocode_results(&data)).into_response(),
        Err(e) => err(502, format!("City search is not available right now ({e})")),
    }
}

// ── Climate ──────────────────────────────────────────────────────────────

#[derive(Deserialize)]
struct ClimateQuery {
    lat: Option<f64>,
    lon: Option<f64>,
    from: Option<String>,
    to: Option<String>,
}

fn parse_month(s: &str) -> Option<NaiveDate> {
    NaiveDate::parse_from_str(&format!("{}-01", s.trim()), "%Y-%m-%d").ok()
}

fn month_key(d: NaiveDate) -> String {
    format!("{:04}-{:02}", d.year(), d.month())
}

fn next_month(d: NaiveDate) -> NaiveDate {
    if d.month() == 12 {
        NaiveDate::from_ymd_opt(d.year() + 1, 1, 1).expect("date")
    } else {
        NaiveDate::from_ymd_opt(d.year(), d.month() + 1, 1).expect("date")
    }
}

fn month_end(d: NaiveDate) -> NaiveDate {
    next_month(d) - Days::days(1)
}

/// Inclusive list of months, oldest first.
pub fn months_between(from: NaiveDate, to: NaiveDate) -> Vec<NaiveDate> {
    let mut out = vec![];
    let mut m = NaiveDate::from_ymd_opt(from.year(), from.month(), 1).expect("date");
    while m <= to && out.len() <= MAX_MONTHS {
        out.push(m);
        m = next_month(m);
    }
    out
}

/// Archive daily answer → one object per day, radiation in kWh/m² (MJ/m² ÷ 3.6).
pub fn archive_days(data: &Value) -> Vec<Value> {
    let daily = data.get("daily").cloned().unwrap_or(Value::Null);
    let col = |k: &str| daily.get(k).and_then(Value::as_array).cloned().unwrap_or_default();
    let (dates, sun, shine, cloud, rain, temp) =
        (col("time"), col("shortwave_radiation_sum"), col("sunshine_duration"), col("cloud_cover_mean"), col("precipitation_sum"), col("temperature_2m_mean"));
    let at = |v: &Vec<Value>, i: usize| v.get(i).and_then(Value::as_f64);
    dates
        .iter()
        .enumerate()
        .filter_map(|(i, d)| {
            let date = d.as_str()?;
            let mj = at(&sun, i)?;
            Some(json!({
                "date": date,
                "sunKwhM2": (mj / 3.6 * 100.0).round() / 100.0,
                "sunshineHours": at(&shine, i).map(|s| (s / 3600.0 * 10.0).round() / 10.0),
                "cloudCover": at(&cloud, i),
                "rainMm": at(&rain, i),
                "tempC": at(&temp, i),
            }))
        })
        .collect()
}

fn f(v: &Value, k: &str) -> Option<f64> {
    v.get(k).and_then(Value::as_f64)
}

/// Monthly averages, cloudy days (below 60 % of the period's average sun) and the
/// longest run of them.
pub fn summarize(days: &[Value]) -> Value {
    let suns: Vec<f64> = days.iter().filter_map(|d| f(d, "sunKwhM2")).collect();
    let avg = if suns.is_empty() { 0.0 } else { suns.iter().sum::<f64>() / suns.len() as f64 };
    let cloudy = |d: &Value| f(d, "sunKwhM2").is_some_and(|s| s < avg * 0.6);
    let mut by_month: BTreeMap<String, Vec<&Value>> = BTreeMap::new();
    for d in days {
        if let Some(date) = d.get("date").and_then(Value::as_str) {
            by_month.entry(date.chars().take(7).collect()).or_default().push(d);
        }
    }
    let mean = |ds: &[&Value], k: &str| {
        let xs: Vec<f64> = ds.iter().filter_map(|d| f(d, k)).collect();
        (!xs.is_empty()).then(|| (xs.iter().sum::<f64>() / xs.len() as f64 * 10.0).round() / 10.0)
    };
    let months: Vec<Value> = by_month
        .iter()
        .map(|(m, ds)| {
            json!({
                "month": m,
                "days": ds.len(),
                "avgSunKwhM2": mean(ds, "sunKwhM2"),
                "sunshineHours": mean(ds, "sunshineHours"),
                "cloudCover": mean(ds, "cloudCover"),
                "tempC": mean(ds, "tempC"),
                "rainMm": (ds.iter().filter_map(|d| f(d, "rainMm")).sum::<f64>() * 10.0).round() / 10.0,
                "cloudyDays": ds.iter().filter(|d| cloudy(d)).count(),
            })
        })
        .collect();
    let (mut best, mut run, mut best_end) = (0usize, 0usize, 0usize);
    for (i, d) in days.iter().enumerate() {
        if cloudy(d) {
            run += 1;
            if run > best {
                best = run;
                best_end = i;
            }
        } else {
            run = 0;
        }
    }
    let date_at = |i: usize| days.get(i).and_then(|d| d.get("date")).cloned().unwrap_or(Value::Null);
    let streak = if best == 0 { Value::Null } else { json!({"days": best, "from": date_at(best_end + 1 - best), "to": date_at(best_end)}) };
    json!({"avgSunKwhM2": (avg * 100.0).round() / 100.0, "months": months, "worstCloudyStreak": streak})
}

fn cache_kind(lat: f64, lon: f64) -> String {
    format!("climate:{lat:.2},{lon:.2}")
}

fn cached_month(store: &Store, kind: &str, month: &str) -> Option<Vec<Value>> {
    store
        .with_conn(|c| {
            c.query_row("SELECT data FROM forecast_cache WHERE type = ?1 AND date = ?2", params![kind, month], |r| r.get::<_, String>(0)).optional()
        })
        .ok()
        .flatten()
        .and_then(|s| serde_json::from_str::<Vec<Value>>(&s).ok())
}

/// The days of the months asked for, from the cache or one archive request
/// for the missing ones. Only complete past months are cached.
pub async fn climate_days(store: &Store, lat: f64, lon: f64, months: &[NaiveDate], today: NaiveDate, fetch: Fetch<'_>) -> Result<(Vec<Value>, Vec<String>), String> {
    let kind = cache_kind(lat, lon);
    let last_available = today - Days::days(ARCHIVE_LAG_DAYS);
    let mut have: BTreeMap<String, Vec<Value>> = BTreeMap::new();
    let mut missing: Vec<NaiveDate> = vec![];
    let mut unavailable: Vec<String> = vec![];
    for m in months {
        if *m > last_available {
            unavailable.push(month_key(*m));
        } else if let Some(days) = cached_month(store, &kind, &month_key(*m)) {
            have.insert(month_key(*m), days);
        } else {
            missing.push(*m);
        }
    }
    if let (Some(first), Some(last)) = (missing.first(), missing.last()) {
        let end = month_end(*last).min(last_available);
        let url = format!(
            "https://archive-api.open-meteo.com/v1/archive?latitude={lat:.4}&longitude={lon:.4}&start_date={first}&end_date={end}&daily=shortwave_radiation_sum%2Csunshine_duration%2Ccloud_cover_mean%2Cprecipitation_sum%2Ctemperature_2m_mean&timezone=auto"
        );
        let data = fetch(url).await?;
        let mut fetched: BTreeMap<String, Vec<Value>> = BTreeMap::new();
        for d in archive_days(&data) {
            let m: String = d["date"].as_str().unwrap_or("").chars().take(7).collect();
            fetched.entry(m).or_default().push(d);
        }
        for m in &missing {
            let key = month_key(*m);
            if let Some(days) = fetched.remove(&key) {
                if month_end(*m) <= last_available {
                    forecast_upsert(store, &kind, &key, &Value::Array(days.clone()).to_string());
                }
                have.insert(key, days);
            }
        }
    }
    Ok((have.into_values().flatten().collect(), unavailable))
}

/// A sunny, slightly random year for demo homes (no network).
fn demo_days(months: &[NaiveDate]) -> Vec<Value> {
    months
        .iter()
        .flat_map(|m| {
            let mut d = *m;
            let mut out = vec![];
            while d <= month_end(*m) {
                let n = d.ordinal() as f64;
                let season = 5.0 + 1.2 * (n / 365.0 * std::f64::consts::TAU).cos();
                let cloudy = (d.day() * 7 + d.month() * 3) % 11 == 0;
                let sun = if cloudy { season * 0.3 } else { season };
                out.push(json!({"date": d.to_string(), "sunKwhM2": (sun * 100.0).round() / 100.0, "sunshineHours": (sun * 1.6 * 10.0).round() / 10.0, "cloudCover": if cloudy { 90.0 } else { 30.0 }, "rainMm": if cloudy { 12.0 } else { 0.0 }, "tempC": 22.0}));
                d += Days::days(1);
            }
            out
        })
        .collect()
}

async fn climate(Extension(app): Ext, Query(q): Query<ClimateQuery>) -> Response {
    let (Some(lat), Some(lon)) = (q.lat, q.lon) else { return err(400, "lat and lon are required") };
    if !(-90.0..=90.0).contains(&lat) || !(-180.0..=180.0).contains(&lon) {
        return err(400, "lat or lon out of range");
    }
    let (Some(from), Some(to)) = (q.from.as_deref().and_then(parse_month), q.to.as_deref().and_then(parse_month)) else {
        return err(400, "from and to must be months like 2025-01");
    };
    if from > to {
        return err(400, "from must not be after to");
    }
    let months = months_between(from, to);
    if months.len() > MAX_MONTHS {
        return err(400, format!("At most {MAX_MONTHS} months"));
    }
    let today = Utc::now().date_naive();
    let (days, unavailable) = if app.is_demo() {
        (demo_days(&months), vec![])
    } else {
        let fetch = http_fetch(Duration::from_secs(30));
        match climate_days(&app.store, lat, lon, &months, today, &fetch).await {
            Ok(r) => r,
            Err(e) => return err(502, format!("The weather history is not available right now ({e})")),
        }
    };
    let mut body = summarize(&days);
    body["lat"] = json!(lat);
    body["lon"] = json!(lon);
    body["days"] = Value::Array(days);
    body["unavailableMonths"] = json!(unavailable);
    Json(body).into_response()
}

// ── Bills ────────────────────────────────────────────────────────────────

#[derive(Deserialize)]
struct BillQuery {
    filename: Option<String>,
}

const BILL_SYSTEM: &str = "You read electricity bills (often Brazilian: CEMIG, Enel, Light, Copel, CPFL…). \
Answer ONLY with JSON. Read the consumption history table (\"Histórico de consumo\", kWh per month) and the current month. \
months: every month you can read, as {\"month\":\"YYYY-MM\",\"kwh\":number,\"paid\":number or null}; paid is the amount of that month's bill only when printed. \
tariff: the price per kWh with taxes if printed (total ÷ kWh), else null. \
phase: \"mono\", \"bi\" or \"tri\" from \"monofásico/bifásico/trifásico\" (or the connection type), else null. \
utility: the company name, else null. Never invent numbers; leave out what you cannot read.";

fn bill_schema() -> Value {
    json!({
        "type": "object",
        "properties": {
            "months": {"type": "array", "items": {"type": "object", "properties": {
                "month": {"type": "string"}, "kwh": {"type": "number"}, "paid": {"type": ["number", "null"]}
            }, "required": ["month", "kwh"]}},
            "tariff": {"type": ["number", "null"]},
            "phase": {"type": ["string", "null"]},
            "utility": {"type": ["string", "null"]}
        },
        "required": ["months"]
    })
}

/// Months like "2025-03", "03/2025", "MAR/25" or "mar 2025" → "2025-03".
pub fn normalize_month(s: &str) -> Option<String> {
    let s = s.trim().to_lowercase();
    if let Some(d) = parse_month(&s) {
        return Some(month_key(d));
    }
    const NAMES: [&[&str]; 12] = [
        &["jan"],
        &["fev", "feb"],
        &["mar"],
        &["abr", "apr"],
        &["mai", "may"],
        &["jun"],
        &["jul"],
        &["ago", "aug"],
        &["set", "sep"],
        &["out", "oct"],
        &["nov"],
        &["dez", "dec"],
    ];
    let parts: Vec<&str> = s.split(|c: char| c == '/' || c == '-' || c == ' ' || c == '.').filter(|p| !p.is_empty()).collect();
    let [a, b] = parts.as_slice() else { return None };
    let month = a.parse::<u32>().ok().filter(|m| (1..=12).contains(m)).or_else(|| NAMES.iter().position(|n| n.iter().any(|p| a.starts_with(p))).map(|i| i as u32 + 1))?;
    let year = b.parse::<i32>().ok().map(|y| if y < 100 { 2000 + y } else { y }).filter(|y| (2000..=2100).contains(y))?;
    Some(format!("{year:04}-{month:02}"))
}

fn grid_min_for(phase: &str) -> Option<f64> {
    match phase {
        "mono" => Some(30.0),
        "bi" => Some(50.0),
        "tri" => Some(100.0),
        _ => None,
    }
}

/// The model's answer → checked months (sorted, merged), tariff, phase and grid minimum.
pub fn parse_bill_answer(text: &str) -> Result<Value, String> {
    let start = text.find('{').ok_or("The model did not answer JSON")?;
    let end = text.rfind('}').ok_or("The model did not answer JSON")?;
    let v: Value = serde_json::from_str(&text[start..=end]).map_err(|_| "The model did not answer valid JSON".to_string())?;
    let mut warnings: Vec<String> = vec![];
    let mut months: BTreeMap<String, (f64, Option<f64>)> = BTreeMap::new();
    for m in v.get("months").and_then(Value::as_array).cloned().unwrap_or_default() {
        let raw = m.get("month").and_then(Value::as_str).unwrap_or("");
        let Some(key) = normalize_month(raw) else {
            warnings.push(format!("Skipped a month that could not be read: \"{raw}\""));
            continue;
        };
        let Some(kwh) = m.get("kwh").and_then(Value::as_f64).filter(|k| (0.0..=100_000.0).contains(k)) else {
            warnings.push(format!("Skipped {key}: kWh not readable"));
            continue;
        };
        let paid = m.get("paid").and_then(Value::as_f64).filter(|p| *p > 0.0);
        months.entry(key).and_modify(|e| { if e.1.is_none() { e.1 = paid; } }).or_insert((kwh, paid));
    }
    if months.is_empty() {
        return Err("No months could be read from this bill. Type them instead.".into());
    }
    let phase = v.get("phase").and_then(Value::as_str).map(|p| p.trim().to_lowercase()).filter(|p| ["mono", "bi", "tri"].contains(&p.as_str()));
    let tariff = v.get("tariff").and_then(Value::as_f64).filter(|t| *t > 0.0 && *t < 50.0);
    Ok(json!({
        "months": months.iter().map(|(m, (k, p))| json!({"month": m, "kwh": k, "paid": p})).collect::<Vec<_>>(),
        "tariff": tariff,
        "phase": phase,
        "gridMinKwh": phase.as_deref().and_then(grid_min_for),
        "utility": v.get("utility").and_then(Value::as_str).filter(|u| !u.trim().is_empty()),
        "warnings": warnings,
    }))
}

fn image_type(ext: &str) -> Option<&'static str> {
    match ext {
        "png" => Some("image/png"),
        "jpg" | "jpeg" => Some("image/jpeg"),
        "webp" => Some("image/webp"),
        "pdf" => Some("application/pdf"),
        _ => None,
    }
}

async fn pdf_text(path: &std::path::Path) -> Option<String> {
    let out = tokio::time::timeout(Duration::from_secs(30), tokio::process::Command::new("pdftotext").args(["-layout", "-enc", "UTF-8"]).arg(path).arg("-").output()).await.ok()?.ok()?;
    out.status.success().then(|| String::from_utf8_lossy(&out.stdout).to_string())
}

async fn pdf_first_page(path: &std::path::Path) -> Result<Vec<u8>, String> {
    let base = std::env::temp_dir().join(format!("nunsolar-bill-{}", uuid::Uuid::new_v4()));
    let out = tokio::process::Command::new("pdftoppm")
        .args(["-png", "-f", "1", "-l", "1", "-singlefile", "-scale-to", "1800"])
        .arg(path)
        .arg(&base)
        .output()
        .await
        .map_err(|e| format!("pdftoppm is not available ({e}): install poppler-utils"))?;
    if !out.status.success() {
        return Err("That PDF could not be read".into());
    }
    let png = std::path::PathBuf::from(format!("{}.png", base.display()));
    let bytes = tokio::fs::read(&png).await.map_err(|e| e.to_string())?;
    let _ = tokio::fs::remove_file(&png).await;
    Ok(bytes)
}

async fn read_bill(Extension(app): Ext, Query(q): Query<BillQuery>, body: Bytes) -> Response {
    let filename = q.filename.unwrap_or_default();
    let ext = filename.rsplit_once('.').map(|(_, e)| e.to_lowercase()).unwrap_or_default();
    let Some(mime) = image_type(&ext) else { return err(400, "Send a photo (.jpg, .png, .webp) or a .pdf of the bill") };
    if body.is_empty() {
        return err(400, "The file is empty");
    }
    if body.len() > MAX_BILL_BYTES {
        return err(413, "File too large (max 10 MB)");
    }
    if mime == "application/pdf" && !body.starts_with(b"%PDF") {
        return err(400, "That file is not a valid PDF");
    }
    let settings = llm::settings(&app);
    let provider = settings.provider.clone();
    if provider == "claude" && settings.api_key.is_empty() {
        return err(503, "Could not find the monthly history in this bill. Type the months below (Claude or a local Ollama model, set up in Settings, can read harder bills).");
    }
    let mut prompt = String::from("Read this electricity bill.");
    let mut image: Option<llm::Image> = None;
    if mime == "application/pdf" {
        let path = std::env::temp_dir().join(format!("nunsolar-bill-{}.pdf", uuid::Uuid::new_v4()));
        if let Err(e) = tokio::fs::write(&path, &body).await {
            return err(500, e.to_string());
        }
        let text = pdf_text(&path).await.unwrap_or_default();
        if text.split_whitespace().count() > 40 {
            prompt = format!("Read this electricity bill (its text, from the PDF):\n\n{}", text.chars().take(12_000).collect::<String>());
        } else {
            match pdf_first_page(&path).await {
                Ok(png) => image = Some(llm::Image { bytes: png, media_type: "image/png".into() }),
                Err(e) => {
                    let _ = tokio::fs::remove_file(&path).await;
                    return err(400, e);
                }
            }
        }
        let _ = tokio::fs::remove_file(&path).await;
    } else {
        image = Some(llm::Image { bytes: body.to_vec(), media_type: mime.into() });
    }
    let local = provider == "ollama";
    let answer = llm::ask(
        &settings,
        llm::AskArgs {
            provider: &provider,
            system: BILL_SYSTEM,
            prompt: &prompt,
            max_tokens: 2000,
            timeout: Duration::from_secs(if local { 300 } else { 90 }),
            image: image.as_ref(),
            schema: Some(bill_schema()),
            keep_alive: "10m",
        },
    )
    .await;
    match answer {
        Ok(text) => match parse_bill_answer(&text) {
            Ok(v) => Json(v).into_response(),
            Err(e) => err(422, e),
        },
        Err(e) => err(502, format!("Could not read the bill: {e}")),
    }
}

// ── Plan ─────────────────────────────────────────────────────────────────

async fn get_plan(Extension(app): Ext) -> Response {
    let s = app.store.settings().unwrap_or_default();
    let plan = s.get("offgrid_plan").and_then(|p| serde_json::from_str::<Value>(p).ok()).unwrap_or(json!({}));
    Json(json!({"plan": plan})).into_response()
}

async fn put_plan(Extension(app): Ext, body: Bytes) -> Response {
    if body.len() > MAX_PLAN_BYTES {
        return err(413, "Plan too large");
    }
    let Ok(v) = serde_json::from_slice::<Value>(&body) else { return err(400, "The plan must be JSON") };
    let plan = v.get("plan").cloned().unwrap_or(v);
    if !plan.is_object() {
        return err(400, "The plan must be an object");
    }
    let mut entries = BTreeMap::new();
    entries.insert("offgrid_plan".to_string(), plan.to_string());
    match app.store.set_settings(&entries) {
        Ok(()) => Json(json!({"ok": true})).into_response(),
        Err(e) => {
            tracing::error!("offgrid plan: {e:#}");
            err(500, "Could not save the plan")
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};

    fn archive(dates: &[&str], mj: f64) -> Value {
        json!({"daily": {
            "time": dates,
            "shortwave_radiation_sum": dates.iter().map(|_| mj).collect::<Vec<_>>(),
            "sunshine_duration": dates.iter().map(|_| 36000.0).collect::<Vec<_>>(),
            "cloud_cover_mean": dates.iter().map(|_| 20.0).collect::<Vec<_>>(),
            "precipitation_sum": dates.iter().map(|_| 1.5).collect::<Vec<_>>(),
            "temperature_2m_mean": dates.iter().map(|_| 21.0).collect::<Vec<_>>(),
        }})
    }

    fn d(s: &str) -> NaiveDate {
        NaiveDate::parse_from_str(s, "%Y-%m-%d").unwrap()
    }

    #[test]
    fn archive_days_convert_megajoules_to_peak_sun_hours() {
        let days = archive_days(&archive(&["2025-01-01", "2025-01-02"], 18.0));
        assert_eq!(days.len(), 2);
        assert_eq!(days[0]["sunKwhM2"], json!(5.0));
        assert_eq!(days[0]["sunshineHours"], json!(10.0));
    }

    #[test]
    fn summary_counts_cloudy_days_and_the_worst_streak() {
        let mut days = archive_days(&archive(&["2025-01-30", "2025-01-31", "2025-02-01", "2025-02-02", "2025-02-03"], 18.0));
        for i in [1, 2, 3] {
            days[i]["sunKwhM2"] = json!(0.5);
        }
        let s = summarize(&days);
        assert_eq!(s["months"].as_array().unwrap().len(), 2);
        assert_eq!(s["months"][0]["cloudyDays"], json!(1));
        assert_eq!(s["months"][1]["cloudyDays"], json!(2));
        assert_eq!(s["worstCloudyStreak"], json!({"days": 3, "from": "2025-01-31", "to": "2025-02-02"}));
    }

    #[test]
    fn months_between_is_inclusive() {
        let ms: Vec<String> = months_between(d("2024-11-01"), d("2025-02-01")).into_iter().map(month_key).collect();
        assert_eq!(ms, vec!["2024-11", "2024-12", "2025-01", "2025-02"]);
    }

    #[tokio::test]
    async fn climate_fetches_missing_months_once_then_reads_the_cache() {
        let store = Store::open_in_memory().unwrap();
        let calls = Arc::new(AtomicUsize::new(0));
        let urls = Arc::new(std::sync::Mutex::new(vec![]));
        let (c2, u2) = (calls.clone(), urls.clone());
        let fetch = move |url: String| -> BoxFuture<'static, Result<Value, String>> {
            c2.fetch_add(1, Ordering::SeqCst);
            u2.lock().unwrap().push(url);
            let dates: Vec<String> = (1..=31).map(|i| format!("2025-01-{i:02}")).chain((1..=28).map(|i| format!("2025-02-{i:02}"))).collect();
            let refs: Vec<&str> = dates.iter().map(String::as_str).collect();
            let v = archive(&refs, 18.0);
            Box::pin(async move { Ok(v) })
        };
        let months = months_between(d("2025-01-01"), d("2025-02-01"));
        let today = d("2025-06-01");
        let (days, unavailable) = climate_days(&store, -19.98, -43.85, &months, today, &fetch).await.unwrap();
        assert_eq!((days.len(), unavailable.len()), (59, 0));
        assert!(urls.lock().unwrap()[0].contains("start_date=2025-01-01&end_date=2025-02-28"));
        let (again, _) = climate_days(&store, -19.98, -43.85, &months, today, &fetch).await.unwrap();
        assert_eq!((again.len(), calls.load(Ordering::SeqCst)), (59, 1));
    }

    #[tokio::test]
    async fn months_newer_than_the_archive_are_reported_not_fetched() {
        let store = Store::open_in_memory().unwrap();
        let fetch = |_: String| -> BoxFuture<'static, Result<Value, String>> { Box::pin(async { Err("should not be called".to_string()) }) };
        let months = months_between(d("2025-06-01"), d("2025-06-01"));
        let (days, unavailable) = climate_days(&store, 0.0, 0.0, &months, d("2025-06-03"), &fetch).await.unwrap();
        assert_eq!((days.len(), unavailable), (0, vec!["2025-06".to_string()]));
    }

    #[test]
    fn geocode_results_keep_the_useful_fields() {
        let v = geocode_results(&json!({"results": [{"name": "Nova Lima", "admin1": "Minas Gerais", "country": "Brasil", "latitude": -19.98, "longitude": -43.85}, {"name": "no coords"}]}));
        assert_eq!(v, json!([{"name": "Nova Lima", "admin": "Minas Gerais", "country": "Brasil", "lat": -19.98, "lon": -43.85}]));
        assert_eq!(geocode_results(&json!({})), json!([]));
    }

    #[test]
    fn month_names_in_portuguese_and_english() {
        let got: Vec<Option<String>> = ["2025-03", "03/2025", "MAR/25", "dez 2024", "Aug-2024", "13/2025", "xx"].iter().map(|s| normalize_month(s)).collect();
        assert_eq!(
            got,
            vec![Some("2025-03".into()), Some("2025-03".into()), Some("2025-03".into()), Some("2024-12".into()), Some("2024-08".into()), None, None]
        );
    }

    #[test]
    fn bill_answer_is_checked_merged_and_sorted() {
        let text = r#"Sure! {"months":[{"month":"FEV/25","kwh":310,"paid":null},{"month":"2025-01","kwh":290,"paid":301.5},{"month":"01/2025","kwh":290,"paid":null},{"month":"??","kwh":5},{"month":"2024-12","kwh":-4}],
            "tariff":1.04,"phase":"Bi","utility":"CEMIG"}"#;
        let v = parse_bill_answer(text).unwrap();
        assert_eq!(v["months"], json!([{"month":"2025-01","kwh":290.0,"paid":301.5},{"month":"2025-02","kwh":310.0,"paid":null}]));
        assert_eq!((v["phase"].clone(), v["gridMinKwh"].clone(), v["utility"].clone()), (json!("bi"), json!(50.0), json!("CEMIG")));
        assert_eq!(v["warnings"].as_array().unwrap().len(), 2);
        assert!(parse_bill_answer("no json here").is_err());
        assert!(parse_bill_answer(r#"{"months":[]}"#).is_err());
    }
}

//! Offgrid Library: /api/library/* (items, documents in S3 or on disk, FTS5 search, ask).
//! A catalog of the off-grid equipment (monitored devices and ad hoc items)
//! with their manuals. PDF text is extracted locally (poppler's `pdftotext`)
//! and indexed in SQLite FTS5, so manuals are searchable offline. Only /ask
//! sends anything out — the matching excerpts, never the whole manual — to
//! Claude or to a local Ollama server.

pub(crate) mod llm;
mod repo;
pub(crate) mod storage;
pub(crate) mod text;

use std::collections::{HashMap, HashSet};
use std::sync::{Arc, OnceLock};
use std::time::{Duration, Instant};

use axum::body::Bytes;
use axum::extract::{DefaultBodyLimit, Path, Query};
use axum::http::{header, StatusCode};
use axum::response::{IntoResponse, Response};
use axum::routing::{get, post};
use axum::{Extension, Json, Router};
use serde::Deserialize;
use serde_json::{json, Value};
use sha2::{Digest, Sha256};

use crate::app::App;
use llm::{LlmSettings, LocalSlots};
use repo::ItemInput;
pub(crate) use repo::{Document, Item};
use text::{CodeInput, Excerpt};

type Ext = Extension<Arc<App>>;

pub const CATEGORIES: [&str; 8] = ["inverter", "charge_controller", "battery", "power_station", "panel", "breaker", "ac", "other"];
pub const DOC_KINDS: [&str; 7] = ["manual", "datasheet", "wiring", "warranty", "receipt", "service-photo", "other"];
pub(crate) const MAX_UPLOAD_BYTES: usize = 100 * 1024 * 1024;

fn ext_mime(ext: &str) -> Option<&'static str> {
    match ext {
        "pdf" => Some("application/pdf"),
        "png" => Some("image/png"),
        "jpg" | "jpeg" => Some("image/jpeg"),
        "webp" => Some("image/webp"),
        _ => None,
    }
}

/// What a monitored device type is, for suggesting it as a library item.
fn device_type_info(kind: &str) -> Option<(&'static str, &'static str)> {
    match kind {
        "felicity_inverter" => Some(("inverter", "Felicity Solar")),
        "srne_controller" => Some(("charge_controller", "SRNE")),
        "ecoflow_delta" => Some(("power_station", "EcoFlow")),
        "lifepo4_battery" => Some(("battery", "")),
        "tcl_ac" => Some(("ac", "TCL")),
        _ => None,
    }
}

/// Module state: schema created once, one PDF extraction at a time.
#[derive(Default)]
struct LibState {
    migrated: OnceLock<()>,
    queue: tokio::sync::Mutex<()>,
    translations: std::sync::Mutex<HashMap<String, String>>,
}

fn state(app: &App) -> Arc<LibState> {
    let st = app.ext.get::<LibState>();
    st.migrated.get_or_init(|| {
        if let Err(e) = app.store.with_conn(repo::migrate) {
            tracing::error!("library schema: {e:#}");
        }
    });
    st
}

fn db<R>(app: &App, f: impl FnOnce(&rusqlite::Connection) -> anyhow::Result<R>) -> Result<R, Response> {
    state(app);
    app.store.with_conn(f).map_err(|e| {
        tracing::error!("library: {e:#}");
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
        .route("/api/library/status", get(status))
        .route("/api/library/items", get(list_items).post(create_item))
        .route("/api/library/suggestions", get(suggestions))
        .route("/api/library/items/{id}", get(get_item).put(update_item).delete(delete_item))
        .route("/api/library/items/{id}/documents", post(upload).layer(DefaultBodyLimit::max(MAX_UPLOAD_BYTES + 1024)))
        .route("/api/library/documents/{id}", axum::routing::put(update_document).delete(delete_document))
        .route("/api/library/documents/{id}/file", get(document_file))
        .route("/api/library/documents/{id}/reindex", post(reindex))
        .route("/api/library/search", get(search))
        .route("/api/library/ask", post(ask))
}

// ── Status ──

async fn status(Extension(app): Ext) -> Response {
    let store = storage::store_for(&app);
    let settings = llm::settings(&app);
    let (check, mut ollama) = tokio::join!(store.check(), llm::ollama_health(&settings));
    ollama["busy"] = json!(app.ext.get::<LocalSlots>().busy());
    let llm = json!({"defaultProvider": settings.provider, "claudeConfigured": !settings.api_key.is_empty(), "ollama": ollama});
    match check {
        Ok(()) => ok(json!({"storage": store.description(), "ok": true, "llm": llm})),
        Err(e) => ok(json!({"storage": store.description(), "ok": false, "error": e.to_string(), "llm": llm})),
    }
}

// ── Items ──

fn with_device(app: &App, item: &Item) -> Value {
    let mut v = serde_json::to_value(item).unwrap_or(Value::Null);
    let device = item.device_id.as_deref().and_then(|id| app.store.device(id).ok().flatten());
    v["device"] = device.map_or(Value::Null, |d| json!({"id": d.id, "name": d.name, "type": d.kind}));
    v
}

/// A Library item, for the modules that extend the items (maintenance).
pub(crate) fn find_item(app: &App, id: &str) -> Result<Option<Item>, Response> {
    db(app, |c| repo::get_item(c, id))
}

/// Every Library item, for the same modules.
pub(crate) fn all_items(app: &App) -> Result<Vec<Item>, Response> {
    db(app, repo::list_items)
}

/// The titles of these documents by id, for the same modules. A document
/// that is gone is left out.
pub(crate) fn document_titles(app: &App, ids: &[&str]) -> Result<HashMap<String, String>, Response> {
    db(app, |c| repo::document_titles(c, ids))
}

/// Adds an item as the API does, for the demo home's own Library.
pub(crate) fn add_item(app: &App, name: &str, category: &str, brand: &str, model: &str, device_id: Option<String>) -> Result<Item, Response> {
    let input = ItemInput { name: name.into(), category: category.into(), brand: brand.into(), model: model.into(), serial: String::new(), notes: String::new(), device_id };
    let id = uuid::Uuid::new_v4().to_string();
    db(app, |c| repo::create_item(c, &id, &input))
}

async fn list_items(Extension(app): Ext) -> Res {
    let items = db(&app, repo::list_items)?;
    Ok(ok(items.iter().map(|i| with_device(&app, i)).collect::<Vec<_>>()))
}

async fn suggestions(Extension(app): Ext) -> Res {
    let linked: HashSet<String> = db(&app, repo::list_items)?.into_iter().filter_map(|i| i.device_id).collect();
    let out: Vec<Value> = app
        .store
        .devices()
        .unwrap_or_default()
        .into_iter()
        .filter(|d| d.enabled && !linked.contains(&d.id))
        .filter_map(|d| device_type_info(&d.kind).map(|(category, brand)| json!({"deviceId": d.id, "name": d.name, "type": d.kind, "category": category, "brand": brand})))
        .collect();
    Ok(ok(out))
}

fn parse_item(app: &App, body: &Value, fallback: Option<&Item>) -> Result<ItemInput, String> {
    let fb = fallback.map(|i| serde_json::to_value(i).unwrap_or(Value::Null)).unwrap_or(Value::Null);
    let s = |k: &str| -> String {
        let v = body.get(k).filter(|v| !v.is_null()).or_else(|| fb.get(k).filter(|v| !v.is_null()));
        match v {
            Some(Value::String(x)) => x.trim().to_string(),
            Some(other) => other.to_string().trim().to_string(),
            None => String::new(),
        }
    };
    let name = s("name");
    let category = Some(s("category")).filter(|c| !c.is_empty()).unwrap_or_else(|| "other".into());
    let device_id = if body.get("deviceId").is_some() { body["deviceId"].as_str().map(str::to_string) } else { fallback.and_then(|i| i.device_id.clone()) };
    let device_id = device_id.filter(|d| !d.is_empty());
    if name.is_empty() {
        return Err("name is required".into());
    }
    if !CATEGORIES.contains(&category.as_str()) {
        return Err(format!("category must be one of: {}", CATEGORIES.join(", ")));
    }
    if let Some(d) = &device_id {
        if app.store.device(d).ok().flatten().is_none() {
            return Err("deviceId does not match a device".into());
        }
    }
    Ok(ItemInput { name, category, brand: s("brand"), model: s("model"), serial: s("serial"), notes: s("notes"), device_id })
}

async fn create_item(Extension(app): Ext, body: Option<Json<Value>>) -> Res {
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let input = parse_item(&app, &body, None).map_err(|e| err(400, e))?;
    let id = uuid::Uuid::new_v4().to_string();
    let item = db(&app, |c| repo::create_item(c, &id, &input))?;
    tracing::info!(item = %item.id, name = %item.name, "Library: item created");
    Ok((StatusCode::CREATED, Json(with_device(&app, &item))).into_response())
}

async fn get_item(Extension(app): Ext, Path(id): Path<String>) -> Res {
    let item = db(&app, |c| repo::get_item(c, &id))?.ok_or_else(|| err(404, "Item not found"))?;
    let docs = db(&app, |c| repo::list_documents(c, &id))?;
    let codes = db(&app, |c| repo::list_codes(c, &id))?;
    let mut v = with_device(&app, &item);
    v["documents"] = json!(docs);
    v["codes"] = json!(codes);
    Ok(ok(v))
}

async fn update_item(Extension(app): Ext, Path(id): Path<String>, body: Option<Json<Value>>) -> Res {
    let item = db(&app, |c| repo::get_item(c, &id))?.ok_or_else(|| err(404, "Item not found"))?;
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let input = parse_item(&app, &body, Some(&item)).map_err(|e| err(400, e))?;
    let updated = db(&app, |c| repo::update_item(c, &id, &input))?.ok_or_else(|| err(404, "Item not found"))?;
    Ok(ok(with_device(&app, &updated)))
}

async fn delete_item(Extension(app): Ext, Path(id): Path<String>) -> Res {
    let item = db(&app, |c| repo::get_item(c, &id))?.ok_or_else(|| err(404, "Item not found"))?;
    let docs = db(&app, |c| repo::list_documents(c, &id))?;
    let store = storage::store_for(&app);
    for d in &docs {
        if let Err(e) = store.delete(&d.object_key).await {
            tracing::warn!(key = %d.object_key, "Library: object delete failed: {e:#}");
        }
    }
    db(&app, |c| repo::delete_item(c, &item.id))?;
    tracing::info!(item = %item.id, docs = docs.len(), "Library: item deleted");
    Ok(StatusCode::NO_CONTENT.into_response())
}

// ── Documents ──

#[derive(Deserialize)]
struct UploadQuery {
    filename: Option<String>,
    title: Option<String>,
    kind: Option<String>,
}

async fn upload(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<UploadQuery>, body: Bytes) -> Res {
    let item = db(&app, |c| repo::get_item(c, &id))?.ok_or_else(|| err(404, "Item not found"))?;
    let filename = q.filename.unwrap_or_default().trim().to_string();
    let kind = q.kind.filter(|k| !k.is_empty()).unwrap_or_else(|| "manual".into());
    let (doc, created) = add_document(&app, &item, &filename, q.title, &kind, body).await?;
    if !created {
        let mut v = json!(doc);
        v["duplicate"] = json!(true);
        return Ok(ok(v));
    }
    Ok((StatusCode::CREATED, Json(json!(doc))).into_response())
}

/// Stores a file as a document of `item`: checks it, saves it in the object
/// storage, records it and queues its text for indexing. The upload route
/// does this, and so do the modules that keep their files in the Library
/// (maintenance photos). `false` comes with the document the item already
/// had, when the same file is sent again.
pub(crate) async fn add_document(app: &Arc<App>, item: &Item, filename: &str, title: Option<String>, kind: &str, body: Bytes) -> Result<(Document, bool), Response> {
    let ext = filename.rsplit_once('.').map(|(_, e)| e.to_lowercase()).unwrap_or_default();
    let Some(mime) = (!filename.is_empty()).then(|| ext_mime(&ext)).flatten() else {
        return Err(err(400, "filename must end in .pdf, .png, .jpg or .webp"));
    };
    if !DOC_KINDS.contains(&kind) {
        return Err(err(400, format!("kind must be one of: {}", DOC_KINDS.join(", "))));
    }
    if body.len() > MAX_UPLOAD_BYTES {
        return Err(err(413, "File too large (max 100MB)"));
    }
    if body.is_empty() {
        return Err(err(400, "File is empty"));
    }
    if mime == "application/pdf" && !body.starts_with(b"%PDF") {
        return Err(err(400, "That file is not a valid PDF"));
    }
    let sha = hex::encode(Sha256::digest(&body));
    if let Some(existing) = db(app, |c| repo::find_document_by_sha(c, &item.id, &sha))? {
        return Ok((existing, false));
    }
    let doc_id = uuid::Uuid::new_v4().to_string();
    // The object key is our own id + extension — the user's filename never becomes a path.
    let object_key = format!("{doc_id}.{ext}");
    let store = storage::store_for(app);
    if let Err(e) = store.put(&object_key, &body, mime).await {
        tracing::error!(item = %item.id, "Library: object store upload failed: {e:#}");
        return Err(err(502, format!("Couldn't save to object storage: {e}")));
    }
    let title = title.map(|t| t.trim().to_string()).filter(|t| !t.is_empty()).unwrap_or_else(|| match filename.rsplit_once('.') {
        Some((stem, _)) => stem.to_string(),
        None => filename.to_string(),
    });
    let doc = db(app, |c| {
        repo::create_document(
            c,
            &repo::DocInput {
                id: &doc_id,
                item_id: &item.id,
                title: &title,
                kind,
                filename,
                mime_type: mime,
                size_bytes: body.len() as i64,
                object_key: &object_key,
                sha256: &sha,
            },
        )
    })?;
    tracing::info!(item = %item.id, doc = %doc_id, size = body.len(), "Library: document uploaded");
    enqueue_index(app.clone(), doc.clone(), body.to_vec());
    Ok((doc, true))
}

#[derive(Deserialize)]
struct FileQuery {
    download: Option<String>,
}

async fn document_file(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<FileQuery>) -> Res {
    let doc = db(&app, |c| repo::get_document(c, &id))?.ok_or_else(|| err(404, "Document not found"))?;
    let bytes = storage::store_for(&app).get(&doc.object_key).await.map_err(|e| err(502, format!("Couldn't read from object storage: {e}")))?;
    let disposition = if q.download.is_some_and(|d| !d.is_empty()) { "attachment" } else { "inline" };
    let cd = format!("{disposition}; filename*=UTF-8''{}", storage::uri_encode(&doc.filename, false));
    Ok(([(header::CONTENT_TYPE, doc.mime_type.clone()), (header::CONTENT_DISPOSITION, cd)], bytes).into_response())
}

async fn update_document(Extension(app): Ext, Path(id): Path<String>, body: Option<Json<Value>>) -> Res {
    let doc = db(&app, |c| repo::get_document(c, &id))?.ok_or_else(|| err(404, "Document not found"))?;
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let title = body.get("title").and_then(Value::as_str).unwrap_or(&doc.title).trim().to_string();
    let kind = body.get("kind").and_then(Value::as_str).unwrap_or(&doc.kind).to_string();
    if title.is_empty() {
        return Err(err(400, "title is required"));
    }
    if !DOC_KINDS.contains(&kind.as_str()) {
        return Err(err(400, format!("kind must be one of: {}", DOC_KINDS.join(", "))));
    }
    Ok(ok(db(&app, |c| repo::update_document_meta(c, &id, &title, &kind))?))
}

async fn delete_document(Extension(app): Ext, Path(id): Path<String>) -> Res {
    let doc = db(&app, |c| repo::get_document(c, &id))?.ok_or_else(|| err(404, "Document not found"))?;
    if let Err(e) = storage::store_for(&app).delete(&doc.object_key).await {
        tracing::warn!(key = %doc.object_key, "Library: object delete failed: {e:#}");
    }
    db(&app, |c| repo::delete_document(c, &id))?;
    Ok(StatusCode::NO_CONTENT.into_response())
}

async fn reindex(Extension(app): Ext, Path(id): Path<String>) -> Res {
    let doc = db(&app, |c| repo::get_document(c, &id))?.ok_or_else(|| err(404, "Document not found"))?;
    let bytes = storage::store_for(&app).get(&doc.object_key).await.map_err(|e| err(502, format!("Couldn't read from object storage: {e}")))?;
    db(&app, |c| repo::set_text_status(c, &id, doc.pages, "pending", None, &doc.language))?;
    enqueue_index(app.clone(), doc, bytes);
    let fresh = db(&app, |c| repo::get_document(c, &id))?;
    Ok((StatusCode::ACCEPTED, Json(json!(fresh))).into_response())
}

// ── Text extraction (background, one at a time) ──

fn enqueue_index(app: Arc<App>, doc: Document, bytes: Vec<u8>) {
    tokio::spawn(async move {
        let st = state(&app);
        let _turn = st.queue.lock().await;
        if let Err(e) = index_document(&app, &doc, &bytes).await {
            tracing::error!(doc = %doc.id, "Library: indexing failed: {e:#}");
        }
    });
}

fn still_exists(app: &App, id: &str) -> bool {
    app.store.with_conn(|c| repo::get_document(c, id)).ok().flatten().is_some()
}

/// The text layer of a PDF, one string per page (poppler's `pdftotext`).
pub(crate) async fn extract_pdf_text(path: &std::path::Path) -> anyhow::Result<Vec<String>> {
    let out = tokio::time::timeout(
        Duration::from_secs(120),
        tokio::process::Command::new("pdftotext").args(["-layout", "-enc", "UTF-8"]).arg(path).arg("-").output(),
    )
    .await
    .map_err(|_| anyhow::anyhow!("pdftotext timed out"))?
    .map_err(|e| anyhow::anyhow!("pdftotext is not available ({e}) — install poppler-utils"))?;
    if !out.status.success() {
        anyhow::bail!("pdftotext failed: {}", String::from_utf8_lossy(&out.stderr).trim());
    }
    let text = String::from_utf8_lossy(&out.stdout).to_string();
    let mut pages: Vec<String> = text.split('\u{c}').map(str::to_string).collect();
    if pages.len() > 1 && pages.last().is_some_and(|p| p.trim().is_empty()) {
        pages.pop();
    }
    Ok(pages)
}

async fn index_document(app: &Arc<App>, doc: &Document, bytes: &[u8]) -> anyhow::Result<()> {
    if doc.mime_type != "application/pdf" {
        app.store.with_conn(|c| repo::set_text_status(c, &doc.id, None, "no_text", Some("Not a PDF — not searchable"), ""))?;
        return Ok(());
    }
    let tmp_dir = storage::data_dir(app).join("library-tmp");
    tokio::fs::create_dir_all(&tmp_dir).await?;
    let tmp = tmp_dir.join(format!("index-{}.pdf", uuid::Uuid::new_v4()));
    tokio::fs::write(&tmp, bytes).await?;
    let result = index_pdf(app, doc, &tmp, &tmp_dir).await;
    let _ = tokio::fs::remove_file(&tmp).await;
    if let Err(e) = &result {
        if still_exists(app, &doc.id) {
            let msg: String = e.to_string().chars().take(300).collect();
            app.store.with_conn(|c| repo::set_text_status(c, &doc.id, None, "failed", Some(&msg), ""))?;
        }
    }
    result
}

async fn index_pdf(app: &Arc<App>, doc: &Document, path: &std::path::Path, tmp_dir: &std::path::Path) -> anyhow::Result<()> {
    let pages = extract_pdf_text(path).await?;
    if !still_exists(app, &doc.id) {
        return Ok(());
    }
    if text::looks_scanned(&pages) {
        app.store.with_conn(|c| {
            repo::replace_chunks(c, &doc.id, &doc.item_id, &[])?;
            repo::set_text_status(c, &doc.id, Some(pages.len() as i64), "no_text", Some("No text layer — scanned manual, needs OCR"), "")
        })?;
        return Ok(());
    }
    let chunks = text::chunk_pages(&pages);
    let language = text::detect_language(&pages.iter().take(20).cloned().collect::<Vec<_>>().join("\n"));
    app.store.with_conn(|c| {
        repo::replace_chunks(c, &doc.id, &doc.item_id, &chunks)?;
        repo::set_text_status(c, &doc.id, Some(pages.len() as i64), "ok", None, language)
    })?;
    tracing::info!(doc = %doc.id, pages = pages.len(), chunks = chunks.len(), language, "Library: document indexed");
    index_code_tables(app, doc, path, &pages, tmp_dir).await
}

/// The text parser first, then Claude vision on the rendered candidate pages
/// (its rows replace the parser's for that page). Without a key only the parser runs.
async fn index_code_tables(app: &Arc<App>, doc: &Document, path: &std::path::Path, pages: &[String], tmp_dir: &std::path::Path) -> anyhow::Result<()> {
    app.store.with_conn(|c| repo::set_codes_status(c, &doc.id, "pending", 0, None))?;
    let candidates = text::find_code_table_pages(pages, text::MAX_CODE_PAGES);
    let mut codes: Vec<CodeInput> = candidates.iter().flat_map(|&p| text::parse_code_rows(&pages[p as usize - 1], p)).collect();
    let settings = llm::settings(app);
    let vision = !settings.api_key.is_empty();
    let mut failures = 0;
    if vision {
        let item_name = app.store.with_conn(|c| repo::get_item(c, &doc.item_id)).ok().flatten().map(|i| i.name).unwrap_or_default();
        for &page in &candidates {
            if !still_exists(app, &doc.id) {
                return Ok(());
            }
            match read_code_page(&settings, path, page, &pages[page as usize - 1], &doc.title, &item_name, tmp_dir).await {
                Ok(rows) => {
                    codes.retain(|c| c.page != page);
                    codes.extend(rows);
                }
                Err(e) => {
                    failures += 1;
                    tracing::warn!(doc = %doc.id, page, "Library: code table page failed: {e:#}");
                }
            }
        }
    }
    if !still_exists(app, &doc.id) {
        return Ok(());
    }
    let status = if !vision {
        "skipped"
    } else if failures > 0 && failures == candidates.len() {
        "failed"
    } else {
        "ok"
    };
    let error = if !vision {
        Some("No Claude key — only simple text rows were parsed".to_string())
    } else if failures > 0 {
        Some(format!("{failures} page(s) could not be read"))
    } else {
        None
    };
    app.store.with_conn(|c| {
        let n = repo::replace_codes(c, &doc.id, &doc.item_id, &codes)?;
        repo::append_chunks(c, &doc.id, &doc.item_id, &text::code_chunks(&codes))?;
        repo::set_codes_status(c, &doc.id, status, n, error.as_deref())
    })?;
    Ok(())
}

const EXTRACT_SYSTEM: &str = "You read pages of equipment manuals (solar inverters, charge controllers, batteries, power stations, appliances) and extract every error / fault / warning / alarm code table on the page into structured rows.
Rules:
- Record every row of every code table, in order, exactly as printed. Do not invent, merge or skip rows.
- The code column is often rendered as bold or LCD-style digits (01, 02, 44) or alphanumerics (E10, F08, Err 21). Copy it exactly; ranges like \"54~65\" stay as printed.
- Keep the manual's language for the texts. Put the description/meaning in \"meaning\", the printed cause (if the table has a separate cause column or sentence) in \"cause\", and the recommended action/solution in \"action\". Leave a field empty when the table has no such cell.
- Multi-line cells belong to the row whose code is beside them.
- Use the page text (which may be scrambled and may lack the codes) only to copy accents and spelling.
- Only error/fault/warning/alarm/protection code tables count. Settings/program/parameter tables, menu lists, specification tables, LCD icon legends and tables of contents are NOT code tables — ignore them.
- If the page has no code table, return an empty \"tables\" list.";

fn extract_schema() -> Value {
    json!({
        "type": "object",
        "properties": {"tables": {"type": "array", "items": {
            "type": "object",
            "properties": {
                "title": {"type": "string"},
                "kind": {"type": "string", "enum": ["fault", "warning", "alarm", "error", "other"]},
                "codes": {"type": "array", "items": {
                    "type": "object",
                    "properties": {"code": {"type": "string"}, "meaning": {"type": "string"}, "cause": {"type": "string"}, "action": {"type": "string"}},
                    "required": ["code", "meaning", "cause", "action"], "additionalProperties": false
                }}
            },
            "required": ["title", "kind", "codes"], "additionalProperties": false
        }}},
        "required": ["tables"], "additionalProperties": false
    })
}

/// One page of a PDF as a PNG picture (poppler's `pdftoppm`).
pub(crate) async fn render_pdf_page(pdf: &std::path::Path, page: i64, tmp_dir: &std::path::Path) -> anyhow::Result<Vec<u8>> {
    let base = tmp_dir.join(format!("page-{}-{page}", uuid::Uuid::new_v4()));
    let out = tokio::process::Command::new("pdftoppm")
        .args(["-png", "-f", &page.to_string(), "-l", &page.to_string(), "-singlefile", "-scale-to", "1568"])
        .arg(pdf)
        .arg(&base)
        .output()
        .await?;
    if !out.status.success() {
        anyhow::bail!("pdftoppm failed: {}", String::from_utf8_lossy(&out.stderr).trim());
    }
    let png = std::path::PathBuf::from(format!("{}.png", base.display()));
    let bytes = tokio::fs::read(&png).await?;
    let _ = tokio::fs::remove_file(&png).await;
    Ok(bytes)
}

async fn read_code_page(
    settings: &LlmSettings,
    pdf: &std::path::Path,
    page: i64,
    page_text: &str,
    doc_title: &str,
    item_name: &str,
    tmp_dir: &std::path::Path,
) -> anyhow::Result<Vec<CodeInput>> {
    let bytes = render_pdf_page(pdf, page, tmp_dir).await?;
    let prompt = format!(
        "Page {page} of \"{doc_title}\" ({item_name}).\n\nText layer of this page (may be scrambled; codes may be missing):\n{}",
        page_text.chars().take(6000).collect::<String>()
    );
    let image = llm::Image { bytes, media_type: "image/png".into() };
    let answer = llm::ask(
        settings,
        llm::AskArgs {
            provider: "claude",
            system: EXTRACT_SYSTEM,
            prompt: &prompt,
            max_tokens: 16000,
            timeout: Duration::from_secs(180),
            image: Some(&image),
            schema: Some(extract_schema()),
            keep_alive: "30m",
        },
    )
    .await
    .map_err(|e| anyhow::anyhow!(e.message))?;
    let v: Value = serde_json::from_str(&answer).map_err(|_| anyhow::anyhow!("Claude returned no JSON for page {page}"))?;
    let mut rows = Vec::new();
    for t in v.get("tables").and_then(Value::as_array).into_iter().flatten() {
        let title = t.get("title").and_then(Value::as_str).unwrap_or("").trim().chars().take(120).collect::<String>();
        let kind = t.get("kind").and_then(Value::as_str).filter(|k| ["fault", "warning", "alarm", "error", "other"].contains(k)).unwrap_or("fault").to_string();
        for c in t.get("codes").and_then(Value::as_array).into_iter().flatten() {
            let field = |k: &str, n: usize| c.get(k).and_then(Value::as_str).unwrap_or("").trim().chars().take(n).collect::<String>();
            let code = field("code", 13);
            if code.is_empty() || code.chars().count() > 12 {
                continue;
            }
            rows.push(CodeInput {
                page,
                kind: kind.clone(),
                code,
                table_title: title.clone(),
                meaning: field("meaning", 600),
                cause: field("cause", 800),
                action: field("action", 1200),
                source: "vision".into(),
            });
        }
    }
    Ok(rows)
}

// ── Search & ask ──

fn enrich(app: &App, hits: Vec<repo::Hit>) -> Vec<Excerpt> {
    let mut docs: HashMap<String, String> = HashMap::new();
    let mut items: HashMap<String, String> = HashMap::new();
    hits.into_iter()
        .map(|h| {
            let doc_title = docs
                .entry(h.doc_id.clone())
                .or_insert_with(|| app.store.with_conn(|c| repo::get_document(c, &h.doc_id)).ok().flatten().map(|d| d.title).unwrap_or_default())
                .clone();
            let item_name = items
                .entry(h.item_id.clone())
                .or_insert_with(|| app.store.with_conn(|c| repo::get_item(c, &h.item_id)).ok().flatten().map(|i| i.name).unwrap_or_default())
                .clone();
            Excerpt { doc_id: h.doc_id, item_id: h.item_id, page: h.page, doc_title, item_name, snippet: h.snippet, content: h.content }
        })
        .collect()
}

#[derive(Deserialize)]
struct SearchQuery {
    q: Option<String>,
    #[serde(rename = "itemId")]
    item_id: Option<String>,
    limit: Option<String>,
}

async fn search(Extension(app): Ext, Query(q): Query<SearchQuery>) -> Res {
    let text = q.q.unwrap_or_default().trim().to_string();
    if text.is_empty() {
        return Ok(ok(json!([])));
    }
    let limit = q.limit.and_then(|l| l.parse().ok()).filter(|&l: &i64| l > 0).unwrap_or(10);
    let item = q.item_id.filter(|i| !i.is_empty());
    let hits = db(&app, |c| repo::search(c, &text, item.as_deref(), limit))?;
    Ok(ok(enrich(&app, hits)))
}

fn code_view(app: &App, c: &repo::Code) -> Value {
    let mut v = json!(c);
    v["docTitle"] = json!(app.store.with_conn(|x| repo::get_document(x, &c.doc_id)).ok().flatten().map(|d| d.title).unwrap_or_default());
    v["itemName"] = json!(app.store.with_conn(|x| repo::get_item(x, &c.item_id)).ok().flatten().map(|i| i.name).unwrap_or_default());
    v
}

async fn translate(app: &App, settings: &LlmSettings, provider: &str, question: &str, target: &str) -> Option<String> {
    let key = format!("{provider}:{target}:{}", text::fold(question));
    let st = state(app);
    if let Some(hit) = st.translations.lock().unwrap().get(&key).cloned() {
        return Some(hit);
    }
    let system = text::translate_system(target);
    let res = llm::ask(
        settings,
        llm::AskArgs {
            provider,
            system: &system,
            prompt: question,
            max_tokens: if provider == "ollama" { 60 } else { 400 },
            timeout: Duration::from_secs(if provider == "ollama" { 45 } else { 20 }),
            image: None,
            schema: None,
            keep_alive: "30m",
        },
    )
    .await;
    match res {
        Ok(t) => {
            let cleaned = text::clean_translation(&t)?;
            let mut m = st.translations.lock().unwrap();
            if m.len() > 200 {
                m.clear();
            }
            m.insert(key, cleaned.clone());
            Some(cleaned)
        }
        Err(e) => {
            tracing::warn!(provider, "Library: query translation failed — searching with the original words: {e}");
            None
        }
    }
}

/// Holds one local-model slot until dropped.
pub(crate) struct SlotGuard(pub(crate) Arc<LocalSlots>);
impl Drop for SlotGuard {
    fn drop(&mut self) {
        self.0.release();
    }
}

async fn ask(Extension(app): Ext, body: Option<Json<Value>>) -> Res {
    let body = body.map(|b| b.0).unwrap_or(Value::Null);
    let question = body.get("question").and_then(Value::as_str).unwrap_or("").trim().to_string();
    if question.is_empty() {
        return Err(err(400, "question is required"));
    }
    let settings = llm::settings(&app);
    let provider = match body.get("provider") {
        None | Some(Value::Null) => settings.provider.clone(),
        Some(Value::String(p)) if p == "claude" || p == "ollama" => p.clone(),
        Some(_) => return Err(err(400, "provider must be \"claude\" or \"ollama\"")),
    };
    let item_id = body.get("itemId").and_then(Value::as_str).filter(|s| !s.is_empty()).map(str::to_string);
    let scoped: Vec<String> = match &item_id {
        Some(i) => vec![i.clone()],
        None => {
            let items = db(&app, repo::list_items)?;
            let triples: Vec<(String, String, String)> = items.iter().map(|i| (i.name.clone(), i.brand.clone(), i.model.clone())).collect();
            text::items_mentioned_in(&question, &triples).into_iter().map(|k| items[k].id.clone()).collect()
        }
    };
    let codes: Vec<repo::Code> = db(&app, |c| repo::find_codes(c, &text::code_keys_in_text(&question), &scoped, 24))?;
    let code_views: Vec<Value> = codes.iter().map(|c| code_view(&app, c)).collect();
    let _slot = if provider == "ollama" {
        let slots = app.ext.get::<LocalSlots>();
        if !slots.try_acquire() {
            return Ok((StatusCode::SERVICE_UNAVAILABLE, Json(json!({"error": "Local model is busy with another question — try again in a minute", "provider": provider}))).into_response());
        }
        Some(SlotGuard(slots))
    } else {
        None
    };
    let langs = db(&app, |c| repo::doc_languages(c, &scoped))?;
    let target = text::translation_target(text::detect_language(&question), &langs);
    let can_translate = target.is_some() && (provider == "ollama" || !settings.api_key.is_empty());
    let translated = match (can_translate, target) {
        (true, Some(t)) => translate(&app, &settings, &provider, &question, t).await,
        _ => None,
    };
    let searched_as = match (&translated, target) {
        (Some(q), Some(t)) => json!({"language": t, "query": q}),
        _ => Value::Null,
    };
    let search_text = match &translated {
        Some(t) => format!("{question} {t}"),
        None => question.clone(),
    };
    let one = (scoped.len() == 1).then(|| scoped[0].clone());
    let mut hits = db(&app, |c| repo::search(c, &search_text, one.as_deref(), 8))?;
    if scoped.len() > 1 {
        hits.retain(|h| scoped.contains(&h.item_id));
    }
    if hits.is_empty() && item_id.is_none() {
        hits = db(&app, |c| repo::search(c, &search_text, None, 8))?;
    }
    let sources = enrich(&app, hits);
    if sources.is_empty() && codes.is_empty() {
        return Ok(ok(json!({"answer": null, "sources": [], "codes": [], "notFound": true, "provider": provider, "searchedAs": searched_as})));
    }
    let code_sources: Vec<Excerpt> = code_views
        .iter()
        .zip(&codes)
        .map(|(v, c)| {
            let title = if c.table_title.is_empty() { String::new() } else { format!(" ({})", c.table_title) };
            let mut content = format!("CODE TABLE ENTRY — {} code {}{}\nMeaning: {}", c.kind, c.code, title, c.meaning);
            if !c.cause.is_empty() {
                content.push_str(&format!("\nCause: {}", c.cause));
            }
            if !c.action.is_empty() {
                content.push_str(&format!("\nAction: {}", c.action));
            }
            Excerpt {
                doc_id: c.doc_id.clone(),
                item_id: c.item_id.clone(),
                page: c.page,
                doc_title: v["docTitle"].as_str().unwrap_or("").into(),
                item_name: v["itemName"].as_str().unwrap_or("").into(),
                snippet: format!("\u{2}{}\u{3} — {}", c.code, c.meaning),
                content,
            }
        })
        .collect();
    let all = text::select_excerpts(&code_sources, &sources, &provider, &search_text);
    if provider == "claude" && settings.api_key.is_empty() {
        if !codes.is_empty() {
            return Ok(ok(json!({"answer": null, "sources": all, "codes": code_views, "notFound": false, "needsClaude": true, "provider": provider, "searchedAs": searched_as})));
        }
        return Err((StatusCode::BAD_REQUEST, Json(json!({"error": "Answers need Claude — set anthropic_api_key in Settings", "sources": all, "codes": code_views, "provider": provider})))
            .into_response());
    }
    let prompt = text::render_prompt(&all, &question);
    let started = Instant::now();
    let answer = llm::ask(
        &settings,
        llm::AskArgs {
            provider: &provider,
            system: text::system_for(&provider),
            prompt: &prompt,
            max_tokens: if provider == "ollama" { 300 } else { 1200 },
            timeout: Duration::from_secs(240),
            image: None,
            schema: None,
            keep_alive: "30m",
        },
    )
    .await;
    match answer {
        Ok(a) => Ok(ok(json!({
            "answer": a, "sources": all, "codes": code_views, "notFound": false, "provider": provider,
            "elapsedMs": started.elapsed().as_millis() as i64, "searchedAs": searched_as,
        }))),
        Err(e) => {
            let prefix = if provider == "ollama" { "Couldn't get an answer from the local model" } else { "Couldn't get an answer" };
            Err((StatusCode::BAD_GATEWAY, Json(json!({"error": format!("{prefix}: {}", e.message), "provider": provider}))).into_response())
        }
    }
}

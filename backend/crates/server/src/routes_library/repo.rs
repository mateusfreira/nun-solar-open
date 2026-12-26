//! Offgrid Library tables (module-owned, created on first use): items,
//! documents, FTS5 chunks and fault-code rows.

use std::collections::{HashMap, HashSet};

use anyhow::Result;
use nunsolar_core::now_ms;
use rusqlite::{params, Connection, OptionalExtension, Row};
use serde::Serialize;
use serde_json::{json, Value};

use super::text::{expand_code_keys, normalize_code, to_fts_query, Chunk, CodeInput};

pub const SCHEMA: &str = "
CREATE TABLE IF NOT EXISTS library_items (
  id TEXT PRIMARY KEY, name TEXT NOT NULL, category TEXT NOT NULL DEFAULT 'other',
  brand TEXT NOT NULL DEFAULT '', model TEXT NOT NULL DEFAULT '', serial TEXT NOT NULL DEFAULT '',
  device_id TEXT, notes TEXT NOT NULL DEFAULT '', created_at INTEGER NOT NULL
);
CREATE TABLE IF NOT EXISTS library_documents (
  id TEXT PRIMARY KEY, item_id TEXT NOT NULL, title TEXT NOT NULL, kind TEXT NOT NULL DEFAULT 'manual',
  filename TEXT NOT NULL, mime_type TEXT NOT NULL DEFAULT 'application/octet-stream', size_bytes INTEGER NOT NULL DEFAULT 0,
  object_key TEXT NOT NULL, sha256 TEXT NOT NULL, pages INTEGER, text_status TEXT NOT NULL DEFAULT 'pending', text_error TEXT,
  language TEXT NOT NULL DEFAULT '', codes_status TEXT NOT NULL DEFAULT 'none', code_count INTEGER NOT NULL DEFAULT 0, codes_error TEXT,
  uploaded_at INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_library_documents_item ON library_documents(item_id, uploaded_at DESC);
CREATE VIRTUAL TABLE IF NOT EXISTS library_chunks USING fts5(
  content, doc_id UNINDEXED, item_id UNINDEXED, page UNINDEXED, tokenize = 'unicode61 remove_diacritics 2'
);
CREATE TABLE IF NOT EXISTS library_codes (
  id INTEGER PRIMARY KEY AUTOINCREMENT, doc_id TEXT NOT NULL, item_id TEXT NOT NULL, page INTEGER NOT NULL,
  kind TEXT NOT NULL DEFAULT 'fault', code TEXT NOT NULL, code_key TEXT NOT NULL, table_title TEXT NOT NULL DEFAULT '',
  meaning TEXT NOT NULL DEFAULT '', cause TEXT NOT NULL DEFAULT '', action TEXT NOT NULL DEFAULT '', source TEXT NOT NULL DEFAULT 'vision'
);
CREATE INDEX IF NOT EXISTS idx_library_codes_key ON library_codes(code_key);
CREATE INDEX IF NOT EXISTS idx_library_codes_item ON library_codes(item_id);
";

pub fn migrate(c: &Connection) -> Result<()> {
    c.execute_batch(SCHEMA)?;
    Ok(())
}

#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Item {
    pub id: String,
    pub name: String,
    pub category: String,
    pub brand: String,
    pub model: String,
    pub serial: String,
    pub device_id: Option<String>,
    pub notes: String,
    pub created_at: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub doc_count: Option<i64>,
}

#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Document {
    pub id: String,
    pub item_id: String,
    pub title: String,
    pub kind: String,
    pub filename: String,
    pub mime_type: String,
    pub size_bytes: i64,
    pub object_key: String,
    pub sha256: String,
    pub pages: Option<i64>,
    pub text_status: String,
    pub text_error: Option<String>,
    pub language: String,
    pub codes_status: String,
    pub code_count: i64,
    pub codes_error: Option<String>,
    pub uploaded_at: i64,
}

#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Code {
    pub id: i64,
    pub doc_id: String,
    pub item_id: String,
    pub page: i64,
    pub kind: String,
    pub code: String,
    pub code_key: String,
    pub table_title: String,
    pub meaning: String,
    pub cause: String,
    pub action: String,
    pub source: String,
}

#[derive(Debug, Clone)]
pub struct Hit {
    pub doc_id: String,
    pub item_id: String,
    pub page: i64,
    pub snippet: String,
    pub content: String,
}

fn row_item(r: &Row) -> rusqlite::Result<Item> {
    Ok(Item {
        id: r.get("id")?,
        name: r.get("name")?,
        category: r.get("category")?,
        brand: r.get("brand")?,
        model: r.get("model")?,
        serial: r.get("serial")?,
        device_id: r.get("device_id")?,
        notes: r.get("notes")?,
        created_at: r.get("created_at")?,
        doc_count: None,
    })
}

fn row_doc(r: &Row) -> rusqlite::Result<Document> {
    Ok(Document {
        id: r.get("id")?,
        item_id: r.get("item_id")?,
        title: r.get("title")?,
        kind: r.get("kind")?,
        filename: r.get("filename")?,
        mime_type: r.get("mime_type")?,
        size_bytes: r.get("size_bytes")?,
        object_key: r.get("object_key")?,
        sha256: r.get("sha256")?,
        pages: r.get("pages")?,
        text_status: r.get("text_status")?,
        text_error: r.get("text_error")?,
        language: r.get("language")?,
        codes_status: r.get("codes_status")?,
        code_count: r.get("code_count")?,
        codes_error: r.get("codes_error")?,
        uploaded_at: r.get("uploaded_at")?,
    })
}

fn row_code(r: &Row) -> rusqlite::Result<Code> {
    Ok(Code {
        id: r.get("id")?,
        doc_id: r.get("doc_id")?,
        item_id: r.get("item_id")?,
        page: r.get("page")?,
        kind: r.get("kind")?,
        code: r.get("code")?,
        code_key: r.get("code_key")?,
        table_title: r.get("table_title")?,
        meaning: r.get("meaning")?,
        cause: r.get("cause")?,
        action: r.get("action")?,
        source: r.get("source")?,
    })
}

pub struct ItemInput {
    pub name: String,
    pub category: String,
    pub brand: String,
    pub model: String,
    pub serial: String,
    pub notes: String,
    pub device_id: Option<String>,
}

pub fn create_item(c: &Connection, id: &str, i: &ItemInput) -> Result<Item> {
    c.execute(
        "INSERT INTO library_items (id, name, category, brand, model, serial, device_id, notes, created_at) VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9)",
        params![id, i.name, i.category, i.brand, i.model, i.serial, i.device_id, i.notes, now_ms()],
    )?;
    Ok(get_item(c, id)?.expect("just inserted"))
}

pub fn update_item(c: &Connection, id: &str, i: &ItemInput) -> Result<Option<Item>> {
    c.execute(
        "UPDATE library_items SET name=?2, category=?3, brand=?4, model=?5, serial=?6, device_id=?7, notes=?8 WHERE id=?1",
        params![id, i.name, i.category, i.brand, i.model, i.serial, i.device_id, i.notes],
    )?;
    get_item(c, id)
}

pub fn get_item(c: &Connection, id: &str) -> Result<Option<Item>> {
    Ok(c.query_row("SELECT * FROM library_items WHERE id = ?", [id], row_item).optional()?)
}

pub fn list_items(c: &Connection) -> Result<Vec<Item>> {
    let mut st = c.prepare(
        "SELECT i.*, (SELECT COUNT(*) FROM library_documents d WHERE d.item_id = i.id) AS doc_count
         FROM library_items i ORDER BY i.category, i.name COLLATE NOCASE",
    )?;
    let rows = st.query_map([], |r| {
        let mut i = row_item(r)?;
        i.doc_count = Some(r.get("doc_count")?);
        Ok(i)
    })?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

pub fn delete_item(c: &Connection, id: &str) -> Result<()> {
    c.execute("DELETE FROM library_chunks WHERE item_id = ?", [id])?;
    c.execute("DELETE FROM library_codes WHERE item_id = ?", [id])?;
    c.execute("DELETE FROM library_documents WHERE item_id = ?", [id])?;
    // Purchase, warranty, tasks and logs of the item (tables owned by routes_maintenance).
    crate::routes_maintenance::delete_item_rows(c, id)?;
    c.execute("DELETE FROM library_items WHERE id = ?", [id])?;
    Ok(())
}

pub struct DocInput<'a> {
    pub id: &'a str,
    pub item_id: &'a str,
    pub title: &'a str,
    pub kind: &'a str,
    pub filename: &'a str,
    pub mime_type: &'a str,
    pub size_bytes: i64,
    pub object_key: &'a str,
    pub sha256: &'a str,
}

pub fn create_document(c: &Connection, d: &DocInput) -> Result<Document> {
    c.execute(
        "INSERT INTO library_documents (id, item_id, title, kind, filename, mime_type, size_bytes, object_key, sha256, uploaded_at) VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10)",
        params![d.id, d.item_id, d.title, d.kind, d.filename, d.mime_type, d.size_bytes, d.object_key, d.sha256, now_ms()],
    )?;
    Ok(get_document(c, d.id)?.expect("just inserted"))
}

pub fn get_document(c: &Connection, id: &str) -> Result<Option<Document>> {
    Ok(c.query_row("SELECT * FROM library_documents WHERE id = ?", [id], row_doc).optional()?)
}

pub fn find_document_by_sha(c: &Connection, item_id: &str, sha: &str) -> Result<Option<Document>> {
    Ok(c.query_row("SELECT * FROM library_documents WHERE item_id = ? AND sha256 = ?", [item_id, sha], row_doc).optional()?)
}

pub fn list_documents(c: &Connection, item_id: &str) -> Result<Vec<Document>> {
    let mut st = c.prepare("SELECT * FROM library_documents WHERE item_id = ? ORDER BY uploaded_at DESC")?;
    let rows = st.query_map([item_id], row_doc)?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

pub fn update_document_meta(c: &Connection, id: &str, title: &str, kind: &str) -> Result<Option<Document>> {
    c.execute("UPDATE library_documents SET title = ?2, kind = ?3 WHERE id = ?1", params![id, title, kind])?;
    get_document(c, id)
}

pub fn set_text_status(c: &Connection, id: &str, pages: Option<i64>, status: &str, error: Option<&str>, language: &str) -> Result<()> {
    c.execute(
        "UPDATE library_documents SET pages = ?2, text_status = ?3, text_error = ?4, language = ?5 WHERE id = ?1",
        params![id, pages, status, error, language],
    )?;
    Ok(())
}

pub fn set_codes_status(c: &Connection, id: &str, status: &str, count: i64, error: Option<&str>) -> Result<()> {
    c.execute("UPDATE library_documents SET codes_status = ?2, code_count = ?3, codes_error = ?4 WHERE id = ?1", params![id, status, count, error])?;
    Ok(())
}

pub fn delete_document(c: &Connection, id: &str) -> Result<()> {
    c.execute("DELETE FROM library_chunks WHERE doc_id = ?", [id])?;
    c.execute("DELETE FROM library_codes WHERE doc_id = ?", [id])?;
    // The maintenance records it was a photo of (table owned by routes_maintenance).
    crate::routes_maintenance::delete_document_rows(c, id)?;
    c.execute("DELETE FROM library_documents WHERE id = ?", [id])?;
    Ok(())
}

/// The titles of these documents, by id.
pub fn document_titles(c: &Connection, ids: &[&str]) -> Result<HashMap<String, String>> {
    let mut titles = HashMap::new();
    // In parts, so a long list stays under SQLite's limit of values in one statement.
    for part in ids.chunks(500) {
        let marks = vec!["?"; part.len()].join(",");
        let mut st = c.prepare(&format!("SELECT id, title FROM library_documents WHERE id IN ({marks})"))?;
        for row in st.query_map(rusqlite::params_from_iter(part), |r| Ok((r.get::<_, String>(0)?, r.get::<_, String>(1)?)))? {
            let (id, title) = row?;
            titles.insert(id, title);
        }
    }
    Ok(titles)
}

pub fn doc_languages(c: &Connection, item_ids: &[String]) -> Result<HashSet<String>> {
    let mut out = HashSet::new();
    if item_ids.is_empty() {
        let mut st = c.prepare("SELECT DISTINCT language FROM library_documents WHERE text_status = 'ok'")?;
        for l in st.query_map([], |r| r.get::<_, String>(0))? {
            out.insert(l?);
        }
    } else {
        let marks = vec!["?"; item_ids.len()].join(",");
        let mut st = c.prepare(&format!("SELECT DISTINCT language FROM library_documents WHERE text_status = 'ok' AND item_id IN ({marks})"))?;
        for l in st.query_map(rusqlite::params_from_iter(item_ids), |r| r.get::<_, String>(0))? {
            out.insert(l?);
        }
    }
    Ok(out)
}

pub fn replace_chunks(c: &Connection, doc_id: &str, item_id: &str, chunks: &[Chunk]) -> Result<()> {
    c.execute("DELETE FROM library_chunks WHERE doc_id = ?", [doc_id])?;
    append_chunks(c, doc_id, item_id, chunks)
}

pub fn append_chunks(c: &Connection, doc_id: &str, item_id: &str, chunks: &[Chunk]) -> Result<()> {
    let mut st = c.prepare("INSERT INTO library_chunks (content, doc_id, item_id, page) VALUES (?, ?, ?, ?)")?;
    for ch in chunks {
        st.execute(params![ch.content, doc_id, item_id, ch.page])?;
    }
    Ok(())
}

pub fn search(c: &Connection, text: &str, item_id: Option<&str>, limit: i64) -> Result<Vec<Hit>> {
    let Some(q) = to_fts_query(text) else { return Ok(vec![]) };
    let limit = limit.clamp(1, 50);
    let sql = format!(
        "SELECT doc_id, item_id, page, content, snippet(library_chunks, 0, char(2), char(3), '…', 24) AS snippet, bm25(library_chunks) AS rank
         FROM library_chunks WHERE library_chunks MATCH ?1 {} ORDER BY rank LIMIT ?2",
        if item_id.is_some() { "AND item_id = ?3" } else { "" }
    );
    let mut st = c.prepare(&sql)?;
    let map = |r: &Row| -> rusqlite::Result<Hit> {
        let page: Value = match r.get_ref("page")? {
            rusqlite::types::ValueRef::Integer(i) => json!(i),
            rusqlite::types::ValueRef::Text(t) => json!(String::from_utf8_lossy(t).parse::<i64>().unwrap_or(0)),
            _ => json!(0),
        };
        Ok(Hit {
            doc_id: r.get("doc_id")?,
            item_id: r.get("item_id")?,
            page: page.as_i64().unwrap_or(0),
            snippet: r.get("snippet")?,
            content: r.get("content")?,
        })
    };
    let rows: Vec<Hit> = match item_id {
        Some(i) => st.query_map(params![q, limit, i], map)?.collect::<rusqlite::Result<_>>()?,
        None => st.query_map(params![q, limit], map)?.collect::<rusqlite::Result<_>>()?,
    };
    Ok(rows)
}

pub fn replace_codes(c: &Connection, doc_id: &str, item_id: &str, codes: &[CodeInput]) -> Result<i64> {
    c.execute("DELETE FROM library_codes WHERE doc_id = ?", [doc_id])?;
    let mut n = 0;
    let mut st = c.prepare(
        "INSERT INTO library_codes (doc_id, item_id, page, kind, code, code_key, table_title, meaning, cause, action, source) VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11)",
    )?;
    for code in codes {
        let printed = code.code.trim();
        if printed.is_empty() {
            continue;
        }
        for key in expand_code_keys(printed) {
            st.execute(params![doc_id, item_id, code.page, code.kind, printed, key, code.table_title, code.meaning, code.cause, code.action, code.source])?;
            n += 1;
        }
    }
    Ok(n)
}

pub fn list_codes(c: &Connection, item_id: &str) -> Result<Vec<Code>> {
    let mut st = c.prepare("SELECT * FROM library_codes WHERE item_id = ? ORDER BY doc_id, page, id")?;
    let rows = st.query_map([item_id], row_code)?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

/// Exact lookup by normalized key(s); earlier keys rank first.
pub fn find_codes(c: &Connection, keys: &[String], item_ids: &[String], limit: i64) -> Result<Vec<Code>> {
    let mut ks: Vec<String> = Vec::new();
    for k in keys.iter().map(|k| normalize_code(k)).filter(|k| !k.is_empty()) {
        if !ks.contains(&k) {
            ks.push(k);
        }
    }
    ks.truncate(12);
    if ks.is_empty() {
        return Ok(vec![]);
    }
    let ids: Vec<String> = item_ids.iter().take(50).cloned().collect();
    let sql = format!(
        "SELECT * FROM library_codes WHERE code_key IN ({}) {} ORDER BY id LIMIT ?",
        vec!["?"; ks.len()].join(","),
        if ids.is_empty() { String::new() } else { format!("AND item_id IN ({})", vec!["?"; ids.len()].join(",")) }
    );
    let mut args: Vec<Value> = ks.iter().map(|k| json!(k)).collect();
    args.extend(ids.iter().map(|i| json!(i)));
    args.push(json!(limit.clamp(1, 100)));
    let mut st = c.prepare(&sql)?;
    let params: Vec<Box<dyn rusqlite::ToSql>> = args
        .into_iter()
        .map(|v| -> Box<dyn rusqlite::ToSql> {
            match v {
                Value::Number(n) => Box::new(n.as_i64().unwrap_or(0)),
                Value::String(s) => Box::new(s),
                _ => Box::new(rusqlite::types::Null),
            }
        })
        .collect();
    let mut rows: Vec<Code> = st.query_map(rusqlite::params_from_iter(params.iter().map(|b| b.as_ref())), row_code)?.collect::<rusqlite::Result<_>>()?;
    rows.sort_by_key(|r| ks.iter().position(|k| *k == r.code_key).unwrap_or(usize::MAX));
    Ok(rows)
}

#[cfg(test)]
mod tests {
    use super::super::text::{chunk_pages, code_keys_in_text};
    use super::*;

    fn db() -> Connection {
        let c = Connection::open_in_memory().unwrap();
        migrate(&c).unwrap();
        c
    }

    fn input(name: &str) -> ItemInput {
        ItemInput { name: name.into(), category: "inverter".into(), brand: "Zyxel".into(), model: "ZX".into(), serial: String::new(), notes: String::new(), device_id: None }
    }

    #[test]
    fn indexes_text_and_finds_a_fault_code_on_the_right_page() {
        let c = db();
        let item = create_item(&c, "it1", &input("Zyxel inverter")).unwrap();
        let doc = create_document(
            &c,
            &DocInput { id: "d1", item_id: &item.id, title: "Manual", kind: "manual", filename: "m.pdf", mime_type: "application/pdf", size_bytes: 10, object_key: "d1.pdf", sha256: "x" },
        )
        .unwrap();
        assert_eq!(doc.text_status, "pending");
        let pages = vec!["Installation and safety overview.".to_string(), "Fault table\nFault QZ123: contact welding detected.".to_string()];
        replace_chunks(&c, "d1", "it1", &chunk_pages(&pages)).unwrap();
        let hits = search(&c, "what is fault QZ123", None, 10).unwrap();
        assert_eq!(hits[0].page, 2);
        assert!(hits[0].snippet.contains("\u{2}qz123\u{3}") || hits[0].snippet.contains("\u{2}QZ123\u{3}"));
        assert_eq!(list_items(&c).unwrap()[0].doc_count, Some(1));
        delete_item(&c, "it1").unwrap();
        assert!(search(&c, "QZ123", None, 10).unwrap().is_empty());
        assert!(get_document(&c, "d1").unwrap().is_none());
    }

    #[test]
    fn stores_code_rows_expanding_ranges_and_finds_them_by_key() {
        let c = db();
        create_item(&c, "it1", &input("Zyxel inverter")).unwrap();
        let rows = vec![
            CodeInput { page: 2, kind: "fault".into(), code: "44".into(), table_title: String::new(), meaning: "Firmware mismatch".into(), cause: String::new(), action: "Update".into(), source: "text".into() },
            CodeInput { page: 2, kind: "fault".into(), code: "54~56".into(), table_title: String::new(), meaning: "Range".into(), cause: String::new(), action: String::new(), source: "text".into() },
        ];
        assert_eq!(replace_codes(&c, "d1", "it1", &rows).unwrap(), 4);
        let found = find_codes(&c, &code_keys_in_text("o que e o erro 44 no meu zyxel?"), &["it1".into()], 24).unwrap();
        assert_eq!(found.len(), 1);
        assert_eq!(found[0].meaning, "Firmware mismatch");
        assert_eq!(find_codes(&c, &["55".into()], &[], 24).unwrap()[0].code, "54~56");
        assert!(find_codes(&c, &["44".into()], &["other".into()], 24).unwrap().is_empty());
    }
}

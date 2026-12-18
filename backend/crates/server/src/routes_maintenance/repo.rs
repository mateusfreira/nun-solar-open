//! Maintenance tables (module-owned, created on first use). Only
//! `maint_ownership` has code so far; tasks, logs and sent reminders are
//! created now and filled by the next deliveries.

use anyhow::Result;
use nunsolar_core::now_ms;
use rusqlite::{params, Connection, OptionalExtension, Row};
use serde::Serialize;

pub const SCHEMA: &str = "
CREATE TABLE IF NOT EXISTS maint_ownership (
  item_id TEXT PRIMARY KEY,              -- library_items.id
  purchased_at TEXT,                     -- 'YYYY-MM-DD'
  store TEXT NOT NULL DEFAULT '',
  price REAL,
  warranty_months INTEGER,
  warranty_until TEXT,                   -- 'YYYY-MM-DD'
  warranty_source TEXT NOT NULL DEFAULT 'typed',  -- 'catalog' | 'receipt' | 'typed'
  catalog_id TEXT,
  receipt_document_id TEXT,              -- library_documents.id of the receipt, when one was kept
  updated_at INTEGER NOT NULL            -- epoch ms
);
CREATE TABLE IF NOT EXISTS maint_tasks (
  id TEXT PRIMARY KEY,
  item_id TEXT,
  title TEXT NOT NULL,
  every_days INTEGER NOT NULL,
  last_done_at TEXT,
  next_due_at TEXT NOT NULL,
  template_id TEXT,
  notes TEXT NOT NULL DEFAULT '',
  active INTEGER NOT NULL DEFAULT 1,
  created_at INTEGER NOT NULL
);
CREATE TABLE IF NOT EXISTS maint_logs (
  id TEXT PRIMARY KEY,
  item_id TEXT,
  task_id TEXT,
  done_at TEXT NOT NULL,
  what TEXT NOT NULL,
  notes TEXT NOT NULL DEFAULT '',
  cost REAL,
  created_at INTEGER NOT NULL
);
CREATE TABLE IF NOT EXISTS maint_reminders_sent (
  key TEXT PRIMARY KEY,
  sent_at INTEGER NOT NULL
);
";

pub fn migrate(c: &Connection) -> Result<()> {
    c.execute_batch(SCHEMA)?;
    Ok(())
}

/// Purchase and warranty of one Library item (at most one row per item).
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Ownership {
    pub purchased_at: Option<String>,
    pub store: String,
    pub price: Option<f64>,
    pub warranty_months: Option<i64>,
    pub warranty_until: Option<String>,
    pub warranty_source: String,
    pub catalog_id: Option<String>,
    pub receipt_document_id: Option<String>,
    pub updated_at: i64,
}

fn row_ownership(r: &Row) -> rusqlite::Result<Ownership> {
    Ok(Ownership {
        purchased_at: r.get("purchased_at")?,
        store: r.get("store")?,
        price: r.get("price")?,
        warranty_months: r.get("warranty_months")?,
        warranty_until: r.get("warranty_until")?,
        warranty_source: r.get("warranty_source")?,
        catalog_id: r.get("catalog_id")?,
        receipt_document_id: r.get("receipt_document_id")?,
        updated_at: r.get("updated_at")?,
    })
}

pub fn get_ownership(c: &Connection, item_id: &str) -> Result<Option<Ownership>> {
    Ok(c.query_row("SELECT * FROM maint_ownership WHERE item_id = ?", [item_id], row_ownership).optional()?)
}

/// Full replace: `o.updated_at` is ignored, the row gets the current time.
pub fn put_ownership(c: &Connection, item_id: &str, o: &Ownership) -> Result<Ownership> {
    c.execute(
        "INSERT INTO maint_ownership (item_id, purchased_at, store, price, warranty_months, warranty_until, warranty_source, catalog_id, receipt_document_id, updated_at)
         VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10)
         ON CONFLICT(item_id) DO UPDATE SET purchased_at=?2, store=?3, price=?4, warranty_months=?5, warranty_until=?6,
           warranty_source=?7, catalog_id=?8, receipt_document_id=?9, updated_at=?10",
        params![item_id, o.purchased_at, o.store, o.price, o.warranty_months, o.warranty_until, o.warranty_source, o.catalog_id, o.receipt_document_id, now_ms()],
    )?;
    Ok(get_ownership(c, item_id)?.expect("just saved"))
}

/// Everything the module keeps about one Library item. The Library calls this
/// when it deletes the item, so the tables are created here when they are
/// not there yet.
pub fn delete_item_rows(c: &Connection, item_id: &str) -> Result<()> {
    migrate(c)?;
    c.execute("DELETE FROM maint_ownership WHERE item_id = ?", [item_id])?;
    c.execute("DELETE FROM maint_tasks WHERE item_id = ?", [item_id])?;
    c.execute("DELETE FROM maint_logs WHERE item_id = ?", [item_id])?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn db() -> Connection {
        let c = Connection::open_in_memory().unwrap();
        migrate(&c).unwrap();
        c
    }

    fn sample() -> Ownership {
        Ownership {
            purchased_at: Some("2025-03-10".into()),
            store: "Loja Solar Exemplo".into(),
            price: Some(4890.0),
            warranty_months: Some(24),
            warranty_until: Some("2027-03-10".into()),
            warranty_source: "receipt".into(),
            catalog_id: None,
            receipt_document_id: Some("doc1".into()),
            updated_at: 0,
        }
    }

    #[test]
    fn creates_the_four_tables() {
        let c = db();
        let mut st = c.prepare("SELECT name FROM sqlite_master WHERE type = 'table' AND name LIKE 'maint_%' ORDER BY name").unwrap();
        let names: Vec<String> = st.query_map([], |r| r.get(0)).unwrap().collect::<rusqlite::Result<_>>().unwrap();
        assert_eq!(names, ["maint_logs", "maint_ownership", "maint_reminders_sent", "maint_tasks"]);
    }

    #[test]
    fn saving_twice_replaces_the_row() {
        let c = db();
        assert_eq!(get_ownership(&c, "it1").unwrap(), None);
        let saved = put_ownership(&c, "it1", &sample()).unwrap();
        assert!(saved.updated_at > 0);
        assert_eq!(Ownership { updated_at: 0, ..saved }, sample());
        let cleared = Ownership {
            purchased_at: None,
            store: String::new(),
            price: None,
            warranty_months: None,
            warranty_until: None,
            receipt_document_id: None,
            warranty_source: "typed".into(),
            ..sample()
        };
        let again = put_ownership(&c, "it1", &cleared).unwrap();
        assert_eq!(Ownership { updated_at: 0, ..again }, cleared);
        assert_eq!(c.query_row("SELECT COUNT(*) FROM maint_ownership", [], |r| r.get::<_, i64>(0)).unwrap(), 1);
    }

    #[test]
    fn deleting_an_item_removes_its_ownership_tasks_and_logs_only() {
        let c = db();
        for item in ["it1", "it2"] {
            put_ownership(&c, item, &sample()).unwrap();
            c.execute(
                "INSERT INTO maint_tasks (id, item_id, title, every_days, next_due_at, created_at) VALUES (?1, ?2, 'Clean', 90, '2026-01-01', 1)",
                params![format!("t-{item}"), item],
            )
            .unwrap();
            c.execute("INSERT INTO maint_logs (id, item_id, done_at, what, created_at) VALUES (?1, ?2, '2025-10-01', 'Cleaned', 1)", params![format!("l-{item}"), item]).unwrap();
        }
        delete_item_rows(&c, "it1").unwrap();
        let count = |table: &str, item: &str| c.query_row(&format!("SELECT COUNT(*) FROM {table} WHERE item_id = ?"), [item], |r| r.get::<_, i64>(0)).unwrap();
        for table in ["maint_ownership", "maint_tasks", "maint_logs"] {
            assert_eq!((count(table, "it1"), count(table, "it2")), (0, 1), "{table}");
        }
    }

    #[test]
    fn deleting_works_before_the_tables_exist() {
        let c = Connection::open_in_memory().unwrap();
        delete_item_rows(&c, "it1").unwrap();
    }
}

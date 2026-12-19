//! Maintenance tables (module-owned, created on first use): the purchase
//! and warranty of an item, its recurring tasks, the log of what was done
//! with its photos, and the reminders already sent.

use std::collections::HashSet;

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
  key TEXT PRIMARY KEY,                  -- see `reminders`
  sent_at INTEGER NOT NULL               -- epoch ms
);
CREATE TABLE IF NOT EXISTS maint_log_photos (
  log_id TEXT NOT NULL,                  -- maint_logs.id
  document_id TEXT NOT NULL,             -- library_documents.id (a document of the log's item)
  PRIMARY KEY (log_id, document_id)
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

/// Every item's purchase row that has a warranty end date, with the item id.
pub fn warranties(c: &Connection) -> Result<Vec<(String, Ownership)>> {
    let mut st = c.prepare("SELECT * FROM maint_ownership WHERE warranty_until IS NOT NULL")?;
    let rows = st.query_map([], |r| Ok((r.get("item_id")?, row_ownership(r)?)))?.collect::<rusqlite::Result<Vec<_>>>()?;
    Ok(rows)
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

/// A recurring task of one Library item, or of the whole house (`item_id` null).
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Task {
    pub id: String,
    pub item_id: Option<String>,
    pub title: String,
    pub every_days: i64,
    pub last_done_at: Option<String>,
    pub next_due_at: String,
    pub template_id: Option<String>,
    pub notes: String,
    pub active: bool,
    pub created_at: i64,
}

/// One maintenance that happened: from a task, or on its own (`task_id` null).
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Log {
    pub id: String,
    pub item_id: Option<String>,
    pub task_id: Option<String>,
    pub done_at: String,
    pub what: String,
    pub notes: String,
    pub cost: Option<f64>,
    pub created_at: i64,
}

fn row_task(r: &Row) -> rusqlite::Result<Task> {
    Ok(Task {
        id: r.get("id")?,
        item_id: r.get("item_id")?,
        title: r.get("title")?,
        every_days: r.get("every_days")?,
        last_done_at: r.get("last_done_at")?,
        next_due_at: r.get("next_due_at")?,
        template_id: r.get("template_id")?,
        notes: r.get("notes")?,
        active: r.get::<_, i64>("active")? != 0,
        created_at: r.get("created_at")?,
    })
}

fn row_log(r: &Row) -> rusqlite::Result<Log> {
    Ok(Log {
        id: r.get("id")?,
        item_id: r.get("item_id")?,
        task_id: r.get("task_id")?,
        done_at: r.get("done_at")?,
        what: r.get("what")?,
        notes: r.get("notes")?,
        cost: r.get("cost")?,
        created_at: r.get("created_at")?,
    })
}

pub fn get_task(c: &Connection, id: &str) -> Result<Option<Task>> {
    Ok(c.query_row("SELECT * FROM maint_tasks WHERE id = ?", [id], row_task).optional()?)
}

/// The tasks of an item, active or not: the next one due first, then by title.
pub fn item_tasks(c: &Connection, item_id: &str) -> Result<Vec<Task>> {
    let mut st = c.prepare("SELECT * FROM maint_tasks WHERE item_id = ? ORDER BY next_due_at ASC, title ASC, created_at ASC, rowid ASC")?;
    let rows = st.query_map([item_id], row_task)?.collect::<rusqlite::Result<Vec<_>>>()?;
    Ok(rows)
}

/// Every task of the house, of an item or not, active or not, in the same order.
pub fn all_tasks(c: &Connection) -> Result<Vec<Task>> {
    let mut st = c.prepare("SELECT * FROM maint_tasks ORDER BY next_due_at ASC, title ASC, created_at ASC, rowid ASC")?;
    let rows = st.query_map([], row_task)?.collect::<rusqlite::Result<Vec<_>>>()?;
    Ok(rows)
}

pub fn insert_task(c: &Connection, t: &Task) -> Result<()> {
    c.execute(
        "INSERT INTO maint_tasks (id, item_id, title, every_days, last_done_at, next_due_at, template_id, notes, active, created_at)
         VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10)",
        params![t.id, t.item_id, t.title, t.every_days, t.last_done_at, t.next_due_at, t.template_id, t.notes, t.active as i64, t.created_at],
    )?;
    Ok(())
}

/// Saves every field but `id` and `created_at`.
pub fn update_task(c: &Connection, t: &Task) -> Result<()> {
    c.execute(
        "UPDATE maint_tasks SET item_id=?2, title=?3, every_days=?4, last_done_at=?5, next_due_at=?6, template_id=?7, notes=?8, active=?9 WHERE id=?1",
        params![t.id, t.item_id, t.title, t.every_days, t.last_done_at, t.next_due_at, t.template_id, t.notes, t.active as i64],
    )?;
    Ok(())
}

/// Removes the task. Its logs stay as history, no longer tied to a task.
pub fn delete_task(c: &Connection, id: &str) -> Result<()> {
    let tx = c.unchecked_transaction()?;
    tx.execute("UPDATE maint_logs SET task_id = NULL WHERE task_id = ?", [id])?;
    tx.execute("DELETE FROM maint_tasks WHERE id = ?", [id])?;
    tx.commit()?;
    Ok(())
}

/// A task was done: its new dates and the log of it, saved together.
pub fn save_done(c: &Connection, task: &Task, log: &Log) -> Result<()> {
    let tx = c.unchecked_transaction()?;
    update_task(&tx, task)?;
    insert_log(&tx, log)?;
    tx.commit()?;
    Ok(())
}

pub fn get_log(c: &Connection, id: &str) -> Result<Option<Log>> {
    Ok(c.query_row("SELECT * FROM maint_logs WHERE id = ?", [id], row_log).optional()?)
}

/// The history of an item: the latest day first, then the latest recorded.
pub fn item_logs(c: &Connection, item_id: &str) -> Result<Vec<Log>> {
    let mut st = c.prepare("SELECT * FROM maint_logs WHERE item_id = ? ORDER BY done_at DESC, created_at DESC, rowid DESC")?;
    let rows = st.query_map([item_id], row_log)?.collect::<rusqlite::Result<Vec<_>>>()?;
    Ok(rows)
}

/// The latest `limit` logs of the whole house, of an item or not, in the same order.
pub fn latest_logs(c: &Connection, limit: i64) -> Result<Vec<Log>> {
    let mut st = c.prepare("SELECT * FROM maint_logs ORDER BY done_at DESC, created_at DESC, rowid DESC LIMIT ?")?;
    let rows = st.query_map([limit], row_log)?.collect::<rusqlite::Result<Vec<_>>>()?;
    Ok(rows)
}

pub fn insert_log(c: &Connection, l: &Log) -> Result<()> {
    c.execute(
        "INSERT INTO maint_logs (id, item_id, task_id, done_at, what, notes, cost, created_at) VALUES (?1,?2,?3,?4,?5,?6,?7,?8)",
        params![l.id, l.item_id, l.task_id, l.done_at, l.what, l.notes, l.cost, l.created_at],
    )?;
    Ok(())
}

/// Removes the log and the links to its photos. The photos stay in the Library.
pub fn delete_log(c: &Connection, id: &str) -> Result<()> {
    let tx = c.unchecked_transaction()?;
    tx.execute("DELETE FROM maint_log_photos WHERE log_id = ?", [id])?;
    tx.execute("DELETE FROM maint_logs WHERE id = ?", [id])?;
    tx.commit()?;
    Ok(())
}

/// Links a Library document to a log as its photo. Linking it twice is the same as once.
pub fn add_photo(c: &Connection, log_id: &str, document_id: &str) -> Result<()> {
    c.execute("INSERT OR IGNORE INTO maint_log_photos (log_id, document_id) VALUES (?1, ?2)", [log_id, document_id])?;
    Ok(())
}

/// The photos of these logs as (log id, document id), each log's in the order they were added.
pub fn photos(c: &Connection, log_ids: &[&str]) -> Result<Vec<(String, String)>> {
    let mut rows = vec![];
    // In parts, so a long history stays under SQLite's limit of values in one statement.
    for part in log_ids.chunks(500) {
        let marks = vec!["?"; part.len()].join(",");
        let mut st = c.prepare(&format!("SELECT log_id, document_id FROM maint_log_photos WHERE log_id IN ({marks}) ORDER BY rowid ASC"))?;
        for row in st.query_map(rusqlite::params_from_iter(part), |r| Ok((r.get(0)?, r.get(1)?)))? {
            rows.push(row?);
        }
    }
    Ok(rows)
}

/// The keys of the reminders already sent.
pub fn sent_keys(c: &Connection) -> Result<HashSet<String>> {
    let mut st = c.prepare("SELECT key FROM maint_reminders_sent")?;
    let keys = st.query_map([], |r| r.get(0))?.collect::<rusqlite::Result<HashSet<String>>>()?;
    Ok(keys)
}

/// Records reminders as sent at `now` (epoch ms). A key already there keeps its time.
pub fn mark_sent(c: &Connection, keys: &[String], now: i64) -> Result<()> {
    for key in keys {
        c.execute("INSERT OR IGNORE INTO maint_reminders_sent (key, sent_at) VALUES (?1, ?2)", params![key, now])?;
    }
    Ok(())
}

/// Forgets the reminders sent before `before` (epoch ms).
pub fn prune_sent(c: &Connection, before: i64) -> Result<usize> {
    Ok(c.execute("DELETE FROM maint_reminders_sent WHERE sent_at < ?", [before])?)
}

/// Whether the module holds nothing yet: no purchase, no task and no log.
pub fn is_empty(c: &Connection) -> Result<bool> {
    let rows: i64 = c.query_row("SELECT (SELECT COUNT(*) FROM maint_ownership) + (SELECT COUNT(*) FROM maint_tasks) + (SELECT COUNT(*) FROM maint_logs)", [], |r| r.get(0))?;
    Ok(rows == 0)
}

/// Everything the module keeps about one Library item. The Library calls this
/// when it deletes the item, so the tables are created here when they are
/// not there yet.
pub fn delete_item_rows(c: &Connection, item_id: &str) -> Result<()> {
    migrate(c)?;
    c.execute("DELETE FROM maint_ownership WHERE item_id = ?", [item_id])?;
    c.execute("DELETE FROM maint_tasks WHERE item_id = ?", [item_id])?;
    c.execute("DELETE FROM maint_log_photos WHERE log_id IN (SELECT id FROM maint_logs WHERE item_id = ?)", [item_id])?;
    c.execute("DELETE FROM maint_logs WHERE item_id = ?", [item_id])?;
    Ok(())
}

/// The links to one Library document. The Library calls this when it deletes
/// the document, as it calls `delete_item_rows` for an item.
pub fn delete_document_rows(c: &Connection, document_id: &str) -> Result<()> {
    migrate(c)?;
    c.execute("DELETE FROM maint_log_photos WHERE document_id = ?", [document_id])?;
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
    fn creates_the_five_tables() {
        let c = db();
        let mut st = c.prepare("SELECT name FROM sqlite_master WHERE type = 'table' AND name LIKE 'maint_%' ORDER BY name").unwrap();
        let names: Vec<String> = st.query_map([], |r| r.get(0)).unwrap().collect::<rusqlite::Result<_>>().unwrap();
        assert_eq!(names, ["maint_log_photos", "maint_logs", "maint_ownership", "maint_reminders_sent", "maint_tasks"]);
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

    fn task(id: &str, item: &str, title: &str, next: &str) -> Task {
        Task {
            id: id.into(),
            item_id: Some(item.into()),
            title: title.into(),
            every_days: 90,
            last_done_at: None,
            next_due_at: next.into(),
            template_id: Some("panel-clean".into()),
            notes: String::new(),
            active: true,
            created_at: 1,
        }
    }

    fn log(id: &str, item: &str, task: Option<&str>, done: &str, created_at: i64) -> Log {
        Log {
            id: id.into(),
            item_id: Some(item.into()),
            task_id: task.map(Into::into),
            done_at: done.into(),
            what: "Limpar os painéis".into(),
            notes: String::new(),
            cost: Some(120.0),
            created_at,
        }
    }

    #[test]
    fn a_task_is_saved_read_and_changed() {
        let c = db();
        assert_eq!(get_task(&c, "t1").unwrap(), None);
        let t = task("t1", "it1", "Limpar os painéis", "2026-03-10");
        insert_task(&c, &t).unwrap();
        assert_eq!(get_task(&c, "t1").unwrap(), Some(t.clone()));
        let changed = Task {
            item_id: None,
            title: "Outra".into(),
            every_days: 30,
            last_done_at: Some("2026-03-01".into()),
            next_due_at: "2026-03-31".into(),
            template_id: None,
            notes: "n".into(),
            active: false,
            ..t
        };
        update_task(&c, &Task { created_at: 999, ..changed.clone() }).unwrap();
        assert_eq!(get_task(&c, "t1").unwrap(), Some(changed), "created_at is not changed");
    }

    #[test]
    fn tasks_come_by_next_date_then_title_and_only_of_the_item() {
        let c = db();
        for t in [
            task("t1", "it1", "Reapertar", "2026-06-01"),
            task("t2", "it1", "Limpar", "2026-03-10"),
            task("t3", "it1", "Conferir", "2026-06-01"),
            Task { active: false, ..task("t4", "it1", "Parada", "2026-01-01") },
            task("t5", "it2", "De outro item", "2026-01-01"),
            Task { item_id: None, ..task("t6", "", "Da casa", "2026-01-01") },
        ] {
            insert_task(&c, &t).unwrap();
        }
        let ids: Vec<String> = item_tasks(&c, "it1").unwrap().into_iter().map(|t| t.id).collect();
        assert_eq!(ids, ["t4", "t2", "t3", "t1"]);
    }

    #[test]
    fn logs_come_latest_day_first_then_latest_recorded() {
        let c = db();
        for l in [
            log("l1", "it1", None, "2026-03-10", 1),
            log("l2", "it1", None, "2026-04-01", 2),
            log("l3", "it1", None, "2026-03-10", 3),
            log("l4", "it1", None, "2026-03-10", 3),
            log("l5", "it2", None, "2026-05-01", 4),
        ] {
            insert_log(&c, &l).unwrap();
        }
        let ids: Vec<String> = item_logs(&c, "it1").unwrap().into_iter().map(|l| l.id).collect();
        assert_eq!(ids, ["l2", "l4", "l3", "l1"]);
        assert_eq!(get_log(&c, "l2").unwrap(), Some(log("l2", "it1", None, "2026-04-01", 2)));
        delete_log(&c, "l2").unwrap();
        assert_eq!(get_log(&c, "l2").unwrap(), None);
    }

    #[test]
    fn deleting_a_task_keeps_its_logs_without_the_task() {
        let c = db();
        insert_task(&c, &task("t1", "it1", "Limpar", "2026-03-10")).unwrap();
        insert_task(&c, &task("t2", "it1", "Reapertar", "2026-03-10")).unwrap();
        insert_log(&c, &log("l1", "it1", Some("t1"), "2026-03-10", 1)).unwrap();
        insert_log(&c, &log("l2", "it1", Some("t2"), "2026-03-10", 2)).unwrap();
        delete_task(&c, "t1").unwrap();
        assert_eq!(get_task(&c, "t1").unwrap(), None);
        assert_eq!(get_log(&c, "l1").unwrap().unwrap().task_id, None);
        assert_eq!(get_log(&c, "l2").unwrap().unwrap().task_id.as_deref(), Some("t2"));
    }

    #[test]
    fn a_done_task_saves_its_dates_and_the_log_together() {
        let c = db();
        let t = task("t1", "it1", "Limpar", "2026-03-10");
        insert_task(&c, &t).unwrap();
        let done = Task { last_done_at: Some("2026-03-10".into()), next_due_at: "2026-06-08".into(), ..t };
        save_done(&c, &done, &log("l1", "it1", Some("t1"), "2026-03-10", 5)).unwrap();
        assert_eq!(get_task(&c, "t1").unwrap(), Some(done));
        assert_eq!(item_logs(&c, "it1").unwrap().len(), 1);
    }

    #[test]
    fn deleting_works_before_the_tables_exist() {
        let c = Connection::open_in_memory().unwrap();
        delete_item_rows(&c, "it1").unwrap();
        let c = Connection::open_in_memory().unwrap();
        delete_document_rows(&c, "d1").unwrap();
    }

    fn links(c: &Connection) -> Vec<(String, String)> {
        let mut st = c.prepare("SELECT log_id, document_id FROM maint_log_photos ORDER BY rowid").unwrap();
        st.query_map([], |r| Ok((r.get(0)?, r.get(1)?))).unwrap().collect::<rusqlite::Result<_>>().unwrap()
    }

    fn pair(log: &str, document: &str) -> (String, String) {
        (log.to_string(), document.to_string())
    }

    #[test]
    fn photos_come_in_the_order_they_were_added_and_only_of_the_logs_asked() {
        let c = db();
        for (log, document) in [("l1", "d2"), ("l2", "d3"), ("l1", "d1"), ("l1", "d2"), ("l3", "d4")] {
            add_photo(&c, log, document).unwrap();
        }
        assert_eq!(photos(&c, &["l1", "l2"]).unwrap(), [pair("l1", "d2"), pair("l2", "d3"), pair("l1", "d1")], "the same photo twice is one link");
        assert_eq!(photos(&c, &["l9"]).unwrap(), []);
        assert_eq!(photos(&c, &[]).unwrap(), []);
    }

    #[test]
    fn a_long_history_is_asked_in_parts() {
        let c = db();
        let ids: Vec<String> = (0..1201).map(|n| format!("l{n}")).collect();
        for log in ["l0", "l499", "l500", "l1200"] {
            add_photo(&c, log, "d1").unwrap();
            add_photo(&c, log, "d2").unwrap();
        }
        let asked: Vec<&str> = ids.iter().map(String::as_str).collect();
        let found = photos(&c, &asked).unwrap();
        assert_eq!(found, ["l0", "l499", "l500", "l1200"].iter().flat_map(|l| [pair(l, "d1"), pair(l, "d2")]).collect::<Vec<_>>());
    }

    #[test]
    fn the_links_go_with_the_log_the_document_or_the_item() {
        let c = db();
        insert_log(&c, &log("l1", "it1", None, "2026-03-10", 1)).unwrap();
        insert_log(&c, &log("l2", "it1", None, "2026-03-11", 2)).unwrap();
        insert_log(&c, &log("l3", "it2", None, "2026-03-12", 3)).unwrap();
        for (log, document) in [("l1", "d1"), ("l1", "d2"), ("l2", "d2"), ("l3", "d3")] {
            add_photo(&c, log, document).unwrap();
        }
        delete_document_rows(&c, "d2").unwrap();
        assert_eq!(links(&c), [pair("l1", "d1"), pair("l3", "d3")], "a deleted document");
        add_photo(&c, "l2", "d4").unwrap();
        delete_log(&c, "l1").unwrap();
        assert_eq!(links(&c), [pair("l3", "d3"), pair("l2", "d4")], "a deleted log");
        delete_item_rows(&c, "it1").unwrap();
        assert_eq!(links(&c), [pair("l3", "d3")], "a deleted item takes the links of its logs");
    }

    #[test]
    fn sent_reminders_are_kept_once_and_pruned_by_age() {
        let c = db();
        assert!(sent_keys(&c).unwrap().is_empty());
        mark_sent(&c, &["task:t1:2026-03-10:0".to_string(), "warranty:it1:2027-03-10:60".to_string()], 1_000).unwrap();
        mark_sent(&c, &["task:t1:2026-03-10:0".to_string(), "task:t1:2026-03-10:1".to_string()], 5_000).unwrap();
        assert_eq!(sent_keys(&c).unwrap().len(), 3);
        assert_eq!(prune_sent(&c, 5_000).unwrap(), 2, "the first two were sent at 1000; sending one again did not renew it");
        assert_eq!(sent_keys(&c).unwrap(), HashSet::from(["task:t1:2026-03-10:1".to_string()]));
    }

    #[test]
    fn empty_until_something_is_saved() {
        let c = db();
        assert!(is_empty(&c).unwrap());
        add_photo(&c, "l1", "d1").unwrap();
        mark_sent(&c, &["k".to_string()], 1).unwrap();
        assert!(is_empty(&c).unwrap(), "photos and reminders alone do not count");
        insert_log(&c, &log("l1", "it1", None, "2026-03-10", 1)).unwrap();
        assert!(!is_empty(&c).unwrap());
    }
}

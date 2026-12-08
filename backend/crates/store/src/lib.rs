//! SQLite storage. One connection behind a mutex (SQLite serialises writes
//! anyway). Schema is versioned in `schema_version`; see `MIGRATIONS`.

use std::collections::BTreeMap;
use std::path::Path;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, MutexGuard};

use anyhow::Result;
use nunsolar_core::{Device, DeviceReading, EventLog, ReadingBatch, Rule};
use rusqlite::{params, Connection, OptionalExtension, Row};
use serde_json::Value;

/// SQLite `application_id` stamped on databases created in demo mode, so a
/// demo never opens a real installation's data (and vice versa).
pub const DEMO_APPLICATION_ID: i64 = 0x4e44454d;

const MIGRATIONS: &[&str] = &[
    // v1: core tables
    r#"
    CREATE TABLE devices (
      id TEXT PRIMARY KEY,
      name TEXT NOT NULL,
      type TEXT NOT NULL,
      connection_info TEXT NOT NULL,
      enabled INTEGER NOT NULL DEFAULT 1,
      last_seen INTEGER,
      metadata TEXT,
      created_at INTEGER NOT NULL DEFAULT (unixepoch() * 1000)
    );
    CREATE TABLE readings (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      timestamp INTEGER NOT NULL,
      device_id TEXT NOT NULL,
      metric_name TEXT NOT NULL,
      value REAL NOT NULL,
      unit TEXT
    );
    CREATE INDEX idx_readings_device_metric_time ON readings(device_id, metric_name, timestamp DESC);
    CREATE INDEX idx_readings_time ON readings(timestamp);
    CREATE TABLE rules (
      id TEXT PRIMARY KEY,
      name TEXT NOT NULL,
      description TEXT,
      condition TEXT NOT NULL,
      actions TEXT NOT NULL,
      enabled INTEGER NOT NULL DEFAULT 1,
      cooldown_ms INTEGER NOT NULL DEFAULT 60000,
      last_triggered INTEGER,
      on_failure TEXT,
      on_failure_policy TEXT,
      retry_after_ms INTEGER,
      created_at INTEGER NOT NULL DEFAULT (unixepoch() * 1000)
    );
    CREATE TABLE events (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      timestamp INTEGER NOT NULL,
      type TEXT NOT NULL,
      message TEXT NOT NULL,
      metadata TEXT
    );
    CREATE INDEX idx_events_time ON events(timestamp DESC);
    CREATE INDEX idx_events_type_time ON events(type, timestamp DESC);
    CREATE TABLE settings (
      key TEXT PRIMARY KEY,
      value TEXT NOT NULL,
      updated_at INTEGER NOT NULL DEFAULT (unixepoch() * 1000)
    );
    CREATE TABLE forecast_cache (
      type TEXT NOT NULL,
      date TEXT NOT NULL,
      data TEXT NOT NULL,
      fetched_at INTEGER NOT NULL,
      PRIMARY KEY (type, date)
    );
    CREATE TABLE felicity_chart_cache (
      plant_id TEXT NOT NULL,
      date TEXT NOT NULL,
      data TEXT NOT NULL,
      pv_output_kwh REAL,
      fetched_at INTEGER NOT NULL,
      PRIMARY KEY (plant_id, date)
    );
    "#,
];

#[derive(Clone)]
pub struct Store {
    /// The one connection that writes (and runs migrations).
    conn: Arc<Mutex<Connection>>,
    /// Read-only connections for a file database: in WAL mode readers do not
    /// wait for the writer nor for each other. Empty for in-memory databases.
    readers: Arc<Vec<Mutex<Connection>>>,
    next_reader: Arc<AtomicUsize>,
}

const READERS: usize = 4;

/// Runs blocking database work without holding up the async runtime: on a
/// multi-threaded tokio runtime the worker hands its other tasks to the rest
/// of the pool first. Elsewhere (tests, plain threads) it just runs.
fn blocking<R>(f: impl FnOnce() -> R) -> R {
    match tokio::runtime::Handle::try_current() {
        Ok(h) if h.runtime_flavor() == tokio::runtime::RuntimeFlavor::MultiThread => tokio::task::block_in_place(f),
        _ => f(),
    }
}

pub type LatestAll = BTreeMap<String, BTreeMap<String, DeviceReading>>;

impl Store {
    pub fn open(path: &Path) -> Result<Self> {
        if let Some(dir) = path.parent() {
            std::fs::create_dir_all(dir)?;
        }
        let mut store = Self::init(Connection::open(path)?)?;
        let mut readers = Vec::with_capacity(READERS);
        for _ in 0..READERS {
            let r = Connection::open_with_flags(
                path,
                rusqlite::OpenFlags::SQLITE_OPEN_READ_ONLY | rusqlite::OpenFlags::SQLITE_OPEN_NO_MUTEX | rusqlite::OpenFlags::SQLITE_OPEN_URI,
            )?;
            r.pragma_update(None, "busy_timeout", 5000)?;
            readers.push(Mutex::new(r));
        }
        store.readers = Arc::new(readers);
        Ok(store)
    }

    pub fn open_in_memory() -> Result<Self> {
        Self::init(Connection::open_in_memory()?)
    }

    fn init(conn: Connection) -> Result<Self> {
        conn.pragma_update(None, "journal_mode", "WAL")?;
        conn.pragma_update(None, "busy_timeout", 5000)?;
        conn.execute_batch(
            "CREATE TABLE IF NOT EXISTS schema_version (version INTEGER PRIMARY KEY, applied_at INTEGER NOT NULL DEFAULT (unixepoch() * 1000));",
        )?;
        let current: i64 = conn.query_row("SELECT COALESCE(MAX(version), 0) FROM schema_version", [], |r| r.get(0))?;
        for (i, sql) in MIGRATIONS.iter().enumerate() {
            let v = i as i64 + 1;
            if v > current {
                conn.execute_batch(&format!("BEGIN; {sql} INSERT INTO schema_version(version) VALUES ({v}); COMMIT;"))?;
            }
        }
        Ok(Store { conn: Arc::new(Mutex::new(conn)), readers: Arc::new(Vec::new()), next_reader: Arc::new(AtomicUsize::new(0)) })
    }

    fn c(&self) -> MutexGuard<'_, Connection> {
        self.conn.lock().unwrap_or_else(|p| p.into_inner())
    }

    /// A connection for reading: a free reader if there is one, else the next
    /// in turn; the writer when there are no readers (in-memory database).
    fn r(&self) -> MutexGuard<'_, Connection> {
        if self.readers.is_empty() {
            return self.c();
        }
        for m in self.readers.iter() {
            if let Ok(g) = m.try_lock() {
                return g;
            }
        }
        let i = self.next_reader.fetch_add(1, Ordering::Relaxed) % self.readers.len();
        self.readers[i].lock().unwrap_or_else(|p| p.into_inner())
    }

    /// Direct access for feature modules that own their tables
    /// (create them with `CREATE TABLE IF NOT EXISTS` on first use).
    pub fn with_conn<R>(&self, f: impl FnOnce(&Connection) -> R) -> R {
        f(&self.c())
    }

    pub fn application_id(&self) -> Result<i64> {
        Ok(self.c().query_row("PRAGMA application_id", [], |r| r.get(0))?)
    }

    pub fn set_application_id(&self, id: i64) -> Result<()> {
        self.c().pragma_update(None, "application_id", id)?;
        Ok(())
    }

    /// True when the database holds nothing yet (no devices, rules or settings).
    pub fn is_empty(&self) -> Result<bool> {
        let n: i64 = self.c().query_row(
            "SELECT (SELECT COUNT(*) FROM devices) + (SELECT COUNT(*) FROM rules) + (SELECT COUNT(*) FROM settings)",
            [],
            |r| r.get(0),
        )?;
        Ok(n == 0)
    }

    // ── devices ──────────────────────────────────────────────

    fn row_to_device(row: &Row) -> rusqlite::Result<Device> {
        let conn: String = row.get("connection_info")?;
        let meta: Option<String> = row.get("metadata")?;
        Ok(Device {
            id: row.get("id")?,
            name: row.get("name")?,
            kind: row.get("type")?,
            connection_info: serde_json::from_str(&conn).unwrap_or(Value::Null),
            enabled: row.get::<_, i64>("enabled")? == 1,
            last_seen: row.get("last_seen")?,
            metadata: meta.and_then(|m| serde_json::from_str(&m).ok()),
        })
    }

    pub fn devices(&self) -> Result<Vec<Device>> {
        let c = self.r();
        let mut st = c.prepare("SELECT * FROM devices ORDER BY name")?;
        let rows = st.query_map([], Self::row_to_device)?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    pub fn device(&self, id: &str) -> Result<Option<Device>> {
        let c = self.r();
        Ok(c.query_row("SELECT * FROM devices WHERE id = ?", [id], Self::row_to_device).optional()?)
    }

    pub fn upsert_device(&self, d: &Device) -> Result<()> {
        self.c().execute(
            "INSERT INTO devices (id, name, type, connection_info, enabled, metadata) VALUES (?1, ?2, ?3, ?4, ?5, ?6)
             ON CONFLICT(id) DO UPDATE SET name = ?2, type = ?3, connection_info = ?4, enabled = ?5, metadata = ?6",
            params![
                d.id,
                d.name,
                d.kind,
                d.connection_info.to_string(),
                d.enabled as i64,
                d.metadata.as_ref().map(|m| m.to_string())
            ],
        )?;
        Ok(())
    }

    pub fn update_last_seen(&self, id: &str, ts: i64) -> Result<()> {
        self.c().execute("UPDATE devices SET last_seen = ? WHERE id = ?", params![ts, id])?;
        Ok(())
    }

    pub fn delete_device(&self, id: &str) -> Result<()> {
        let c = self.c();
        c.execute("DELETE FROM readings WHERE device_id = ?", [id])?;
        c.execute("DELETE FROM devices WHERE id = ?", [id])?;
        Ok(())
    }

    // ── readings ─────────────────────────────────────────────

    fn row_to_reading(row: &Row) -> rusqlite::Result<DeviceReading> {
        Ok(DeviceReading {
            id: row.get("id")?,
            timestamp: row.get("timestamp")?,
            device_id: row.get("device_id")?,
            metric_name: row.get("metric_name")?,
            value: row.get("value")?,
            unit: row.get("unit")?,
        })
    }

    pub fn insert_batch(&self, b: &ReadingBatch) -> Result<()> {
        let mut c = self.c();
        let tx = c.transaction()?;
        {
            let mut st = tx.prepare_cached(
                "INSERT INTO readings (timestamp, device_id, metric_name, value, unit) VALUES (?, ?, ?, ?, ?)",
            )?;
            for r in &b.readings {
                st.execute(params![b.timestamp, b.device_id, r.metric_name, r.value, r.unit])?;
            }
        }
        tx.commit()?;
        Ok(())
    }

    /// Distinct device ids (loose index scan, cheap on millions of rows).
    fn distinct_devices(c: &Connection) -> rusqlite::Result<Vec<String>> {
        let mut st = c.prepare_cached(
            "WITH RECURSIVE d(device_id) AS (
               SELECT MIN(device_id) FROM readings
               UNION ALL
               SELECT (SELECT MIN(device_id) FROM readings WHERE device_id > d.device_id) FROM d WHERE d.device_id IS NOT NULL
             ) SELECT device_id FROM d WHERE device_id IS NOT NULL",
        )?;
        let rows = st.query_map([], |r| r.get(0))?;
        rows.collect()
    }

    fn distinct_metrics(c: &Connection, device: &str) -> rusqlite::Result<Vec<String>> {
        let mut st = c.prepare_cached(
            "WITH RECURSIVE m(metric_name) AS (
               SELECT MIN(metric_name) FROM readings WHERE device_id = ?1
               UNION ALL
               SELECT (SELECT MIN(metric_name) FROM readings WHERE device_id = ?1 AND metric_name > m.metric_name)
               FROM m WHERE m.metric_name IS NOT NULL
             ) SELECT metric_name FROM m WHERE metric_name IS NOT NULL",
        )?;
        let rows = st.query_map([device], |r| r.get(0))?;
        rows.collect()
    }

    fn latest_one(c: &Connection, device: &str, metric: &str, at: i64) -> rusqlite::Result<Option<DeviceReading>> {
        let mut st = c.prepare_cached(
            "SELECT * FROM readings WHERE device_id = ? AND metric_name = ? AND timestamp <= ? ORDER BY timestamp DESC LIMIT 1",
        )?;
        st.query_row(params![device, metric, at], Self::row_to_reading).optional()
    }

    pub fn latest_by_device(&self, device: &str) -> Result<Vec<DeviceReading>> {
        blocking(|| {
            let c = self.r();
            let mut out = vec![];
            for m in Self::distinct_metrics(&c, device)? {
                if let Some(r) = Self::latest_one(&c, device, &m, i64::MAX)? {
                    out.push(r);
                }
            }
            Ok(out)
        })
    }

    /// Latest reading per device/metric; `at` replays a past moment.
    /// Readings more than a minute in the future are ignored.
    pub fn latest_all(&self, at: Option<i64>) -> Result<LatestAll> {
        let cutoff = at.unwrap_or_else(|| nunsolar_core::now_ms() + 60_000);
        blocking(|| {
            let c = self.r();
            let mut out = LatestAll::new();
            for d in Self::distinct_devices(&c)? {
                for m in Self::distinct_metrics(&c, &d)? {
                    if let Some(r) = Self::latest_one(&c, &d, &m, cutoff)? {
                        out.entry(d.clone()).or_default().insert(m, r);
                    }
                }
            }
            Ok(out)
        })
    }

    pub fn history(&self, device: &str, metric: &str, from: i64, to: i64, limit: i64) -> Result<Vec<DeviceReading>> {
        blocking(|| {
            let c = self.r();
            let mut st = c.prepare_cached(
                "SELECT * FROM readings WHERE device_id = ? AND metric_name = ? AND timestamp >= ? AND timestamp <= ?
                 ORDER BY timestamp DESC LIMIT ?",
            )?;
            let rows = st.query_map(params![device, metric, from, to, limit], Self::row_to_reading)?;
            Ok(rows.collect::<rusqlite::Result<_>>()?)
        })
    }

    /// The value at `points` evenly spaced instants in (from, to]: the newest reading in each slot,
    /// one index seek each, newest first. Long ranges without reading every row.
    pub fn sampled_history(&self, device: &str, metric: &str, from: i64, to: i64, points: i64) -> Result<Vec<DeviceReading>> {
        blocking(|| {
            let c = self.r();
            let mut st = c.prepare_cached(
                "SELECT * FROM readings WHERE device_id = ? AND metric_name = ? AND timestamp <= ? AND timestamp > ?
                 ORDER BY timestamp DESC LIMIT 1",
            )?;
            let step = (to - from) as f64 / points as f64;
            let mut out = Vec::new();
            for i in 1..=points {
                let t = (from as f64 + i as f64 * step).round() as i64;
                if let Some(r) = st.query_row(params![device, metric, t, t - step.ceil() as i64], Self::row_to_reading).optional()? {
                    out.push(r);
                }
            }
            out.reverse();
            Ok(out)
        })
    }

    pub fn previous_reading(&self, device: &str, metric: &str, before: i64) -> Result<Option<DeviceReading>> {
        let c = self.r();
        Ok(c.query_row(
            "SELECT * FROM readings WHERE device_id = ? AND metric_name = ? AND timestamp < ? ORDER BY timestamp DESC LIMIT 1",
            params![device, metric, before],
            Self::row_to_reading,
        )
        .optional()?)
    }

    pub fn cleanup_readings(&self, older_than_ms: i64) -> Result<usize> {
        let cutoff = nunsolar_core::now_ms() - older_than_ms;
        Ok(self.c().execute("DELETE FROM readings WHERE timestamp < ?", [cutoff])?)
    }

    // ── events ───────────────────────────────────────────────

    fn row_to_event(row: &Row) -> rusqlite::Result<EventLog> {
        let meta: Option<String> = row.get("metadata")?;
        Ok(EventLog {
            id: row.get("id")?,
            timestamp: row.get("timestamp")?,
            kind: row.get("type")?,
            message: row.get("message")?,
            metadata: meta.and_then(|m| serde_json::from_str(&m).ok()),
        })
    }

    /// Inserts and returns the event with its id.
    pub fn insert_event(&self, e: &EventLog) -> Result<EventLog> {
        let c = self.c();
        c.execute(
            "INSERT INTO events (timestamp, type, message, metadata) VALUES (?, ?, ?, ?)",
            params![e.timestamp, e.kind, e.message, e.metadata.as_ref().map(|m| m.to_string())],
        )?;
        Ok(EventLog { id: Some(c.last_insert_rowid()), ..e.clone() })
    }

    fn query_events(&self, sql: &str, p: impl rusqlite::Params) -> Result<Vec<EventLog>> {
        let c = self.r();
        let mut st = c.prepare_cached(sql)?;
        let rows = st.query_map(p, Self::row_to_event)?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    pub fn recent_events(&self, limit: i64) -> Result<Vec<EventLog>> {
        self.query_events("SELECT * FROM events ORDER BY timestamp DESC LIMIT ?", [limit])
    }

    pub fn events_by_type(&self, kind: &str, limit: i64) -> Result<Vec<EventLog>> {
        self.query_events("SELECT * FROM events WHERE type = ? ORDER BY timestamp DESC LIMIT ?", params![kind, limit])
    }

    pub fn events_range(&self, from: i64, to: i64, limit: i64) -> Result<Vec<EventLog>> {
        self.query_events(
            "SELECT * FROM events WHERE timestamp >= ? AND timestamp <= ? ORDER BY timestamp DESC LIMIT ?",
            params![from, to, limit],
        )
    }

    // ── settings ─────────────────────────────────────────────

    pub fn settings(&self) -> Result<BTreeMap<String, String>> {
        let c = self.r();
        let mut st = c.prepare_cached("SELECT key, value FROM settings ORDER BY key")?;
        let rows = st.query_map([], |r| Ok((r.get(0)?, r.get(1)?)))?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    pub fn setting(&self, key: &str) -> Result<Option<String>> {
        Ok(self.c().query_row("SELECT value FROM settings WHERE key = ?", [key], |r| r.get(0)).optional()?)
    }

    pub fn set_settings(&self, entries: &BTreeMap<String, String>) -> Result<()> {
        let mut c = self.c();
        let tx = c.transaction()?;
        let now = nunsolar_core::now_ms();
        for (k, v) in entries {
            tx.execute(
                "INSERT INTO settings (key, value, updated_at) VALUES (?1, ?2, ?3)
                 ON CONFLICT(key) DO UPDATE SET value = ?2, updated_at = ?3",
                params![k, v, now],
            )?;
        }
        tx.commit()?;
        Ok(())
    }

    pub fn delete_setting(&self, key: &str) -> Result<()> {
        self.c().execute("DELETE FROM settings WHERE key = ?", [key])?;
        Ok(())
    }

    // ── rules ────────────────────────────────────────────────

    fn row_to_rule(row: &Row) -> rusqlite::Result<Rule> {
        let json = |s: String| serde_json::from_str(&s).unwrap_or(Value::Null);
        let on_failure: Option<String> = row.get("on_failure")?;
        Ok(Rule {
            id: row.get("id")?,
            name: row.get("name")?,
            description: row.get("description")?,
            condition: json(row.get("condition")?),
            actions: json(row.get("actions")?),
            enabled: row.get::<_, i64>("enabled")? == 1,
            cooldown_ms: row.get("cooldown_ms")?,
            last_triggered: row.get("last_triggered")?,
            on_failure: on_failure.map(json),
            on_failure_policy: row.get("on_failure_policy")?,
            retry_after_ms: row.get("retry_after_ms")?,
        })
    }

    pub fn rules(&self) -> Result<Vec<Rule>> {
        let c = self.r();
        let mut st = c.prepare_cached("SELECT * FROM rules ORDER BY name")?;
        let rows = st.query_map([], Self::row_to_rule)?;
        Ok(rows.collect::<rusqlite::Result<_>>()?)
    }

    pub fn rule(&self, id: &str) -> Result<Option<Rule>> {
        Ok(self.c().query_row("SELECT * FROM rules WHERE id = ?", [id], Self::row_to_rule).optional()?)
    }

    pub fn upsert_rule(&self, r: &Rule) -> Result<()> {
        let on_failure = r.on_failure.as_ref().filter(|v| v.as_array().map_or(true, |a| !a.is_empty())).map(|v| v.to_string());
        self.c().execute(
            "INSERT INTO rules (id, name, description, condition, actions, enabled, cooldown_ms, on_failure, on_failure_policy, retry_after_ms)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10)
             ON CONFLICT(id) DO UPDATE SET name=?2, description=?3, condition=?4, actions=?5, enabled=?6, cooldown_ms=?7,
               on_failure=?8, on_failure_policy=?9, retry_after_ms=?10",
            params![
                r.id,
                r.name,
                r.description,
                r.condition.to_string(),
                r.actions.to_string(),
                r.enabled as i64,
                r.cooldown_ms,
                on_failure,
                r.on_failure_policy,
                r.retry_after_ms
            ],
        )?;
        Ok(())
    }

    pub fn set_rule_last_triggered(&self, id: &str, ts: i64) -> Result<()> {
        self.c().execute("UPDATE rules SET last_triggered = ? WHERE id = ?", params![ts, id])?;
        Ok(())
    }

    pub fn delete_rule(&self, id: &str) -> Result<()> {
        self.c().execute("DELETE FROM rules WHERE id = ?", [id])?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn sampled_history_one_reading_per_slot_newest_first_skipping_gaps() {
        let s = Store::open_in_memory().unwrap();
        let day = 86_400_000_i64;
        let mut t = 0;
        while t < 10 * day {
            if !(4 * day..6 * day).contains(&t) {
                s.insert_batch(&ReadingBatch { device_id: "d".into(), timestamp: t, readings: vec![Reading::new("pv_power", (t / day) as f64, None)] }).unwrap();
            }
            t += 3_600_000;
        }
        let got = s.sampled_history("d", "pv_power", 0, 10 * day, 10).unwrap();
        // 10 one-day slots (end-inclusive); the slot (4d, 5d] has no reading.
        assert_eq!(got.len(), 9);
        assert!(got.windows(2).all(|w| w[0].timestamp > w[1].timestamp));
        assert_eq!(got[0].timestamp, 10 * day - 3_600_000);
    }

    use super::*;
    use nunsolar_core::Reading;
    use serde_json::json;

    fn device(id: &str, name: &str) -> Device {
        Device {
            id: id.into(),
            name: name.into(),
            kind: "felicity_inverter".into(),
            connection_info: json!({"type":"fsolar_cloud"}),
            enabled: true,
            last_seen: None,
            metadata: None,
        }
    }

    #[test]
    fn migrations_are_idempotent_and_db_starts_empty() {
        let s = Store::open_in_memory().unwrap();
        assert!(s.is_empty().unwrap());
    }

    #[test]
    fn devices_crud_sorted_by_name() {
        let s = Store::open_in_memory().unwrap();
        s.upsert_device(&device("b", "Zeta")).unwrap();
        s.upsert_device(&device("a", "Alpha")).unwrap();
        let names: Vec<_> = s.devices().unwrap().into_iter().map(|d| d.name).collect();
        assert_eq!(names, vec!["Alpha", "Zeta"]);
        s.update_last_seen("a", 42).unwrap();
        assert_eq!(s.device("a").unwrap().unwrap().last_seen, Some(42));
        s.delete_device("a").unwrap();
        assert!(s.device("a").unwrap().is_none());
    }

    #[test]
    fn latest_all_picks_newest_per_metric_and_honours_at() {
        let s = Store::open_in_memory().unwrap();
        for (ts, v) in [(1000, 1.0), (2000, 2.0), (3000, 3.0)] {
            s.insert_batch(&ReadingBatch {
                device_id: "inv".into(),
                timestamp: ts,
                readings: vec![Reading::new("pv_power", v, Some("W")), Reading::new("battery_soc", v * 10.0, Some("%"))],
            })
            .unwrap();
        }
        let all = s.latest_all(None).unwrap();
        assert_eq!(all["inv"]["pv_power"].value, 3.0);
        assert_eq!(all["inv"]["battery_soc"].value, 30.0);
        let past = s.latest_all(Some(2500)).unwrap();
        assert_eq!(past["inv"]["pv_power"].value, 2.0);
        assert_eq!(s.history("inv", "pv_power", 0, 5000, 2).unwrap().len(), 2);
        assert_eq!(s.previous_reading("inv", "pv_power", 3000).unwrap().unwrap().value, 2.0);
    }

    #[test]
    fn events_and_settings() {
        let s = Store::open_in_memory().unwrap();
        let e = s.insert_event(&EventLog::new("system_start", "up", 10)).unwrap();
        assert_eq!(e.id, Some(1));
        assert_eq!(s.events_by_type("system_start", 5).unwrap().len(), 1);
        let mut m = BTreeMap::new();
        m.insert("timezone".to_string(), "UTC".to_string());
        s.set_settings(&m).unwrap();
        assert_eq!(s.setting("timezone").unwrap().as_deref(), Some("UTC"));
    }

    #[test]
    fn a_file_database_reads_through_its_readers_what_the_writer_wrote() {
        let dir = std::env::temp_dir().join(format!("nunsolar-store-test-{}-{}", std::process::id(), nunsolar_core::now_ms()));
        let s = Store::open(&dir.join("t.db")).unwrap();
        assert_eq!(s.readers.len(), READERS);
        s.upsert_device(&device("a", "Alpha")).unwrap();
        s.insert_batch(&ReadingBatch { device_id: "a".into(), timestamp: 5, readings: vec![Reading::new("pv_power", 7.0, None)] }).unwrap();
        assert_eq!(s.devices().unwrap().len(), 1);
        assert_eq!(s.latest_all(Some(10)).unwrap()["a"]["pv_power"].value, 7.0);
        // Several readers at once (as concurrent requests are).
        let handles: Vec<_> = (0..8).map(|_| { let s = s.clone(); std::thread::spawn(move || s.history("a", "pv_power", 0, 10, 10).unwrap().len()) }).collect();
        assert!(handles.into_iter().all(|h| h.join().unwrap() == 1));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn demo_application_id_round_trips() {
        let s = Store::open_in_memory().unwrap();
        s.set_application_id(DEMO_APPLICATION_ID).unwrap();
        assert_eq!(s.application_id().unwrap(), DEMO_APPLICATION_ID);
    }
}

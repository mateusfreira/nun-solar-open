//! Camera tables (module-owned): the activity feed (`camera_events`, media on
//! disk) and the vision counters (`camera_counters`).

use anyhow::Result;
use nunsolar_core::now_ms;
use rusqlite::{params, Connection, OptionalExtension, Row};
use serde::Serialize;
use serde_json::Value;

pub const SCHEMA: &str = "
CREATE TABLE IF NOT EXISTS camera_events (
  id TEXT PRIMARY KEY, device_id TEXT NOT NULL, sdm_event_id TEXT, event_type TEXT NOT NULL, timestamp INTEGER NOT NULL,
  media_type TEXT, media_path TEXT, media_size_bytes INTEGER, metadata TEXT
);
CREATE INDEX IF NOT EXISTS idx_camera_events_device_time ON camera_events(device_id, timestamp DESC);
CREATE INDEX IF NOT EXISTS idx_camera_events_time ON camera_events(timestamp DESC);
CREATE TABLE IF NOT EXISTS camera_counters (
  id TEXT PRIMARY KEY, device_id TEXT NOT NULL, name TEXT NOT NULL, metric_name TEXT NOT NULL, prompt TEXT NOT NULL,
  interval_minutes INTEGER NOT NULL DEFAULT 60, backend TEXT NOT NULL DEFAULT 'ollama', min_confidence TEXT NOT NULL DEFAULT 'medium',
  enabled INTEGER NOT NULL DEFAULT 1, last_run_at INTEGER, last_value REAL, last_confidence TEXT, last_error TEXT,
  last_duration_ms INTEGER, last_event_id TEXT, created_at INTEGER NOT NULL, updated_at INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_camera_counters_device ON camera_counters(device_id);
";

pub fn migrate(c: &Connection) -> Result<()> {
    c.execute_batch(SCHEMA)?;
    Ok(())
}

#[derive(Debug, Clone, Serialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct CameraEvent {
    pub id: String,
    pub device_id: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sdm_event_id: Option<String>,
    pub event_type: String,
    pub timestamp: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub media_type: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub media_path: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub media_size_bytes: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub metadata: Option<Value>,
}

fn row_event(r: &Row) -> rusqlite::Result<CameraEvent> {
    let meta: Option<String> = r.get("metadata")?;
    Ok(CameraEvent {
        id: r.get("id")?,
        device_id: r.get("device_id")?,
        sdm_event_id: r.get("sdm_event_id")?,
        event_type: r.get("event_type")?,
        timestamp: r.get("timestamp")?,
        media_type: r.get("media_type")?,
        media_path: r.get("media_path")?,
        media_size_bytes: r.get("media_size_bytes")?,
        metadata: meta.and_then(|m| serde_json::from_str(&m).ok()),
    })
}

pub fn insert_event(c: &Connection, e: &CameraEvent) -> Result<()> {
    c.execute(
        "INSERT INTO camera_events (id, device_id, sdm_event_id, event_type, timestamp, media_type, media_path, media_size_bytes, metadata) VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9)",
        params![
            e.id,
            e.device_id,
            e.sdm_event_id,
            e.event_type,
            e.timestamp,
            e.media_type,
            e.media_path,
            e.media_size_bytes,
            e.metadata.as_ref().map(|m| m.to_string())
        ],
    )?;
    Ok(())
}

pub fn get_event(c: &Connection, id: &str) -> Result<Option<CameraEvent>> {
    Ok(c.query_row("SELECT * FROM camera_events WHERE id = ?", [id], row_event).optional()?)
}

pub fn list_events(c: &Connection, device_id: Option<&str>, event_type: Option<&str>, before: Option<i64>, limit: Option<i64>) -> Result<Vec<CameraEvent>> {
    let mut clauses = Vec::new();
    let mut args: Vec<Box<dyn rusqlite::ToSql>> = Vec::new();
    if let Some(d) = device_id {
        clauses.push("device_id = ?");
        args.push(Box::new(d.to_string()));
    }
    if let Some(t) = event_type {
        clauses.push("event_type = ?");
        args.push(Box::new(t.to_string()));
    }
    if let Some(b) = before {
        clauses.push("timestamp < ?");
        args.push(Box::new(b));
    }
    args.push(Box::new(limit.unwrap_or(100).clamp(1, 500)));
    let wh = if clauses.is_empty() { String::new() } else { format!("WHERE {}", clauses.join(" AND ")) };
    let mut st = c.prepare(&format!("SELECT * FROM camera_events {wh} ORDER BY timestamp DESC LIMIT ?"))?;
    let rows = st.query_map(rusqlite::params_from_iter(args.iter().map(|b| b.as_ref())), row_event)?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

/// Deletes events older than the cutoff; returns their media paths.
pub fn cleanup_events(c: &Connection, cutoff_ms: i64) -> Result<Vec<String>> {
    let mut st = c.prepare("SELECT media_path FROM camera_events WHERE timestamp < ? AND media_path IS NOT NULL")?;
    let paths: Vec<String> = st.query_map([cutoff_ms], |r| r.get(0))?.collect::<rusqlite::Result<_>>()?;
    c.execute("DELETE FROM camera_events WHERE timestamp < ?", [cutoff_ms])?;
    Ok(paths)
}

// ── Counters ──

#[derive(Debug, Clone, Serialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct Counter {
    pub id: String,
    pub device_id: String,
    pub name: String,
    pub metric_name: String,
    pub prompt: String,
    pub interval_minutes: i64,
    pub backend: String,
    pub min_confidence: String,
    pub enabled: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_run_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_value: Option<f64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_confidence: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_error: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_duration_ms: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_event_id: Option<String>,
    pub created_at: i64,
    pub updated_at: i64,
}

#[derive(Debug, Clone, PartialEq)]
pub struct CounterInput {
    pub device_id: String,
    pub name: String,
    pub metric_name: String,
    pub prompt: String,
    pub interval_minutes: i64,
    pub backend: String,
    pub min_confidence: String,
    pub enabled: bool,
}

fn row_counter(r: &Row) -> rusqlite::Result<Counter> {
    Ok(Counter {
        id: r.get("id")?,
        device_id: r.get("device_id")?,
        name: r.get("name")?,
        metric_name: r.get("metric_name")?,
        prompt: r.get("prompt")?,
        interval_minutes: r.get("interval_minutes")?,
        backend: r.get("backend")?,
        min_confidence: r.get("min_confidence")?,
        enabled: r.get::<_, i64>("enabled")? != 0,
        last_run_at: r.get("last_run_at")?,
        last_value: r.get("last_value")?,
        last_confidence: r.get("last_confidence")?,
        last_error: r.get("last_error")?,
        last_duration_ms: r.get("last_duration_ms")?,
        last_event_id: r.get("last_event_id")?,
        created_at: r.get("created_at")?,
        updated_at: r.get("updated_at")?,
    })
}

fn query_counters(c: &Connection, sql: &str, p: impl rusqlite::Params) -> Result<Vec<Counter>> {
    let mut st = c.prepare(sql)?;
    let rows = st.query_map(p, row_counter)?;
    Ok(rows.collect::<rusqlite::Result<_>>()?)
}

pub fn list_counters(c: &Connection) -> Result<Vec<Counter>> {
    query_counters(c, "SELECT * FROM camera_counters ORDER BY created_at ASC", [])
}

pub fn counters_by_device(c: &Connection, device_id: &str) -> Result<Vec<Counter>> {
    query_counters(c, "SELECT * FROM camera_counters WHERE device_id = ? ORDER BY created_at ASC", [device_id])
}

/// Enabled and never run, or last run older than the interval.
pub fn due_counters(c: &Connection, now: i64) -> Result<Vec<Counter>> {
    query_counters(
        c,
        "SELECT * FROM camera_counters WHERE enabled = 1 AND (last_run_at IS NULL OR last_run_at + interval_minutes * 60000 <= ?) ORDER BY COALESCE(last_run_at, 0) ASC",
        [now],
    )
}

pub fn get_counter(c: &Connection, id: &str) -> Result<Option<Counter>> {
    Ok(c.query_row("SELECT * FROM camera_counters WHERE id = ?", [id], row_counter).optional()?)
}

pub fn insert_counter(c: &Connection, id: &str, i: &CounterInput) -> Result<Counter> {
    let now = now_ms();
    c.execute(
        "INSERT INTO camera_counters (id, device_id, name, metric_name, prompt, interval_minutes, backend, min_confidence, enabled, created_at, updated_at) VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?10)",
        params![id, i.device_id, i.name, i.metric_name, i.prompt, i.interval_minutes, i.backend, i.min_confidence, i.enabled as i64, now],
    )?;
    Ok(get_counter(c, id)?.expect("just inserted"))
}

pub fn update_counter(c: &Connection, id: &str, i: &CounterInput) -> Result<Option<Counter>> {
    c.execute(
        "UPDATE camera_counters SET name=?2, metric_name=?3, prompt=?4, interval_minutes=?5, backend=?6, min_confidence=?7, enabled=?8, updated_at=?9 WHERE id=?1",
        params![id, i.name, i.metric_name, i.prompt, i.interval_minutes, i.backend, i.min_confidence, i.enabled as i64, now_ms()],
    )?;
    get_counter(c, id)
}

pub fn delete_counter(c: &Connection, id: &str) -> Result<()> {
    c.execute("DELETE FROM camera_counters WHERE id = ?", [id])?;
    Ok(())
}

pub struct RunResult<'a> {
    pub run_at: i64,
    pub value: Option<f64>,
    pub confidence: Option<&'a str>,
    pub error: Option<&'a str>,
    pub duration_ms: Option<i64>,
    pub event_id: Option<&'a str>,
}

/// An error keeps the last good value/confidence visible on the card.
pub fn record_result(c: &Connection, id: &str, r: &RunResult) -> Result<()> {
    if let Some(e) = r.error {
        c.execute(
            "UPDATE camera_counters SET last_run_at = ?2, last_error = ?3, last_duration_ms = COALESCE(?4, last_duration_ms) WHERE id = ?1",
            params![id, r.run_at, e, r.duration_ms],
        )?;
    } else {
        c.execute(
            "UPDATE camera_counters SET last_run_at = ?2, last_value = ?3, last_confidence = ?4, last_error = NULL, last_duration_ms = ?5, last_event_id = ?6 WHERE id = ?1",
            params![id, r.run_at, r.value, r.confidence, r.duration_ms, r.event_id],
        )?;
    }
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

    fn input(metric: &str, interval: i64) -> CounterInput {
        CounterInput {
            device_id: "cam-1".into(),
            name: "🥚 Egg count".into(),
            metric_name: metric.into(),
            prompt: "How many eggs?".into(),
            interval_minutes: interval,
            backend: "ollama".into(),
            min_confidence: "medium".into(),
            enabled: true,
        }
    }

    #[test]
    fn due_counters_follow_their_interval() {
        let c = db();
        insert_counter(&c, "a", &input("egg_count", 60)).unwrap();
        insert_counter(&c, "b", &input("chickens", 5)).unwrap();
        let now = now_ms();
        assert_eq!(due_counters(&c, now).unwrap().len(), 2);
        let ok = RunResult { run_at: now, value: Some(4.0), confidence: Some("high"), error: None, duration_ms: Some(60_000), event_id: Some("ev") };
        record_result(&c, "a", &ok).unwrap();
        record_result(&c, "b", &ok).unwrap();
        assert!(due_counters(&c, now + 60_000).unwrap().is_empty());
        assert_eq!(due_counters(&c, now + 5 * 60_000).unwrap().iter().map(|x| x.id.as_str()).collect::<Vec<_>>(), vec!["b"]);
        assert_eq!(due_counters(&c, now + 60 * 60_000).unwrap().len(), 2);
    }

    #[test]
    fn an_error_keeps_the_last_good_value_and_the_next_run_clears_it() {
        let c = db();
        insert_counter(&c, "a", &input("egg_count", 60)).unwrap();
        let t = now_ms();
        record_result(&c, "a", &RunResult { run_at: t, value: Some(4.0), confidence: Some("high"), error: None, duration_ms: Some(1), event_id: Some("e1") }).unwrap();
        record_result(&c, "a", &RunResult { run_at: t + 1, value: None, confidence: None, error: Some("Local model unreachable"), duration_ms: None, event_id: None }).unwrap();
        let x = get_counter(&c, "a").unwrap().unwrap();
        assert_eq!((x.last_value, x.last_error.as_deref()), (Some(4.0), Some("Local model unreachable")));
        record_result(&c, "a", &RunResult { run_at: t + 2, value: Some(5.0), confidence: Some("medium"), error: None, duration_ms: Some(1), event_id: Some("e2") }).unwrap();
        let x = get_counter(&c, "a").unwrap().unwrap();
        assert_eq!((x.last_value, x.last_error), (Some(5.0), None));
    }

    #[test]
    fn events_are_listed_newest_first_with_filters() {
        let c = db();
        for (i, kind) in ["motion", "counter.egg_count", "motion"].iter().enumerate() {
            insert_event(
                &c,
                &CameraEvent {
                    id: format!("e{i}"),
                    device_id: if i == 2 { "cam-2".into() } else { "cam-1".into() },
                    sdm_event_id: None,
                    event_type: kind.to_string(),
                    timestamp: 1000 + i as i64,
                    media_type: None,
                    media_path: None,
                    media_size_bytes: None,
                    metadata: Some(serde_json::json!({"value": i})),
                },
            )
            .unwrap();
        }
        let all = list_events(&c, None, None, None, None).unwrap();
        assert_eq!(all.iter().map(|e| e.id.as_str()).collect::<Vec<_>>(), vec!["e2", "e1", "e0"]);
        assert_eq!(list_events(&c, Some("cam-1"), None, None, None).unwrap().len(), 2);
        assert_eq!(list_events(&c, None, Some("motion"), Some(1002), None).unwrap()[0].id, "e0");
        assert_eq!(get_event(&c, "e1").unwrap().unwrap().metadata, Some(serde_json::json!({"value": 1})));
    }
}

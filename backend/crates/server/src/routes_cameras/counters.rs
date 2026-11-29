//! Camera counters: every N minutes take a snapshot of a camera, ask a vision
//! model "how many X?", publish the number as a reading on the camera device
//! (so rules can react) and keep the analysed picture in the activity feed.

use std::collections::HashSet;
use std::sync::{Arc, Mutex, Weak};
use std::time::{Duration, Instant};

use nunsolar_core::{event_type, now_ms, EventLog, Reading, ReadingBatch};
use serde_json::{json, Value};

use super::store::{self, CameraEvent, Counter, CounterInput, RunResult};
use crate::app::App;
use crate::routes_library::llm::{self, Image, LocalSlots};

pub const EVENT_PREFIX: &str = "counter.";
pub const RESERVED_METRICS: [&str; 5] = ["camera_motion", "camera_person", "camera_chime", "camera_sound", "camera_online"];

pub const COUNT_SYSTEM_PROMPT: &str = "You count objects in a single still image from a fixed monitoring camera. Answer only with JSON matching {\"count\": <integer>, \"confidence\": \"low\"|\"medium\"|\"high\", \"note\": <short reason>}. Count only objects you can clearly see; never guess hidden ones; count each object once even if partially visible. If the image is dark, blurred, obstructed or the objects are not visible, answer count 0 with confidence \"low\". Confidence \"high\" means you are certain of the exact number.";

pub fn count_schema() -> Value {
    json!({
        "type": "object",
        "properties": {
            "count": {"type": "integer", "minimum": 0},
            "confidence": {"type": "string", "enum": ["low", "medium", "high"]},
            "note": {"type": "string"}
        },
        "required": ["count", "confidence"],
        "additionalProperties": false
    })
}

pub fn confidence_rank(c: &str) -> i32 {
    match c {
        "high" => 2,
        "medium" => 1,
        _ => 0,
    }
}

#[derive(Debug, PartialEq)]
pub struct Count {
    pub value: i64,
    pub confidence: String,
    pub note: Option<String>,
}

/// The model's JSON answer; tolerant of code fences and leaked reasoning. `Err(raw)` when unusable.
pub fn parse_count_json(text: &str) -> Result<Count, String> {
    let raw: String = text.chars().take(300).collect();
    let cleaned = regex::Regex::new(r"(?s)<think>.*?</think>").expect("regex").replace_all(text, "");
    let cleaned = regex::Regex::new(r"(?i)```(?:json)?").expect("regex").replace_all(&cleaned, "").trim().to_string();
    let (Some(start), Some(end)) = (cleaned.find('{'), cleaned.rfind('}')) else { return Err(raw) };
    if end <= start {
        return Err(raw);
    }
    let v: Value = serde_json::from_str(&cleaned[start..=end]).map_err(|_| raw.clone())?;
    let count = match v.get("count") {
        Some(Value::Number(n)) => n.as_i64().filter(|_| n.is_i64() || n.as_f64().map_or(false, |f| f.fract() == 0.0)),
        Some(Value::String(s)) => s.trim().parse::<i64>().ok(),
        _ => None,
    };
    let Some(value) = count.filter(|c| *c >= 0) else { return Err(raw) };
    let confidence = v.get("confidence").and_then(Value::as_str).filter(|c| ["low", "medium", "high"].contains(c)).unwrap_or("low").to_string();
    let note = v.get("note").and_then(Value::as_str).map(|n| n.trim().chars().take(300).collect());
    Ok(Count { value, confidence, note })
}

pub enum Outcome {
    Done { published: bool, value: i64, confidence: String, note: Option<String>, duration_ms: i64, event_id: String },
    Busy,
    Error(String),
}

impl Outcome {
    pub fn to_json(&self) -> Value {
        match self {
            Outcome::Done { published, value, confidence, note, duration_ms, event_id } => {
                let mut v = json!({
                    "status": if *published { "published" } else { "low_confidence" },
                    "value": value, "confidence": confidence, "durationMs": duration_ms, "eventId": event_id,
                });
                if let Some(n) = note {
                    v["note"] = json!(n);
                }
                v
            }
            Outcome::Busy => json!({"status": "busy"}),
            Outcome::Error(e) => json!({"status": "error", "error": e}),
        }
    }
}

/// Which counters are running right now; the scheduler's ticking flag.
#[derive(Default)]
pub struct CounterState {
    pub running: Mutex<HashSet<String>>,
    pub started: std::sync::OnceLock<()>,
    ticking: tokio::sync::Mutex<()>,
}

fn record(app: &App, id: &str, r: &RunResult) {
    if let Err(e) = app.store.with_conn(|c| store::record_result(c, id, r)) {
        tracing::error!("camera counter result: {e:#}");
    }
}

fn fail(app: &App, counter: &Counter, now: i64, error: String, started: Option<Instant>) -> Outcome {
    tracing::warn!(counter = %counter.id, device = %counter.device_id, "Camera counter run failed: {error}");
    let duration = started.map(|s| s.elapsed().as_millis() as i64);
    record(app, &counter.id, &RunResult { run_at: now, value: None, confidence: None, error: Some(&error), duration_ms: duration, event_id: None });
    Outcome::Error(error)
}

fn describe_model_error(e: &llm::LlmError) -> String {
    match e.kind {
        "unreachable" => format!("Local model unreachable at {}", e.url),
        "timeout" => "Local model timed out (busy or too slow)".into(),
        "model_missing" => e.message.clone(),
        "config" => e.message.clone(),
        _ if !e.url.is_empty() && e.url.contains("anthropic") => format!("Model: {}", e.message),
        _ => format!("Local model: {}", e.message),
    }
}

/// Saves the analysed picture next to the database and records the feed row.
pub fn record_camera_event(app: &App, device_id: &str, event_type_name: &str, now: i64, metadata: Value, image: Option<&Image>) -> String {
    let id = uuid::Uuid::new_v4().to_string();
    let mut ev = CameraEvent {
        id: id.clone(),
        device_id: device_id.to_string(),
        sdm_event_id: None,
        event_type: event_type_name.to_string(),
        timestamp: now,
        media_type: None,
        media_path: None,
        media_size_bytes: None,
        metadata: Some(metadata.clone()),
    };
    if let Some(img) = image {
        let ext = if img.media_type.contains("svg") { "svg" } else if img.media_type.contains("png") { "png" } else { "jpg" };
        let rel = format!("{device_id}/{id}.{ext}");
        let root = super::media_root(app);
        let path = root.join(&rel);
        if std::fs::create_dir_all(path.parent().unwrap_or(&root)).is_ok() && std::fs::write(&path, &img.bytes).is_ok() {
            ev.media_type = Some(img.media_type.clone());
            ev.media_path = Some(rel);
            ev.media_size_bytes = Some(img.bytes.len() as i64);
        }
    }
    if let Err(e) = app.store.with_conn(|c| store::insert_event(c, &ev)) {
        tracing::error!("camera event: {e:#}");
    }
    let label = metadata.get("label").and_then(Value::as_str).unwrap_or(event_type_name).to_string();
    let mut log = EventLog::new(event_type::CAMERA_EVENT, format!("{}: {label}", app.device_name(device_id).unwrap_or_else(|| device_id.to_string())), now);
    log.metadata = Some(json!({"deviceId": device_id, "cameraEventId": id, "eventType": event_type_name}));
    app.emit_event(log);
    id
}

struct SlotGuard(Option<Arc<LocalSlots>>);
impl Drop for SlotGuard {
    fn drop(&mut self) {
        if let Some(s) = &self.0 {
            s.release();
        }
    }
}

struct RunningGuard(Arc<CounterState>, String);
impl Drop for RunningGuard {
    fn drop(&mut self) {
        self.0.running.lock().unwrap().remove(&self.1);
    }
}

pub async fn run_counter(app: &Arc<App>, counter: &Counter, force: bool) -> Outcome {
    let now = now_ms();
    let st = app.ext.get::<CounterState>();
    if st.running.lock().unwrap().contains(&counter.id) {
        return Outcome::Busy;
    }
    let device = app.store.device(&counter.device_id).ok().flatten();
    let Some(device) = device.filter(|d| d.kind == "intelbras_camera") else {
        let exists = app.store.device(&counter.device_id).ok().flatten().is_some();
        let e = if exists { "Counters need an Intelbras/ONVIF camera" } else { "Camera not found" };
        record(app, &counter.id, &RunResult { run_at: now, value: None, confidence: None, error: Some(e), duration_ms: None, event_id: None });
        return Outcome::Error(e.into());
    };
    if !device.enabled && !force {
        record(app, &counter.id, &RunResult { run_at: now, value: None, confidence: None, error: Some("Camera is disabled"), duration_ms: None, event_id: None });
        return Outcome::Error("Camera is disabled".into());
    }
    // The local model is shared with Library questions: a scheduled run waits for the next tick.
    let _slot = if counter.backend == "ollama" {
        let slots = app.ext.get::<LocalSlots>();
        if !slots.try_acquire() {
            return Outcome::Busy;
        }
        SlotGuard(Some(slots))
    } else {
        SlotGuard(None)
    };
    st.running.lock().unwrap().insert(counter.id.clone());
    let _running = RunningGuard(st.clone(), counter.id.clone());
    let started = Instant::now();
    let image = match super::snapshot_for(app, &device).await {
        Ok((bytes, media_type, _)) => Image { bytes, media_type },
        Err(e) => return fail(app, counter, now, format!("Snapshot: {e}"), Some(started)),
    };
    let settings = llm::settings(app);
    let backend = counter.backend.as_str();
    let answer = llm::ask(
        &settings,
        llm::AskArgs {
            provider: backend,
            system: COUNT_SYSTEM_PROMPT,
            prompt: &counter.prompt,
            max_tokens: if backend == "ollama" { 80 } else { 200 },
            timeout: Duration::from_secs(if backend == "ollama" { 240 } else { 60 }),
            image: Some(&image),
            schema: Some(count_schema()),
            keep_alive: "2h",
        },
    )
    .await;
    let text = match answer {
        Ok(t) => t,
        Err(e) => return fail(app, counter, now, describe_model_error(&e), Some(started)),
    };
    let result = match parse_count_json(&text) {
        Ok(r) => r,
        Err(raw) => return fail(app, counter, now, format!("Model answer not parseable: {raw}"), Some(started)),
    };
    let duration_ms = started.elapsed().as_millis() as i64;
    let published = confidence_rank(&result.confidence) >= confidence_rank(&counter.min_confidence);
    let model = if backend == "ollama" { settings.ollama_model.clone() } else { settings.model.clone() };
    let event_id = record_camera_event(
        app,
        &device.id,
        &format!("{EVENT_PREFIX}{}", counter.metric_name),
        now,
        json!({
            "label": format!("{}: {}", counter.name, result.value),
            "counterId": counter.id, "counterName": counter.name, "metric": counter.metric_name,
            "value": result.value, "confidence": result.confidence, "note": result.note,
            "backend": backend, "model": model, "durationMs": duration_ms, "published": published,
        }),
        Some(&image),
    );
    if published {
        app.on_reading(ReadingBatch { device_id: device.id.clone(), timestamp: now, readings: vec![Reading::new(&counter.metric_name, result.value as f64, Some("count"))] });
    }
    record(
        app,
        &counter.id,
        &RunResult { run_at: now, value: Some(result.value as f64), confidence: Some(&result.confidence), error: None, duration_ms: Some(duration_ms), event_id: Some(&event_id) },
    );
    Outcome::Done { published, value: result.value, confidence: result.confidence, note: result.note, duration_ms, event_id }
}

/// Every minute: run the due counters one after the other.
pub fn start_scheduler(app: &Arc<App>) {
    let st = app.ext.get::<CounterState>();
    if st.started.set(()).is_err() {
        return;
    }
    let weak: Weak<App> = Arc::downgrade(app);
    tokio::spawn(async move {
        tokio::time::sleep(Duration::from_secs(30)).await;
        let mut n: u64 = 0;
        loop {
            let Some(app) = weak.upgrade() else { return };
            if n % 60 == 0 {
                super::cleanup_media(&app);
            }
            n += 1;
            tick(&app).await;
            drop(app);
            tokio::time::sleep(Duration::from_secs(60)).await;
        }
    });
}

pub async fn tick(app: &Arc<App>) {
    let st = app.ext.get::<CounterState>();
    let Ok(_t) = st.ticking.try_lock() else { return };
    super::migrated(app);
    let due = app.store.with_conn(|c| store::due_counters(c, now_ms())).unwrap_or_default();
    for counter in due {
        let _ = run_counter(app, &counter, false).await;
    }
}

/// Normalise + validate a create/update body.
pub fn parse_body(b: &Value, existing: Option<&Counter>) -> Result<CounterInput, String> {
    let s = |k: &str, fallback: Option<String>| -> String {
        match b.get(k) {
            Some(Value::String(v)) => v.trim().to_string(),
            Some(Value::Null) | None => fallback.unwrap_or_default(),
            Some(other) => other.to_string(),
        }
    };
    let name = s("name", existing.map(|e| e.name.clone()));
    let metric_name = s("metricName", existing.map(|e| e.metric_name.clone()));
    let prompt = s("prompt", existing.map(|e| e.prompt.clone()));
    let device_id = s("deviceId", existing.map(|e| e.device_id.clone()));
    let backend = s("backend", Some(existing.map_or("ollama".into(), |e| e.backend.clone())));
    let min_confidence = s("minConfidence", Some(existing.map_or("medium".into(), |e| e.min_confidence.clone())));
    let interval = match b.get("intervalMinutes") {
        None | Some(Value::Null) => Some(existing.map_or(60, |e| e.interval_minutes)),
        Some(v) => v.as_i64().filter(|_| v.is_i64() || v.is_u64()),
    };
    let enabled = match b.get("enabled") {
        Some(Value::Bool(x)) => *x,
        None | Some(Value::Null) => existing.map_or(true, |e| e.enabled),
        Some(other) => !other.is_null() && other != &json!(0) && other != &json!(""),
    };
    let metric_ok = regex::Regex::new(r"^[a-z][a-z0-9_]{1,40}$").expect("regex").is_match(&metric_name);
    if device_id.is_empty() {
        return Err("deviceId is required".into());
    }
    if name.is_empty() || name.chars().count() > 60 {
        return Err("name is required (max 60 chars)".into());
    }
    if !metric_ok {
        return Err("metricName must be lowercase letters, digits and underscores (2–41 chars), e.g. egg_count".into());
    }
    if RESERVED_METRICS.contains(&metric_name.as_str()) {
        return Err(format!("metricName \"{metric_name}\" is reserved for the camera itself"));
    }
    if prompt.is_empty() || prompt.chars().count() > 1000 {
        return Err("prompt is required (max 1000 chars)".into());
    }
    let Some(interval_minutes) = interval.filter(|i| (5..=1440).contains(i)) else {
        return Err("intervalMinutes must be an integer between 5 and 1440".into());
    };
    if backend != "ollama" && backend != "claude" {
        return Err("backend must be \"ollama\" or \"claude\"".into());
    }
    if !["low", "medium", "high"].contains(&min_confidence.as_str()) {
        return Err("minConfidence must be low, medium or high".into());
    }
    Ok(CounterInput { device_id, name, metric_name, prompt, interval_minutes, backend, min_confidence, enabled })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_count_confidence_and_note() {
        assert_eq!(
            parse_count_json(r#"{"count": 4, "confidence": "high", "note": "bottom right box"}"#).unwrap(),
            Count { value: 4, confidence: "high".into(), note: Some("bottom right box".into()) }
        );
    }

    #[test]
    fn tolerates_fences_and_reasoning_and_defaults_confidence_to_low() {
        assert_eq!(
            parse_count_json("<think>let me look</think>```json\n{\"count\":\"2\",\"confidence\":\"sure\"}\n```").unwrap(),
            Count { value: 2, confidence: "low".into(), note: None }
        );
    }

    #[test]
    fn rejects_answers_without_a_non_negative_integer_count() {
        for bad in ["maybe 3", r#"{"count": -1, "confidence": "high"}"#, r#"{"count": 2.5}"#, r#"{"confidence": "high"}"#, "{not json}"] {
            assert!(parse_count_json(bad).is_err(), "{bad}");
        }
        assert_eq!(parse_count_json("maybe 3").unwrap_err(), "maybe 3");
    }

    #[test]
    fn validates_counter_bodies() {
        let ok = json!({"deviceId": "cam", "name": "Eggs", "metricName": "egg_count", "prompt": "How many eggs?"});
        let i = parse_body(&ok, None).unwrap();
        assert_eq!((i.interval_minutes, i.backend.as_str(), i.min_confidence.as_str(), i.enabled), (60, "ollama", "medium", true));
        let with = |k: &str, v: Value| {
            let mut b = ok.clone();
            b[k] = v;
            parse_body(&b, None).unwrap_err()
        };
        assert!(with("metricName", json!("Egg Count")).contains("lowercase"));
        assert!(with("metricName", json!("camera_online")).contains("reserved"));
        assert!(with("intervalMinutes", json!(2)).contains("between 5 and 1440"));
        assert!(with("backend", json!("gpt")).contains("backend"));
        assert!(with("minConfidence", json!("sure")).contains("minConfidence"));
        assert!(with("name", json!("")).contains("name is required"));
        assert!(parse_body(&json!({"name": "x"}), None).unwrap_err().contains("deviceId"));
    }

    #[test]
    fn confidence_ranks_gate_publishing() {
        assert!(confidence_rank("high") >= confidence_rank("medium"));
        assert!(confidence_rank("low") < confidence_rank("medium"));
        assert!(confidence_rank("low") >= confidence_rank("low"));
    }
}

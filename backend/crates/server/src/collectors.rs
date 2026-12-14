//! Collector manager: one task per device, restarted with exponential backoff
//! (30 s → 10 min) when it fails, with a status the onboarding wizard and
//! /api/system/status read. Collectors send their batches into a channel; the
//! app's ingest loop stores and publishes them.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use futures_util::future::BoxFuture;
use nunsolar_core::{now_ms, Device, ReadingBatch};
use serde::Serialize;
use tokio::sync::mpsc::UnboundedSender;
use tokio::task::JoinHandle;

pub type Sink = UnboundedSender<ReadingBatch>;

/// A running source of readings for one device.
pub trait Collector: Send + 'static {
    /// Runs until aborted. An error restarts it after a backoff.
    fn run(self: Box<Self>, sink: Sink) -> BoxFuture<'static, anyhow::Result<()>>;
}

pub type Factory = Arc<dyn Fn(&Device) -> Option<Box<dyn Collector>> + Send + Sync>;

#[derive(Debug, Clone, Serialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct CollectorStatus {
    /// starting | running | retrying | failed | disabled
    pub state: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub first_reading_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_reading_at: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_error: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub problem: Option<String>,
}

impl CollectorStatus {
    fn new(state: &str) -> Self {
        CollectorStatus { state: state.into(), first_reading_at: None, last_reading_at: None, last_error: None, problem: None }
    }
}

struct Entry {
    key: String,
    handle: Option<JoinHandle<()>>,
    status: Arc<Mutex<CollectorStatus>>,
}

pub struct CollectorManager {
    entries: Mutex<HashMap<String, Entry>>,
    factory: Factory,
    sink: Sink,
}

/// `<kind>:<id>`, the key /api/system/status lists collectors under.
pub fn collector_key(d: &Device) -> String {
    let prefix = match d.kind.as_str() {
        k if k.starts_with("tuya_") => "tuya",
        "felicity_inverter" => "felicity",
        "ecoflow_delta" => "ecoflow",
        "nest_camera" => "nest",
        "srne_controller" => "srne",
        "intelbras_camera" => "onvif",
        "tcl_ac" => "tcl",
        "byd_car" => "byd",
        "bambu_printer" => "bambu",
        "jbd_bms" => "jbd",
        "unipower_bms" => "unipower",
        _ => "unknown",
    };
    format!("{prefix}:{}", d.id)
}

impl CollectorManager {
    pub fn new(factory: Factory, sink: Sink) -> Self {
        CollectorManager { entries: Mutex::new(HashMap::new()), factory, sink }
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, HashMap<String, Entry>> {
        self.entries.lock().unwrap_or_else(|p| p.into_inner())
    }

    /// (Re)starts the collector of a device. False when nothing reads it
    /// (disabled, or a type without a collector).
    pub fn start(&self, device: &Device) -> bool {
        self.stop(&device.id);
        if !device.enabled {
            let mut e = self.lock();
            e.insert(
                device.id.clone(),
                Entry { key: collector_key(device), handle: None, status: Arc::new(Mutex::new(CollectorStatus::new("disabled"))) },
            );
            return false;
        }
        let Some(first) = (self.factory)(device) else { return false };
        let status = Arc::new(Mutex::new(CollectorStatus::new("running")));
        let factory = self.factory.clone();
        let sink = self.sink.clone();
        let key = collector_key(device);
        let entry_id = device.id.clone();
        let device = device.clone();
        let st = status.clone();
        let id = device.id.clone();
        let handle = tokio::spawn(async move {
            let mut collector = Some(first);
            let mut backoff = Duration::from_secs(30);
            loop {
                let c = match collector.take().or_else(|| factory(&device)) {
                    Some(c) => c,
                    None => return,
                };
                st.lock().unwrap().state = "running".into();
                match c.run(sink.clone()).await {
                    Ok(()) => return,
                    Err(e) => {
                        tracing::warn!(device = %id, "collector failed: {e:#}; retrying in {backoff:?}");
                        {
                            let mut s = st.lock().unwrap();
                            s.state = "retrying".into();
                            s.last_error = Some(format!("{e:#}"));
                        }
                        tokio::time::sleep(backoff).await;
                        backoff = (backoff * 2).min(Duration::from_secs(600));
                    }
                }
            }
        });
        self.lock().insert(entry_id, Entry { key, handle: Some(handle), status });
        true
    }

    pub fn stop(&self, id: &str) {
        if let Some(e) = self.lock().remove(id) {
            if let Some(h) = e.handle {
                h.abort();
            }
        }
    }

    pub fn stop_all(&self) {
        let ids: Vec<String> = self.lock().keys().cloned().collect();
        for id in ids {
            self.stop(&id);
        }
    }

    pub fn note_reading(&self, id: &str, ts: i64) {
        if let Some(e) = self.lock().get(id) {
            let mut s = e.status.lock().unwrap();
            s.first_reading_at.get_or_insert(now_ms());
            s.last_reading_at = Some(ts);
        }
    }

    pub fn status(&self, id: &str) -> Option<CollectorStatus> {
        self.lock().get(id).map(|e| e.status.lock().unwrap().clone())
    }

    /// key → running, for /api/system/status.
    pub fn running_map(&self) -> serde_json::Map<String, serde_json::Value> {
        self.lock()
            .values()
            .map(|e| (e.key.clone(), serde_json::Value::Bool(e.status.lock().unwrap().state == "running")))
            .collect()
    }
}

impl Drop for CollectorManager {
    fn drop(&mut self) {
        self.stop_all();
    }
}

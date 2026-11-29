//! Glue shared by the connector modules: the server's [`Host`], collectors
//! from futures, onboarding helpers.

use std::collections::BTreeMap;
use std::future::Future;
use std::sync::Arc;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{ConnError, Host, HostRef};
use nunsolar_core::{Device, EventLog};
use nunsolar_demo::catalogue::DemoFound;
use nunsolar_live::Publisher;
use nunsolar_store::Store;
use serde_json::{json, Value};

use crate::collectors::{Collector, Sink};
use crate::onboarding::{Adapter, FoundDevice, OnboardingError, Unavailable};

/// The server as a connector sees it: settings and devices from the store,
/// events stored and published live.
pub struct ServerHost {
    pub store: Store,
    pub live: Publisher,
    pub default_timezone: String,
}

impl Host for ServerHost {
    fn settings(&self) -> BTreeMap<String, String> {
        self.store.settings().unwrap_or_default()
    }
    fn set_settings(&self, entries: BTreeMap<String, String>) {
        if let Err(e) = self.store.set_settings(&entries) {
            tracing::warn!("saving connector settings failed: {e:#}");
        }
    }
    fn emit_event(&self, kind: &str, message: String, metadata: Option<Value>, timestamp: i64) {
        let mut e = EventLog::new(kind, message, timestamp);
        e.metadata = metadata;
        match self.store.insert_event(&e) {
            Ok(saved) => self.live.publish_event(&saved),
            Err(err) => tracing::warn!("storing connector event failed: {err:#}"),
        }
    }
    fn devices(&self) -> Vec<Device> {
        self.store.devices().unwrap_or_default()
    }
    fn device(&self, id: &str) -> Option<Device> {
        self.store.device(id).ok().flatten()
    }
    fn update_device(&self, device: &Device) {
        if let Err(e) = self.store.upsert_device(device) {
            tracing::warn!("updating device {} failed: {e:#}", device.id);
        }
    }
    fn timezone(&self) -> String {
        self.store.setting("timezone").ok().flatten().filter(|t| !t.is_empty()).unwrap_or_else(|| self.default_timezone.clone())
    }
}

struct FnCollector<F>(F);

impl<F, Fut> Collector for FnCollector<F>
where
    F: FnOnce(Sink) -> Fut + Send + 'static,
    Fut: Future<Output = anyhow::Result<()>> + Send + 'static,
{
    fn run(self: Box<Self>, sink: Sink) -> BoxFuture<'static, anyhow::Result<()>> {
        Box::pin((self.0)(sink))
    }
}

/// A collector from an async closure that runs until aborted.
pub fn collector<F, Fut>(f: F) -> Box<dyn Collector>
where
    F: FnOnce(Sink) -> Fut + Send + 'static,
    Fut: Future<Output = anyhow::Result<()>> + Send + 'static,
{
    Box::new(FnCollector(f))
}

/// A collector that fails with `reason` (the device cannot be read yet).
pub fn failing(reason: String) -> Box<dyn Collector> {
    collector(move |_sink| async move { Err(anyhow::anyhow!(reason)) })
}

pub fn onboarding_error(e: ConnError) -> OnboardingError {
    OnboardingError { code: e.code, message: e.message, field: e.field }
}

/// A found item, with the connectionInfo (and metadata) the device row will get.
pub struct Found {
    pub external_id: String,
    pub name: String,
    pub kind: String,
    pub model: Option<String>,
    pub detail: Option<String>,
    pub online: Option<bool>,
    pub mode: Option<&'static str>,
    pub existing: Option<Device>,
    pub connection_info: Value,
    pub metadata: Option<Value>,
}

impl Found {
    pub fn new(external_id: impl Into<String>, name: impl Into<String>, kind: &str, connection_info: Value) -> Self {
        Found {
            external_id: external_id.into(),
            name: name.into(),
            kind: kind.into(),
            model: None,
            detail: None,
            online: None,
            mode: None,
            existing: None,
            connection_info,
            metadata: None,
        }
    }

    pub fn into_found(self) -> FoundDevice {
        FoundDevice {
            name: self.existing.as_ref().map(|d| d.name.clone()).unwrap_or(self.name.clone()),
            kind: self.kind.clone(),
            model: self.model,
            detail: self.detail,
            online: self.online,
            mode: self.mode.map(str::to_string),
            already_added: self.existing.is_some(),
            existing_device_id: self.existing.as_ref().map(|d| d.id.clone()),
            payload: DemoFound {
                demo_id: self.external_id,
                name: self.name,
                kind: self.kind,
                model: None,
                detail: None,
                online: self.online,
                mode: self.mode,
                connection_info: self.connection_info,
                metadata: self.metadata,
            },
        }
    }
}

/// The device row for a chosen item (fresh id, enabled).
pub fn new_device(f: &FoundDevice, name: &str) -> Device {
    Device {
        id: uuid::Uuid::new_v4().to_string(),
        name: name.to_string(),
        kind: f.payload.kind.clone(),
        connection_info: f.payload.connection_info.clone(),
        enabled: true,
        last_seen: None,
        metadata: f.payload.metadata.clone(),
    }
}

/// Builds one device per chosen item from its payload (most adapters).
pub fn add_from_payload(items: Vec<(FoundDevice, String)>) -> Vec<Result<(Device, Vec<Device>), OnboardingError>> {
    items.iter().map(|(f, name)| Ok((new_device(f, name), vec![]))).collect()
}

/// Placeholder while a connector module is not wired.
pub fn unavailable(id: &'static str) -> Arc<dyn Adapter> {
    Arc::new(Unavailable(id))
}

pub fn conn<'a>(d: &'a Device, field: &str) -> Option<&'a str> {
    d.connection_info.get(field).and_then(Value::as_str).filter(|s| !s.is_empty())
}

pub fn ok_body(v: Value) -> Result<Value, (u16, String)> {
    Ok(v)
}

#[allow(dead_code)]
pub fn empty() -> Value {
    json!({})
}

#[allow(dead_code)]
pub type HostArc = HostRef;

//! Real device integrations: which collector reads a device, which onboarding
//! adapters can find devices, and how commands reach them. Each connector
//! registers here.

use std::sync::Arc;

use nunsolar_core::Device;
use serde_json::Value;

use crate::app::App;
use crate::collectors::Factory;
use crate::onboarding::Adapter;

/// The collector for a real device, when its connector is available.
pub fn factory() -> Factory {
    Arc::new(|_d: &Device| None)
}

/// Onboarding adapters of the available connectors (the rest answer "not available").
pub fn adapters() -> Vec<Arc<dyn Adapter>> {
    vec![]
}

pub async fn command(_app: &App, device: &Device, _commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
    Err((400, format!("Device type does not support commands: {}", device.kind)))
}

pub async fn ecoflow_set_quota(_app: &App, _device_id: &str, _cfg: &Value) -> anyhow::Result<()> {
    anyhow::bail!("EcoFlow controller not configured")
}

//! Wiring of the bambu connector (being ported).

use std::sync::Arc;

use nunsolar_collector_common::HostRef;
use nunsolar_core::Device;

use super::util;
use crate::collectors::Collector;
use crate::onboarding::Adapter;

pub fn collector(_d: &Device, _host: &HostRef) -> Result<Box<dyn Collector>, String> {
    Err("This connector is not available on this server yet.".into())
}

pub fn adapter(_host: HostRef) -> Arc<dyn Adapter> {
    util::unavailable("bambu")
}

pub async fn command(_host: &HostRef, device: &Device, _commands: &[(String, serde_json::Value)]) -> Result<serde_json::Value, (u16, String)> {
    Err((400, format!("Commands not supported for device type: {}", device.kind)))
}

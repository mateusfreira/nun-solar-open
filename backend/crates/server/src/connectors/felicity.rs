//! Wiring of the felicity connector (being ported).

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
    util::unavailable("felicity")
}

//! Wiring of the SRNE connector (charge controller through the SRNE cloud).

use std::collections::HashMap;
use std::sync::Arc;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::HostRef;
use nunsolar_core::Device;
use nunsolar_srne::{client_for, config_from, existing_client, SrneConfig};
use serde_json::{json, Value};

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

pub fn collector(d: &Device, host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let cfg = config_from(&d.connection_info)?;
    let client = client_for(&d.id, cfg);
    let (id, host) = (d.id.clone(), host.clone());
    Ok(util::collector(move |sink| nunsolar_srne::run(id, client, host, sink)))
}

pub async fn command(_host: &HostRef, device: &Device, commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
    // The collector's client when running; otherwise one from the device's own credentials.
    let client = existing_client(&device.id).or_else(|| config_from(&device.connection_info).ok().map(|c| client_for(&device.id, c)));
    nunsolar_srne::command(&device.id, client, commands).await
}

pub struct Srne;

pub fn adapter(_host: HostRef) -> Arc<dyn Adapter> {
    Arc::new(Srne)
}

impl Adapter for Srne {
    fn id(&self) -> &'static str {
        "srne"
    }
    /// Every controller carries its own sign-in and id: nothing is "connected" for reuse.
    fn state(&self) -> ProviderState {
        ProviderState { available: true, unavailable_reason: None, connected: false, account_label: None }
    }
    fn connect<'a>(&'a self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move {
            let c = creds.ok_or_else(|| {
                OnboardingError::new("invalid_input", "Send the SRNE account email, password and the Wi-Fi module id.").field("username")
            })?;
            let g = |k: &str| c.get(k).cloned().unwrap_or_default();
            let cfg = SrneConfig { username: g("username"), password: g("password"), client_id: g("clientId"), base_url: None };
            let (name, online) = nunsolar_srne::verify(cfg.clone()).await.map_err(util::onboarding_error)?;
            let existing = devices.into_iter().find(|d| {
                d.kind == "srne_controller" && d.conn_str("clientId").unwrap_or("").to_lowercase() == cfg.client_id.to_lowercase()
            });
            let mut f = Found::new(
                &cfg.client_id,
                name.map(|n| n.trim().to_string()).filter(|n| !n.is_empty()).unwrap_or_else(|| "SRNE charge controller".into()),
                "srne_controller",
                json!({"type": "srne_cloud", "username": cfg.username, "password": cfg.password, "clientId": cfg.client_id}),
            );
            f.detail = Some(cfg.client_id.clone());
            f.online = Some(online);
            f.existing = existing;
            Ok(AdapterResult { account_label: cfg.username, devices: vec![f.into_found()], warnings: vec![] })
        })
    }
    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>> {
        Box::pin(async move { util::add_from_payload(items) })
    }
}

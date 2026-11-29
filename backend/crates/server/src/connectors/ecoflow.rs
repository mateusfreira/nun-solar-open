//! Wiring of the EcoFlow connector (DELTA 2 through the IoT Open API).

use std::collections::HashMap;
use std::sync::Arc;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{HostRef, ONBOARDING_TIMEOUT};
use nunsolar_core::Device;
use nunsolar_ecoflow::{onboarding, parse_quick_command, EcoFlowCommand, RestClient, NOT_CONFIGURED};
use serde_json::{json, Value};

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

pub fn collector(d: &Device, host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let cfg = nunsolar_ecoflow::config(d, &host.settings())?;
    Ok(util::collector(move |sink| nunsolar_ecoflow::run(cfg, sink)))
}

/// Dashboard quick settings: only the allow-list (never the AC output).
pub async fn command(host: &HostRef, device: &Device, commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
    let cmd = parse_quick_command(commands).map_err(|e| (400, e))?;
    if nunsolar_ecoflow::saved_keys(&host.settings()).is_none() {
        return Err((400, NOT_CONFIGURED.into()));
    }
    nunsolar_ecoflow::set_quota(host.as_ref(), &device.id, &cmd).await.map_err(|e| (502, format!("Command failed: {e:#}")))?;
    let cmds: Vec<Value> = commands.iter().map(|(c, v)| json!({"code": c, "value": v})).collect();
    Ok(json!({"success": true, "deviceId": device.id, "commands": cmds}))
}

/// Rule action `ecoflow_set_quota`: `cfg` is `{deviceId, moduleType, operateType, params}`.
pub async fn set_quota(host: &HostRef, device_id: &str, cfg: &Value) -> anyhow::Result<()> {
    let cmd = EcoFlowCommand::from_value(cfg).ok_or_else(|| anyhow::anyhow!("Invalid ecoflow_set_quota config: moduleType and operateType are required"))?;
    nunsolar_ecoflow::set_quota(host.as_ref(), device_id, &cmd).await
}

pub struct EcoFlow {
    host: HostRef,
}

pub fn adapter(host: HostRef) -> Arc<dyn Adapter> {
    Arc::new(EcoFlow { host })
}

impl Adapter for EcoFlow {
    fn id(&self) -> &'static str {
        "ecoflow"
    }
    fn state(&self) -> ProviderState {
        let (connected, account_label) = onboarding::state(self.host.as_ref());
        ProviderState { available: true, unavailable_reason: None, connected, account_label }
    }
    fn connect<'a>(&'a self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move {
            let g = |c: &HashMap<String, String>, k: &str| c.get(k).cloned().unwrap_or_default();
            let typed = creds.as_ref().map(|c| (g(c, "accessKey"), g(c, "secretKey"), g(c, "region")));
            let (label, items) = onboarding::connect(self.host.as_ref(), typed, &devices, ONBOARDING_TIMEOUT, |keys| async move {
                RestClient::new(keys).list_devices().await
            })
            .await
            .map_err(util::onboarding_error)?;
            let devices = items
                .into_iter()
                .map(|i| {
                    let mut f = Found::new(i.external_id, i.name, "ecoflow_delta", i.connection_info);
                    f.model = i.model;
                    f.detail = i.detail;
                    f.online = i.online;
                    f.existing = i.existing;
                    f.into_found()
                })
                .collect();
            Ok(AdapterResult { account_label: label, devices, warnings: vec![] })
        })
    }
    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>> {
        Box::pin(async move { util::add_from_payload(items) })
    }
}

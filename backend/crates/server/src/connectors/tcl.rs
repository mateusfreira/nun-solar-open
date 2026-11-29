//! Wiring of the TCL connector (TCL Home air conditioners).

use std::collections::HashMap;
use std::sync::Arc;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{HostRef, ONBOARDING_TIMEOUT};
use nunsolar_core::Device;
use nunsolar_tcl::{commands_to_desired, onboarding, saved_account, shared_client};
use serde_json::{json, Value};

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

pub fn collector(d: &Device, host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let cfg = nunsolar_tcl::config(d, &host.settings())?;
    Ok(util::collector(move |sink| nunsolar_tcl::run(cfg, sink)))
}

/// Publishes a shadow desired-state patch through the cloud.
pub async fn command(host: &HostRef, device: &Device, commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
    let Some((user, pass)) = saved_account(&host.settings()) else {
        return Err((400, "TCL Home not configured — set tcl_username / tcl_password in settings".into()));
    };
    let Some(tcl_id) = util::conn(device, "deviceId") else {
        return Err((400, "TCL deviceId not set on device".into()));
    };
    // As the original: a bad value fails inside the send, so it is a 502 too.
    let desired = commands_to_desired(commands).map_err(|e| (502, format!("Command failed: {e}")))?;
    shared_client(&user, &pass).set_state(tcl_id, &desired).await.map_err(|e| (502, format!("Command failed: {e:#}")))?;
    let cmds: Vec<Value> = commands.iter().map(|(c, v)| json!({"code": c, "value": v})).collect();
    Ok(json!({"success": true, "deviceId": device.id, "commands": cmds}))
}

pub struct Tcl {
    host: HostRef,
}

pub fn adapter(host: HostRef) -> Arc<dyn Adapter> {
    Arc::new(Tcl { host })
}

impl Adapter for Tcl {
    fn id(&self) -> &'static str {
        "tcl"
    }
    fn state(&self) -> ProviderState {
        let (connected, account_label) = onboarding::state(self.host.as_ref());
        ProviderState { available: true, unavailable_reason: None, connected, account_label }
    }
    fn connect<'a>(&'a self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move {
            let typed = creds.as_ref().map(|c| (c.get("username").cloned().unwrap_or_default(), c.get("password").cloned().unwrap_or_default()));
            // A throwaway client: the live one is only replaced once the sign-in is verified (and saved).
            let (label, items) = onboarding::connect(self.host.as_ref(), typed, &devices, ONBOARDING_TIMEOUT, |u, p| async move {
                nunsolar_tcl::TclClient::new(&u, &p).list_devices().await
            })
            .await
            .map_err(util::onboarding_error)?;
            let devices = items
                .into_iter()
                .map(|i| {
                    let mut f = Found::new(i.external_id, i.name, "tcl_ac", i.connection_info);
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

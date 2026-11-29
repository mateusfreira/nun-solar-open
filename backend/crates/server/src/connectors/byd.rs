//! Wiring of the BYD connector (car through the phone bridge).

use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;
use std::time::Duration;

use futures_util::future::BoxFuture;
use nunsolar_byd::{client_for, command_to_action, BydAction, BydBridgeClient};
use nunsolar_collector_common::{map_error, ConnError, HostRef};
use nunsolar_core::Device;
use serde_json::{json, Value};

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

pub fn collector(d: &Device, host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let client = client_for(util::conn(d, "baseUrl"), &host.settings())
        .ok_or_else(|| "The BYD bridge address and token are not configured.".to_string())?;
    let (id, host) = (d.id.clone(), host.clone());
    Ok(util::collector(move |sink| nunsolar_byd::run(id, client, host, sink)))
}

pub async fn command(host: &HostRef, device: &Device, commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
    let action = command_to_action(commands);
    let Some(client) = client_for(util::conn(device, "baseUrl"), &host.settings()) else {
        return Err((400, "BYD bridge not configured — set byd_bridge_url / byd_bridge_token in settings".into()));
    };
    let Some(action) = action else { return Err((400, "BYD supports only lock / unlock commands".into())) };
    let res = match action {
        BydAction::Lock => client.lock().await,
        BydAction::Unlock => client.unlock().await,
    };
    match res {
        Ok(result) => {
            if result.get("ok") == Some(&Value::Bool(false)) {
                return Err((502, format!("BYD {} did not confirm", action.as_str())));
            }
            Ok(json!({"success": true, "deviceId": device.id, "action": action.as_str(), "result": result}))
        }
        Err(e) => Err((502, format!("Command failed: {e:#}"))),
    }
}

fn host_of(url: &str) -> String {
    url.split("://").nth(1).map(|r| r.split('/').next().unwrap_or(r).to_string()).unwrap_or_else(|| url.to_string())
}

/// Bridge error messages → onboarding codes (401/403 = token refused).
pub fn map_bridge_error(e: &anyhow::Error, host: &str, token: &str) -> ConnError {
    let m = format!("{e}");
    if let Some(rest) = m.strip_prefix("BYD bridge ") {
        if let Some((_, status)) = rest.split_once("-> ") {
            if status.starts_with("401") || status.starts_with("403") {
                return ConnError::new("bad_credentials", "The BYD bridge refused the token. Use the token the bridge was started with.")
                    .field("bridgeToken");
            }
            if status.chars().next().map_or(false, |c| c.is_ascii_digit()) {
                return ConnError::new(
                    "unreachable",
                    format!("The BYD bridge answered with an error (HTTP {status}). Check that the bridge and its phone are running."),
                );
            }
        }
    }
    map_error(e, &format!("the BYD bridge at {host}"), &[token])
}

pub struct Byd {
    host: HostRef,
}

pub fn adapter(host: HostRef) -> Arc<dyn Adapter> {
    Arc::new(Byd { host })
}

impl Byd {
    fn saved(&self) -> Option<(String, String)> {
        let s = self.host.settings();
        let url = s.get("byd_bridge_url").filter(|v| !v.is_empty())?.clone();
        let token = s.get("byd_bridge_token").filter(|v| !v.is_empty())?.clone();
        Some((url, token))
    }
}

impl Adapter for Byd {
    fn id(&self) -> &'static str {
        "byd"
    }
    fn state(&self) -> ProviderState {
        let saved = self.saved();
        ProviderState { available: true, unavailable_reason: None, connected: saved.is_some(), account_label: saved.map(|(u, _)| host_of(&u)) }
    }
    fn connect<'a>(&'a self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move {
            let bridge = match &creds {
                Some(c) => Some((
                    c.get("bridgeUrl").cloned().unwrap_or_default().trim_end_matches('/').to_string(),
                    c.get("bridgeToken").cloned().unwrap_or_default(),
                )),
                None => self.saved(),
            };
            let (url, token) = bridge.ok_or_else(|| OnboardingError::new("not_configured", "No BYD bridge is saved yet. Send its address and token."))?;
            let lower = url.to_lowercase();
            if !(lower.starts_with("http://") || lower.starts_with("https://")) {
                return Err(OnboardingError::new("invalid_input", "The bridge address must start with http:// or https://").field("bridgeUrl"));
            }
            let h = host_of(&url);
            let status = BydBridgeClient::new(&url, &token, Duration::from_secs(15))
                .get_status(false)
                .await
                .map_err(|e| util::onboarding_error(map_bridge_error(&e, &h, &token)))?;
            if creds.is_some() && self.saved() != Some((url.clone(), token.clone())) {
                let mut s = BTreeMap::new();
                s.insert("byd_bridge_url".to_string(), url.clone());
                s.insert("byd_bridge_token".to_string(), token.clone());
                self.host.set_settings(s);
            }
            let parts: Vec<String> = [
                status.soc.map(|v| format!("battery {}%", v.round() as i64)),
                status.range_km.map(|v| format!("{} km", v.round() as i64)),
            ]
            .into_iter()
            .flatten()
            .collect();
            let mut f = Found::new("byd-car", "BYD car", "byd_car", json!({"type": "byd_bridge"}));
            f.detail = (!parts.is_empty()).then(|| parts.join(" · "));
            f.online = Some(true);
            f.existing = devices.into_iter().find(|d| d.kind == "byd_car");
            Ok(AdapterResult { account_label: h, devices: vec![f.into_found()], warnings: vec![] })
        })
    }
    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>> {
        Box::pin(async move { util::add_from_payload(items) })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bridge_errors_map_to_onboarding_codes() {
        let e = anyhow::anyhow!("BYD bridge GET /status -> 401 Unauthorized");
        let m = map_bridge_error(&e, "bridge", "tok");
        assert_eq!((m.code, m.field.as_deref()), ("bad_credentials", Some("bridgeToken")));
        let e = anyhow::anyhow!("BYD bridge GET /status -> 500 Internal Server Error");
        assert_eq!(map_bridge_error(&e, "bridge", "tok").code, "unreachable");
        assert_eq!(host_of("http://mac-server:8787/x"), "mac-server:8787");
    }
}

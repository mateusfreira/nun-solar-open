//! Wiring of the Tuya connector: collectors (LAN with cloud fallback, or
//! cloud), commands (LAN first, cloud fallback), and the onboarding adapter
//! (cloud project keys → device list, devices heard on the LAN read locally).

use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;
use std::time::Duration;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{map_error, mask_key, scrub, with_timeout, ConnError, HostRef, ONBOARDING_TIMEOUT};
use nunsolar_core::Device;
use nunsolar_tuya::service::{self, CloudKeys};
use nunsolar_tuya::{category_to_type, cloud_calls_per_device_per_day, region_host, scan_local_devices, TuyaQuotaError};
use serde_json::{json, Value};

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

pub fn collector(d: &Device, host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let c = service::build_collector(d, host)?;
    Ok(util::collector(move |sink| c.run(sink)))
}

pub async fn command(host: &HostRef, device: &Device, commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
    service::send_command(host, device, commands).await
}

/// Vendor-specific failures first, then the generic network ones.
fn map_tuya_error(e: &anyhow::Error, secrets: &[&str]) -> ConnError {
    if let Some(q) = e.downcast_ref::<TuyaQuotaError>() {
        return ConnError::new("quota", scrub(&format!("The Tuya cloud is not taking calls right now: {q}. Try again later."), secrets));
    }
    let m = format!("{e}");
    if let Some(rest) = m.strip_prefix("GET_TOKEN_FAILED") {
        let msg = format!(
            "Tuya did not accept these keys ({}). Check the Access ID, the Access Secret and the data center of your cloud project.",
            rest.trim()
        );
        return ConnError::new("bad_credentials", scrub(&msg, secrets)).field("accessKey");
    }
    if let Some(rest) = m.strip_prefix("Tuya list error:") {
        let msg = format!(
            "Tuya refused to list the devices ({}). Check that the cloud project has the IoT Core service and that your app account is linked to it.",
            rest.trim()
        );
        return ConnError::new("failed", scrub(&msg, secrets));
    }
    map_error(e, "the Tuya cloud", secrets)
}

pub struct Tuya {
    host: HostRef,
}

pub fn adapter(host: HostRef) -> Arc<dyn Adapter> {
    Arc::new(Tuya { host })
}

fn tuya_info<'a>(d: &'a Device, k: &str) -> Option<&'a str> {
    d.connection_info.get(k).and_then(Value::as_str)
}

impl Tuya {
    async fn do_connect(&self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> Result<AdapterResult, ConnError> {
        let settings = self.host.settings();
        let saved = service::saved_keys(&settings);
        let live = service::cloud_client(&self.host);
        let mut fresh: Option<CloudKeys> = None;
        let (client, label_key, secret) = match &creds {
            Some(c) => {
                let g = |k: &str| c.get(k).cloned().unwrap_or_default();
                let keys = CloudKeys { access_key: g("accessKey"), secret_key: g("secretKey"), base_url: region_host(&g("region")).to_string() };
                // Same keys as the live client: use it, so its counter stays the single source of truth.
                let client = match (&live, saved.as_ref() == Some(&keys)) {
                    (Some(l), true) => l.clone(),
                    _ => {
                        fresh = Some(keys.clone());
                        Arc::new(service::candidate_client(&self.host, &keys))
                    }
                };
                (client, keys.access_key.clone(), keys.secret_key.clone())
            }
            None => {
                let client = live.clone().ok_or_else(|| {
                    ConnError::new("not_configured", "No Tuya cloud project is connected yet. Send the Access ID and Access Secret.")
                })?;
                let k = saved.clone().map(|k| (k.access_key, k.secret_key)).unwrap_or_default();
                (client, k.0, k.1)
            }
        };

        // One cloud request (no retries: each spends budget) and one LAN listen, side by side.
        let lan = tokio::spawn(scan_local_devices(Duration::from_secs(6)));
        let cloud = with_timeout(ONBOARDING_TIMEOUT, client.list_devices(0)).await.map_err(|e| map_tuya_error(&e, &[secret.as_str()]))?;
        let on_lan: HashMap<String, nunsolar_tuya::ScannedTuyaDevice> =
            lan.await.unwrap_or_default().into_iter().map(|s| (s.gw_id.clone(), s)).collect();

        if let Some(k) = &fresh {
            let mut m = BTreeMap::new();
            m.insert("tuya_access_key".to_string(), k.access_key.clone());
            m.insert("tuya_secret_key".to_string(), k.secret_key.clone());
            m.insert("tuya_base_url".to_string(), k.base_url.clone());
            self.host.set_settings(m);
        }

        let existing: Vec<Device> = devices.into_iter().filter(|d| d.kind.starts_with("tuya_")).collect();
        let mut found = vec![];
        for d in cloud.iter() {
            let Some(id) = d.get("id").and_then(Value::as_str).filter(|s| !s.is_empty()) else { continue };
            let added = existing.iter().find(|x| tuya_info(x, "deviceId") == Some(id)).cloned();
            let lan = on_lan.get(id);
            let local_key = d.get("local_key").and_then(Value::as_str).filter(|s| !s.is_empty());
            // Local only when the device itself answered on this network: the address the
            // cloud reports is usually the home's public one.
            let mode: &'static str = match &added {
                Some(a) if tuya_info(a, "type") == Some("tuya_local") => "local",
                Some(_) => "cloud",
                None if lan.is_some() && local_key.is_some() => "local",
                None => "cloud",
            };
            let ci = match (mode, lan, local_key) {
                ("local", Some(l), Some(k)) => {
                    let mut ci = json!({"type": "tuya_local", "deviceId": id, "localKey": k, "ip": l.ip});
                    if !l.version.is_empty() {
                        ci["protocolVersion"] = json!(l.version);
                    }
                    ci
                }
                _ => json!({"type": "tuya_cloud", "deviceId": id}),
            };
            let name = d.get("name").and_then(Value::as_str).map(str::trim).filter(|s| !s.is_empty()).unwrap_or("Tuya device");
            let kind = match &added {
                Some(a) => a.kind.clone(),
                None => category_to_type(d.get("category").and_then(Value::as_str).unwrap_or("")).to_string(),
            };
            let mut f = Found::new(id, name, &kind, ci);
            f.model = d.get("product_name").and_then(Value::as_str).filter(|s| !s.is_empty()).map(str::to_string);
            f.detail = Some(if mode == "local" { "On your network" } else { "Through the Tuya cloud" }.to_string());
            f.online = d.get("online").and_then(Value::as_bool);
            f.mode = Some(mode);
            f.existing = added;
            found.push(f);
        }

        let new_cloud = found.iter().filter(|f| f.existing.is_none() && f.mode == Some("cloud")).count();
        let mut warnings = vec![];
        if new_cloud > 0 {
            let per_device = cloud_calls_per_device_per_day(service::poll_interval(&settings).as_millis() as u64);
            let already_cloud = existing.iter().filter(|d| tuya_info(d, "type") != Some("tuya_local")).count();
            let budget = service::daily_budget(&settings);
            let projected = (new_cloud + already_cloud) as u64 * per_device;
            let share = if already_cloud > 0 { format!(" With the {already_cloud} already read that way, that is") } else { " That is".to_string() };
            let over = if projected > budget as u64 {
                " That is over the budget: once it is spent, cloud readings stop until midnight UTC. Add fewer of them, or put them on this network."
            } else {
                ""
            };
            warnings.push(json!({
                "code": "tuya_cloud_devices",
                "message": format!(
                    "{new_cloud} device{} not found on this network and would be read through the Tuya cloud.{share} about {projected} calls a day ({per_device} per device) against a daily budget of {budget}.{over}",
                    if new_cloud == 1 { " was" } else { "s were" }
                ),
            }));
        }
        Ok(AdapterResult { account_label: mask_key(&label_key), devices: found.into_iter().map(Found::into_found).collect(), warnings })
    }
}

impl Adapter for Tuya {
    fn id(&self) -> &'static str {
        "tuya"
    }
    fn state(&self) -> ProviderState {
        let keys = service::saved_keys(&self.host.settings());
        ProviderState { available: true, unavailable_reason: None, connected: keys.is_some(), account_label: keys.map(|k| mask_key(&k.access_key)) }
    }
    fn connect<'a>(&'a self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move { self.do_connect(creds, devices).await.map_err(util::onboarding_error) })
    }
    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>> {
        Box::pin(async move { util::add_from_payload(items) })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn error_rules() {
        let e = anyhow::Error::new(TuyaQuotaError("Tuya daily API budget spent (500/500)".into()));
        assert_eq!(map_tuya_error(&e, &[]).code, "quota");
        let e = anyhow::anyhow!("GET_TOKEN_FAILED 1004, sign invalid");
        let m = map_tuya_error(&e, &[]);
        assert_eq!((m.code, m.field.as_deref()), ("bad_credentials", Some("accessKey")));
        assert!(m.message.contains("(1004, sign invalid)"));
        let e = anyhow::anyhow!("Tuya list error: permission deny");
        assert_eq!(map_tuya_error(&e, &[]).code, "failed");
    }

    #[tokio::test]
    async fn connect_without_saved_keys_is_not_configured() {
        let host: HostRef = nunsolar_collector_common::MemHost::with_settings(&[]);
        let a = Tuya { host };
        assert!(!a.state().connected);
        let e = a.connect(None, vec![]).await.err().unwrap();
        assert_eq!(e.code, "not_configured");
    }
}

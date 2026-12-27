//! Wiring of the Tuya connector: collectors (LAN with cloud fallback, or
//! cloud), commands (LAN first, cloud fallback), and the onboarding adapter
//! (cloud project keys → device list, devices heard on the LAN read locally).
//!
//! A switch with several buttons is offered as one item per button ("Lab
//! lights 1" … "Lab lights 6"): each becomes a device of its own, and all of
//! them are read with one call (see `nunsolar_tuya::switch_hub`).

use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;
use std::time::Duration;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{map_error, mask_key, scrub, with_timeout, ConnError, HostRef, ONBOARDING_TIMEOUT};
use nunsolar_core::Device;
use nunsolar_tuya::service::{self, CloudKeys};
use nunsolar_tuya::{
    category_to_type, cloud_calls_per_device_per_day, is_default_switch_code, plan_switch_channels, region_host, scan_local_devices, ScannedTuyaDevice, TuyaQuotaError,
};
use serde_json::{json, Value};

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

pub fn collector(d: &Device, host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let reader = service::build_reader(d, host)?;
    Ok(util::collector(move |sink| reader.run(sink)))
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
        let (found, warnings) = found_devices(&cloud, &on_lan, &existing, &settings);
        Ok(AdapterResult { account_label: mask_key(&label_key), devices: found.into_iter().map(Found::into_found).collect(), warnings })
    }
}

/// Two rows are the same outlet when they share the Tuya device and the button
/// (an ordinary switch is button `switch_1`).
fn same_button(a: Option<&str>, b: Option<&str>) -> bool {
    a == b || (is_default_switch_code(a) && is_default_switch_code(b))
}

/// The cloud device list as the wizard offers it, and the cloud-cost warning.
/// The list already carries every device's status: no extra call to find its buttons.
fn found_devices(
    cloud: &[Value],
    on_lan: &HashMap<String, ScannedTuyaDevice>,
    existing: &[Device],
    settings: &BTreeMap<String, String>,
) -> (Vec<Found>, Vec<Value>) {
    let mut found = vec![];
    // Tuya ids that would newly be read through the cloud.
    let mut new_cloud: Vec<&str> = vec![];
    let already_cloud: Vec<&str> = {
        let mut ids: Vec<&str> = existing.iter().filter(|d| tuya_info(d, "type") != Some("tuya_local")).filter_map(|d| tuya_info(d, "deviceId")).collect();
        ids.sort_unstable();
        ids.dedup();
        ids
    };
    for d in cloud.iter() {
        let Some(id) = d.get("id").and_then(Value::as_str).filter(|s| !s.is_empty()) else { continue };
        let rows: Vec<&Device> = existing.iter().filter(|x| tuya_info(x, "deviceId") == Some(id)).collect();
        let lan = on_lan.get(id);
        let local_key = d.get("local_key").and_then(Value::as_str).filter(|s| !s.is_empty());
        let name = d.get("name").and_then(Value::as_str).map(str::trim).filter(|s| !s.is_empty()).unwrap_or("Tuya device");
        let category = d.get("category").and_then(Value::as_str).unwrap_or("");
        // Smoke and gas detectors are read through the cloud event log, never on the network.
        let alarm = nunsolar_tuya::is_alarm_category(category);
        for button in plan_switch_channels(name, d.get("status").unwrap_or(&Value::Null)) {
            let code = button.switch_code.as_deref();
            let added = rows.iter().find(|x| same_button(tuya_info(x, "switchCode"), code)).map(|x| (*x).clone());
            // Local only when the device itself answered on this network: the address the
            // cloud reports is usually the home's public one. The buttons of one switch
            // are read the same way: a new one follows those already added.
            let mode: &'static str = match added.as_ref().or(rows.first().copied()) {
                _ if alarm => "cloud",
                Some(a) if tuya_info(a, "type") == Some("tuya_local") => "local",
                Some(_) => "cloud",
                None if lan.is_some() && local_key.is_some() => "local",
                None => "cloud",
            };
            let mut ci = match (mode, lan, local_key) {
                ("local", Some(l), Some(k)) => {
                    let mut ci = json!({"type": "tuya_local", "deviceId": id, "localKey": k, "ip": l.ip});
                    if !l.version.is_empty() {
                        ci["protocolVersion"] = json!(l.version);
                    }
                    ci
                }
                _ if alarm => json!({"type": "tuya_cloud", "deviceId": id, "category": category}),
                _ => json!({"type": "tuya_cloud", "deviceId": id}),
            };
            if let Some(code) = code {
                ci["switchCode"] = json!(code);
            }
            let kind = match &added {
                Some(a) => a.kind.clone(),
                None => category_to_type(d.get("category").and_then(Value::as_str).unwrap_or("")).to_string(),
            };
            let how = if mode == "local" { "On your network" } else { "Through the Tuya cloud" };
            let external_id = match code {
                Some(code) => format!("{id}#{code}"),
                None => id.to_string(),
            };
            let mut f = Found::new(external_id, button.name.as_str(), &kind, ci);
            f.model = d.get("product_name").and_then(Value::as_str).filter(|s| !s.is_empty()).map(str::to_string);
            f.detail = Some(match button.button {
                Some((n, of)) => format!("Button {n} of {of} · {how}"),
                None => how.to_string(),
            });
            f.online = d.get("online").and_then(Value::as_bool);
            f.mode = Some(mode);
            // What the cloud budget pays for is the switch, not its buttons: each Tuya device counts once.
            if added.is_none() && mode == "cloud" && !already_cloud.contains(&id) && !new_cloud.contains(&id) {
                new_cloud.push(id);
            }
            f.existing = added;
            found.push(f);
        }
    }

    let new_cloud = new_cloud.len();
    let mut warnings = vec![];
    if new_cloud > 0 {
        let per_device = cloud_calls_per_device_per_day(service::poll_interval(settings).as_millis() as u64);
        let already_cloud = already_cloud.len();
        let budget = service::daily_budget(settings);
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
    (found, warnings)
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

    fn row(id: &str, kind: &str, ci: Value, name: &str) -> Device {
        serde_json::from_value(json!({"id": id, "name": name, "type": kind, "connectionInfo": ci, "enabled": true})).unwrap()
    }

    fn heard(id: &str, ip: &str, version: &str) -> (String, ScannedTuyaDevice) {
        (id.to_string(), ScannedTuyaDevice { gw_id: id.into(), ip: ip.into(), version: version.into(), product_key: String::new(), encrypt: true, active: 2 })
    }

    fn settings(poll_secs: &str) -> BTreeMap<String, String> {
        [("tuya_poll_interval".to_string(), poll_secs.to_string())].into_iter().collect()
    }

    fn lab_lights() -> Value {
        let mut status = vec![json!({"code": "child_lock", "value": false})];
        status.extend((11..=16).map(|n| json!({"code": format!("switch_{n}"), "value": false})));
        json!({"id": "LAB", "name": "Lab lights", "category": "kg", "product_name": "INT NEO 8 Zigbee", "online": true, "sub": true, "local_key": "key-lab", "ip": "", "status": status})
    }

    fn kitchen() -> Value {
        json!({"id": "K", "name": "Kitchen", "category": "kg", "product_name": "2 Gang", "online": true, "local_key": "key-K", "ip": "203.0.113.9",
            "status": [{"code": "switch_1", "value": true}, {"code": "switch_2", "value": false}, {"code": "switch_backlight", "value": true}]})
    }

    // "Lab lights": six relays behind one Zigbee device, reported as switch_11 … switch_16.
    #[test]
    fn a_switch_with_several_buttons_is_offered_once_per_button_and_costs_the_budget_once() {
        let plug = json!({"id": "A", "name": "Fridge plug", "category": "cz", "product_name": "Plug 16A", "online": true, "local_key": "key-A", "ip": "203.0.113.9",
            "status": [{"code": "switch_1", "value": true}, {"code": "child_lock", "value": false}]});
        let on_lan: HashMap<_, _> = [heard("A", "192.168.1.20", "3.4"), heard("K", "192.168.1.30", "3.3")].into_iter().collect();
        let (found, warnings) = found_devices(&[lab_lights(), kitchen(), plug], &on_lan, &[], &settings("1800"));
        let rows: Vec<(String, String, &str)> = found.iter().map(|f| (f.name.clone(), f.detail.clone().unwrap(), f.mode.unwrap())).collect();
        let expect = |name: &str, detail: &str, mode: &'static str| (name.to_string(), detail.to_string(), mode);
        assert_eq!(rows, [
            expect("Lab lights 1", "Button 1 of 6 · Through the Tuya cloud", "cloud"),
            expect("Lab lights 2", "Button 2 of 6 · Through the Tuya cloud", "cloud"),
            expect("Lab lights 3", "Button 3 of 6 · Through the Tuya cloud", "cloud"),
            expect("Lab lights 4", "Button 4 of 6 · Through the Tuya cloud", "cloud"),
            expect("Lab lights 5", "Button 5 of 6 · Through the Tuya cloud", "cloud"),
            expect("Lab lights 6", "Button 6 of 6 · Through the Tuya cloud", "cloud"),
            expect("Kitchen 1", "Button 1 of 2 · On your network", "local"),
            expect("Kitchen 2", "Button 2 of 2 · On your network", "local"),
            expect("Fridge plug", "On your network", "local"),
        ]);
        // Every button has a handle of its own.
        let mut ids: Vec<&str> = found.iter().map(|f| f.external_id.as_str()).collect();
        ids.dedup();
        assert_eq!(ids.len(), 9);
        // What each row will be stored with.
        assert_eq!(found[2].connection_info, json!({"type": "tuya_cloud", "deviceId": "LAB", "switchCode": "switch_13"}));
        assert_eq!(found[7].connection_info, json!({"type": "tuya_local", "deviceId": "K", "localKey": "key-K", "ip": "192.168.1.30", "protocolVersion": "3.3", "switchCode": "switch_2"}));
        assert_eq!(found[8].connection_info, json!({"type": "tuya_local", "deviceId": "A", "localKey": "key-A", "ip": "192.168.1.20", "protocolVersion": "3.4"}));
        assert_eq!((found[2].kind.as_str(), found[8].kind.as_str()), ("tuya_switch", "tuya_plug"));
        // Six buttons are one switch for the budget: 48 calls a day, not 288.
        let message = warnings[0]["message"].as_str().unwrap();
        assert!(message.contains("1 device was not found on this network"), "{message}");
        assert!(message.contains("48 calls a day (48 per device)"), "{message}");
    }

    #[test]
    fn a_button_already_added_is_marked_by_itself_and_a_new_one_is_read_like_its_siblings() {
        let mut k = kitchen();
        k["status"] = json!([{"code": "switch_1", "value": true}, {"code": "switch_2", "value": false}, {"code": "switch_3", "value": false}]);
        // Button 2 is stored and read through the cloud, although the switch answers on the network.
        let stored = row("k2", "tuya_switch", json!({"type": "tuya_cloud", "deviceId": "K", "switchCode": "switch_2"}), "Pia");
        let on_lan: HashMap<_, _> = [heard("K", "192.168.1.30", "3.3")].into_iter().collect();
        let (found, warnings) = found_devices(&[k.clone()], &on_lan, &[stored], &settings("60"));
        let rows: Vec<(String, bool, &str)> = found.into_iter().map(|f| { let mode = f.mode.unwrap(); let f = f.into_found(); (f.name, f.already_added, mode) }).collect();
        assert_eq!(rows, [("Kitchen 1".to_string(), false, "cloud"), ("Pia".to_string(), true, "cloud"), ("Kitchen 3".to_string(), false, "cloud")]);
        // The switch is already paid for by button 2: the new buttons add nothing to the budget.
        assert!(warnings.is_empty());

        // A row stored before its switch had buttons is the first one.
        let old = row("old", "tuya_switch", json!({"type": "tuya_local", "deviceId": "K", "localKey": "key-K", "ip": "192.168.1.9"}), "Kitchen");
        let (found, _) = found_devices(&[k], &HashMap::new(), &[old], &settings("60"));
        let rows: Vec<(String, bool, &str)> = found.into_iter().map(|f| { let mode = f.mode.unwrap(); let f = f.into_found(); (f.name, f.already_added, mode) }).collect();
        assert_eq!(rows, [("Kitchen".to_string(), true, "local"), ("Kitchen 2".to_string(), false, "local"), ("Kitchen 3".to_string(), false, "local")]);
    }

    #[test]
    fn ordinary_devices_are_offered_as_before() {
        let cloud = [
            json!({"id": "A", "name": "Fridge plug", "category": "cz", "online": true, "local_key": "key-A", "ip": "203.0.113.9"}),
            json!({"id": "B", "name": "Pump", "category": "cz", "online": true, "local_key": "key-B", "ip": "203.0.113.9"}),
            json!({"id": "C", "name": " ", "category": "ywbj", "online": false, "local_key": "", "ip": ""}),
            json!({"id": "G", "name": "Gas sensor", "category": "rqbj", "online": true, "local_key": "key-G", "ip": "203.0.113.9"}),
        ];
        let on_lan: HashMap<_, _> = [heard("A", "192.168.1.20", "3.4"), heard("C", "192.168.1.22", "3.3"), heard("G", "192.168.1.23", "3.5")].into_iter().collect();
        let stored = row("old-cloud", "tuya_plug", json!({"type": "tuya_cloud", "deviceId": "Z"}), "Z");
        let (found, warnings) = found_devices(&cloud, &on_lan, &[stored], &settings("60"));
        let rows: Vec<(&str, &str, &str, &Value)> = found.iter().map(|f| (f.name.as_str(), f.kind.as_str(), f.mode.unwrap(), &f.connection_info)).collect();
        assert_eq!(rows, [
            ("Fridge plug", "tuya_plug", "local", &json!({"type": "tuya_local", "deviceId": "A", "localKey": "key-A", "ip": "192.168.1.20", "protocolVersion": "3.4"})),
            ("Pump", "tuya_plug", "cloud", &json!({"type": "tuya_cloud", "deviceId": "B"})),
            // Smoke and gas detectors: through the cloud event log, even when heard on the network.
            ("Tuya device", "tuya_sensor", "cloud", &json!({"type": "tuya_cloud", "deviceId": "C", "category": "ywbj"})),
            ("Gas sensor", "tuya_sensor", "cloud", &json!({"type": "tuya_cloud", "deviceId": "G", "category": "rqbj"})),
        ]);
        // 3 new cloud devices + 1 already read that way = 4 × 288 = 1152, over the 500 budget.
        let message = warnings[0]["message"].as_str().unwrap();
        assert!(message.contains("3 devices were not found on this network"), "{message}");
        assert!(message.contains("With the 1 already read that way, that is about 1152 calls a day (288 per device) against a daily budget of 500"), "{message}");
        assert!(message.contains("over the budget"), "{message}");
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

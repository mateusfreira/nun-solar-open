//! Wiring of the JBD ("XiaoXiang") Bluetooth batteries: read through the
//! Bluetooth helper next to the server (`JBD_BRIDGE_URL`, default
//! http://127.0.0.1:8477); the server itself never goes near Bluetooth.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use futures_util::future::BoxFuture;
use nunsolar_collector_common::HostRef;
use nunsolar_core::Device;
use nunsolar_jbd::transport::BmsHealth;
use nunsolar_jbd::{
    bridge_url_from_env, describe_bms_problem, normalize_address, poll_interval_from_env, read_bms_sample, BmsCode, BmsError, BmsSample,
    BmsTransport, HttpBmsTransport, JbdCollector, OnProblem,
};
use serde_json::{json, Value};

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

const NO_HELPER: &str = "This server has no Bluetooth helper, so it cannot read Bluetooth batteries.";

/// The helper, unless `JBD_BRIDGE_URL` is set to empty (no helper on this server).
fn transport() -> Option<Arc<dyn BmsTransport>> {
    let url = bridge_url_from_env();
    (!url.trim().is_empty()).then(|| Arc::new(HttpBmsTransport::new(&url)) as Arc<dyn BmsTransport>)
}

pub fn collector(d: &Device, _host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let address = d.conn_str("address");
    if d.connection_type() != "jbd_ble" || address.and_then(normalize_address).is_none() {
        return Err("The battery's Bluetooth address is missing.".into());
    }
    let transport = transport().ok_or_else(|| NO_HELPER.to_string())?;
    let id = d.id.clone();
    // The collector manager has no "problem" hook yet: problems are logged
    // (the original showed them as the device's onboarding status).
    let on_problem: OnProblem = Arc::new(move |p: Option<String>| {
        if let Some(reason) = p {
            tracing::warn!(device = %id, "JBD battery problem: {reason}");
        }
    });
    let c = JbdCollector::new(&d.id, address, transport, Some(on_problem));
    let interval = poll_interval_from_env();
    Ok(util::collector(move |sink| c.run(interval, sink)))
}

pub fn adapter(_host: HostRef) -> Arc<dyn Adapter> {
    let a = Arc::new(JbdAdapter { transport: transport(), health: Arc::new(Mutex::new(None)), scan_seconds: 10, max_probes: 6 });
    a.refresh_health();
    a
}

pub struct JbdAdapter {
    transport: Option<Arc<dyn BmsTransport>>,
    health: Arc<Mutex<Option<(Instant, BmsHealth)>>>,
    scan_seconds: u32,
    max_probes: usize,
}

fn to_onboarding_error(e: &BmsError) -> OnboardingError {
    match e.code {
        BmsCode::Unavailable => OnboardingError::new("not_available", e.message.clone()),
        BmsCode::Timeout => OnboardingError::new("timeout", "Bluetooth did not answer in time. Try again."),
        _ => OnboardingError::new("failed", describe_bms_problem(e)),
    }
}

fn short(address: &str) -> &str {
    &address[address.len().saturating_sub(5)..]
}

impl JbdAdapter {
    /// The wizard asks every connector for its state on each page load: the
    /// helper's health is checked in the background, at most every 5 s.
    fn refresh_health(&self) {
        let Some(t) = self.transport.clone() else { return };
        let fresh = self.health.lock().unwrap().as_ref().map_or(false, |(at, _)| at.elapsed() < Duration::from_secs(5));
        if fresh {
            return;
        }
        let Ok(rt) = tokio::runtime::Handle::try_current() else { return };
        let cache = self.health.clone();
        rt.spawn(async move {
            let h = t.health().await;
            *cache.lock().unwrap() = Some((Instant::now(), h));
        });
    }
}

impl Adapter for JbdAdapter {
    fn id(&self) -> &'static str {
        "jbd"
    }

    fn state(&self) -> ProviderState {
        if self.transport.is_none() {
            return ProviderState { available: false, unavailable_reason: Some(NO_HELPER.into()), connected: false, account_label: None };
        }
        self.refresh_health();
        // Until the first check answers, offer it: connect says why if the helper is missing.
        match self.health.lock().unwrap().as_ref().map(|(_, h)| h.clone()) {
            Some(h) if !h.ok => ProviderState {
                available: false,
                unavailable_reason: Some(h.reason.unwrap_or_else(|| NO_HELPER.into())),
                connected: false,
                account_label: None,
            },
            _ => ProviderState { available: true, unavailable_reason: None, connected: false, account_label: None },
        }
    }

    /// Nothing to sign in to: connecting IS searching. Lists the batteries
    /// advertising nearby, each with a first reading (which also proves it
    /// answers as a JBD battery). Read-only: nothing is written to a battery.
    fn connect<'a>(&'a self, _creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move {
            let t = self.transport.clone().ok_or_else(|| OnboardingError::new("not_available", NO_HELPER))?;
            let nearby = t.scan(Some(self.scan_seconds)).await.map_err(|e| to_onboarding_error(&e))?;
            let added: HashMap<String, Device> = devices
                .into_iter()
                .filter(|d| d.kind == "jbd_bms")
                .filter_map(|d| d.conn_str("address").and_then(normalize_address).map(|a| (a, d.clone())))
                .collect();
            let mut found = vec![];
            for (index, battery) in nearby.iter().enumerate() {
                let Some(address) = normalize_address(&battery.address) else { continue };
                let existing = added.get(&address).cloned();
                // One read each: shows it really is a battery that answers. One already read is not disturbed.
                let mut sample: Option<BmsSample> = None;
                if existing.is_none() && index < self.max_probes {
                    sample = match read_bms_sample(t.as_ref(), &address).await {
                        Ok(s) => Some(s),
                        Err(e) => {
                            tracing::info!(address = short(&address), "A battery was found but its first read failed: {}", e.message);
                            None
                        }
                    };
                }
                let detail: Vec<String> = [
                    Some(format!("…{}", short(&address))),
                    sample.as_ref().map(|s| format!("{:.2} V", s.info.voltage_v)),
                    sample.as_ref().map(|s| format!("{}%", s.info.soc_pct)),
                    battery.rssi.map(|r| format!("signal {r} dBm")),
                ]
                .into_iter()
                .flatten()
                .collect();
                let mut ci = json!({"type": "jbd_ble", "address": address});
                if let Some(n) = &battery.name {
                    ci["name"] = Value::String(n.clone());
                }
                let mut f = Found::new(&address, format!("Battery {}", short(&address)), "jbd_bms", ci);
                f.model = match &sample {
                    Some(s) => Some(format!("{} cells · {} Ah", s.info.cell_count, s.info.nominal_ah)),
                    None => battery.name.clone(),
                };
                f.detail = Some(detail.join(" · "));
                f.online = existing.is_none().then_some(sample.is_some());
                f.existing = existing;
                found.push(f.into_found());
            }
            Ok(AdapterResult { account_label: "Bluetooth".into(), devices: found, warnings: vec![] })
        })
    }

    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>> {
        Box::pin(async move { util::add_from_payload(items) })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use nunsolar_jbd::transport::{BmsFrames, NearbyBms};

    struct Fake;
    impl BmsTransport for Fake {
        fn health(&self) -> BoxFuture<'_, BmsHealth> {
            Box::pin(async { BmsHealth { ok: true, adapter: None, reason: None } })
        }
        fn scan(&self, _s: Option<u32>) -> BoxFuture<'_, Result<Vec<NearbyBms>, BmsError>> {
            Box::pin(async {
                Ok(vec![
                    NearbyBms { address: "aa:bb:cc:dd:ee:01".into(), name: Some("DP04S014L4S100A".into()), rssi: Some(-55) },
                    NearbyBms { address: "AA:BB:CC:DD:EE:02".into(), name: None, rssi: None },
                ])
            })
        }
        fn read<'a>(&'a self, address: &'a str, _r: &'a [u8]) -> BoxFuture<'a, Result<BmsFrames, BmsError>> {
            Box::pin(async move {
                if address.ends_with("02") {
                    return Err(BmsError::new(BmsCode::NotFound, "gone"));
                }
                let hex = "dd030022053300002545271000ec30b8000000000000d0630304010bb3000000258025450000fa2977";
                let bytes = (0..hex.len()).step_by(2).map(|i| u8::from_str_radix(&hex[i..i + 2], 16).unwrap()).collect();
                Ok(BmsFrames::from([(3, bytes)]))
            })
        }
    }

    #[tokio::test]
    async fn lists_nearby_batteries_with_a_first_reading() {
        let a = JbdAdapter { transport: Some(Arc::new(Fake)), health: Arc::new(Mutex::new(None)), scan_seconds: 1, max_probes: 6 };
        let r = a.connect(None, vec![]).await.unwrap();
        assert_eq!(r.account_label, "Bluetooth");
        let f = &r.devices[0];
        assert_eq!(f.name, "Battery EE:01");
        assert_eq!(f.model.as_deref(), Some("4 cells · 100 Ah"));
        assert_eq!(f.detail.as_deref(), Some("…EE:01 · 13.31 V · 99% · signal -55 dBm"));
        assert_eq!(f.online, Some(true));
        let g = &r.devices[1];
        assert_eq!((g.online, g.detail.as_deref()), (Some(false), Some("…EE:02")));
        let (d, extras) = a.add(vec![(f.clone(), "Battery 1".into())]).await.remove(0).unwrap();
        assert_eq!(d.connection_info, json!({"type":"jbd_ble","address":"AA:BB:CC:DD:EE:01","name":"DP04S014L4S100A"}));
        assert!(extras.is_empty());
        let r = a.connect(None, vec![d]).await.unwrap();
        assert!(r.devices[0].already_added);
        assert_eq!(r.devices[0].name, "Battery 1");
    }

    #[test]
    fn a_battery_without_address_cannot_be_collected() {
        let d = Device {
            id: "b".into(),
            name: "B".into(),
            kind: "jbd_bms".into(),
            connection_info: json!({"type":"jbd_ble","address":"nope"}),
            enabled: true,
            last_seen: None,
            metadata: None,
        };
        let host: HostRef = nunsolar_collector_common::MemHost::with_settings(&[]);
        assert_eq!(collector(&d, &host).err().as_deref(), Some("The battery's Bluetooth address is missing."));
    }
}

//! Wiring of the Google Nest connector: collector on the shared Pub/Sub
//! listener, onboarding of the connected account's cameras.

use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{map_error, poll_secs, with_timeout, HostRef, ONBOARDING_TIMEOUT};
use nunsolar_core::{event_type, now_ms, Device};
use nunsolar_nest as nest;
use serde_json::{json, Value};

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

const NOT_CONNECTED: &str =
    "Google Nest is not connected yet. Connect your Google account in Settings → Google Nest, then come back to add its cameras.";

/// The shared client/listener for the current settings; a rotated refresh token is saved back.
pub fn shared(host: &HostRef) -> Option<nest::Shared> {
    let h = host.clone();
    let persist: nest::PersistToken = Arc::new(move |t: String| {
        let mut m = BTreeMap::new();
        m.insert("nest_refresh_token".to_string(), t);
        h.set_settings(m);
    });
    nest::shared(&host.settings(), persist)
}

pub fn collector(d: &Device, host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let not_ready = "Google Nest is not fully set up: camera events need the Google account connected and a Pub/Sub topic (Settings → Google Nest).";
    let s = shared(host).ok_or(not_ready)?;
    let listener = s.listener.ok_or(not_ready)?;
    let sdm_name = util::conn(d, "sdmDeviceName").ok_or("This camera has no Nest device name.")?.to_string();
    let cfg = nest::Config { event_reset: poll_secs(&host.settings(), "nest_event_reset_seconds", 60), ..nest::Config::default() };
    let (id, name, h) = (d.id.clone(), d.name.clone(), host.clone());
    let device_id = id.clone();
    // The SDM push payload names the event; ClipPreview-only payloads log a generic camera event.
    let on_event: nest::OnCameraEvent = Arc::new(move |p: &Value| {
        let Some(events) = p.get("resourceUpdate").and_then(|u| u.get("events")).and_then(Value::as_object) else { return };
        let primary = events.keys().find(|e| nest::metric_for(e).is_some()).or_else(|| events.keys().find(|e| *e == nest::CLIP_PREVIEW_EVENT));
        let Some(primary) = primary else { return };
        let label = nest::label_for(primary).unwrap_or("Camera event");
        h.emit_event(
            event_type::CAMERA_EVENT,
            format!("{label} on {name}"),
            Some(json!({"deviceId": device_id, "eventType": primary, "externalId": events[primary].get("eventId")})),
            now_ms(),
        );
    });
    let source: Arc<dyn nest::EventSource> = Arc::new(listener);
    let sdm: Arc<dyn nest::sdm::DeviceGetter> = s.client;
    Ok(util::collector(move |sink| nest::run(id, sdm_name, cfg, source, sdm, sink, Some(on_event))))
}

pub struct Nest {
    host: HostRef,
}

pub fn adapter(host: HostRef) -> Arc<dyn Adapter> {
    Arc::new(Nest { host })
}

const CAMERA_SDM_TYPES: [&str; 3] = ["sdm.devices.types.CAMERA", "sdm.devices.types.DOORBELL", "sdm.devices.types.DISPLAY"];

fn map_sdm_error(e: &anyhow::Error) -> OnboardingError {
    let m = e.to_string();
    if m.starts_with("SDM request failed (401)") || m.starts_with("SDM request failed (403)") {
        return OnboardingError::new(
            "bad_credentials",
            "Google no longer accepts the saved Nest connection. Connect the Google account again in Settings → Google Nest.",
        );
    }
    if let Some(rest) = m.strip_prefix("SDM request failed") {
        return OnboardingError::new("unreachable", format!("Google's Nest service answered with an error ({}). Try again in a moment.", rest.trim()));
    }
    util::onboarding_error(map_error(e, "Google Nest", &[]))
}

/// Found cameras of an SDM device list (same fields the Cameras page stores).
pub fn cameras(list: &[Value], devices: &[Device]) -> Vec<FoundDevice> {
    list.iter()
        .filter(|d| d.get("type").and_then(Value::as_str).map_or(false, |t| CAMERA_SDM_TYPES.contains(&t)))
        .map(|d| {
            let name = d.get("name").and_then(Value::as_str).unwrap_or("").to_string();
            let kind = d.get("type").and_then(Value::as_str).unwrap_or("");
            let traits = d.get("traits").and_then(Value::as_object).cloned().unwrap_or_default();
            let existing = devices.iter().find(|x| x.kind == "nest_camera" && x.conn_str("sdmDeviceName") == Some(name.as_str())).cloned();
            let display = d
                .get("parentRelations")
                .and_then(|p| p.get(0))
                .and_then(|p| p.get("displayName"))
                .and_then(Value::as_str)
                .filter(|s| !s.is_empty())
                .or_else(|| traits.get("sdm.devices.traits.Info").and_then(|i| i.get("customName")).and_then(Value::as_str).filter(|s| !s.is_empty()))
                .unwrap_or("Nest camera");
            let has_web_rtc = traits
                .get("sdm.devices.traits.CameraLiveStream")
                .and_then(|l| l.get("supportedProtocols"))
                .and_then(Value::as_array)
                .map_or(false, |a| a.iter().any(|p| p == "WEB_RTC"));
            let mut f = Found::new(
                &name,
                display,
                "nest_camera",
                json!({
                    "type": "nest_sdm",
                    "sdmDeviceName": name,
                    "traits": traits.keys().collect::<Vec<_>>(),
                    "hasWebRtc": has_web_rtc,
                    "hasClipPreview": traits.contains_key("sdm.devices.traits.CameraClipPreview"),
                    "hasEventImage": traits.contains_key("sdm.devices.traits.CameraEventImage"),
                }),
            );
            f.model = kind.rsplit('.').next().map(str::to_string);
            f.existing = existing;
            f.into_found()
        })
        .collect()
}

impl Adapter for Nest {
    fn id(&self) -> &'static str {
        "nest"
    }
    fn state(&self) -> ProviderState {
        // No call to Google here: a stale connection shows up at connect.
        ProviderState { available: true, unavailable_reason: None, connected: shared(&self.host).is_some(), account_label: None }
    }
    fn connect<'a>(&'a self, _creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move {
            let s = shared(&self.host).ok_or_else(|| OnboardingError::new("not_configured", NOT_CONNECTED))?;
            let list = with_timeout(ONBOARDING_TIMEOUT, s.client.list_devices()).await.map_err(|e| map_sdm_error(&e))?;
            Ok(AdapterResult { account_label: "Google Nest".into(), devices: cameras(&list, &devices), warnings: vec![] })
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
    fn lists_only_cameras_with_their_capabilities() {
        let list = vec![
            json!({"name":"enterprises/p/devices/d1","type":"sdm.devices.types.DOORBELL","parentRelations":[{"displayName":"Front Door"}],
                "traits":{"sdm.devices.traits.CameraLiveStream":{"supportedProtocols":["WEB_RTC"]},"sdm.devices.traits.CameraClipPreview":{}}}),
            json!({"name":"enterprises/p/devices/t1","type":"sdm.devices.types.THERMOSTAT","traits":{}}),
            json!({"name":"enterprises/p/devices/d2","type":"sdm.devices.types.CAMERA","traits":{"sdm.devices.traits.Info":{"customName":"Garage"},"sdm.devices.traits.CameraEventImage":{}}}),
        ];
        let f = cameras(&list, &[]);
        assert_eq!(f.len(), 2);
        assert_eq!((f[0].name.as_str(), f[0].model.as_deref()), ("Front Door", Some("DOORBELL")));
        let ci = &f[0].payload.connection_info;
        assert_eq!((ci["hasWebRtc"].as_bool(), ci["hasClipPreview"].as_bool(), ci["hasEventImage"].as_bool()), (Some(true), Some(true), Some(false)));
        assert_eq!(f[1].name, "Garage");
        assert_eq!(f[1].payload.connection_info["hasEventImage"], true);
    }

    #[test]
    fn sdm_errors_map() {
        assert_eq!(map_sdm_error(&anyhow::anyhow!("SDM request failed (403): no")).code, "bad_credentials");
        let e = map_sdm_error(&anyhow::anyhow!("SDM request failed (500): boom"));
        assert_eq!((e.code, e.message.as_str()), ("unreachable", "Google's Nest service answered with an error ((500): boom). Try again in a moment."));
    }
}

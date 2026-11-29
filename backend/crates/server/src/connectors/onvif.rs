//! Wiring of the ONVIF (Intelbras) connector: collector, onboarding with network search.

use std::collections::HashMap;
use std::sync::Arc;
use std::time::Duration;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{map_error, poll_secs, HostRef};
use nunsolar_core::{event_type, Device};
use nunsolar_onvif as onvif;
use serde_json::{json, Value};

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

pub fn collector(d: &Device, host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let conn = onvif::conn_of(&d.connection_info).filter(|c| !c.host.is_empty() && !c.username.is_empty() && !c.password.is_empty());
    let Some(conn) = conn else { return Err("The camera address, user or password is missing.".into()) };
    let settings = host.settings();
    let cfg = onvif::Config { event_reset: poll_secs(&settings, "nest_event_reset_seconds", 60), ..onvif::Config::default() };
    let factory: onvif::DeviceFactory = Arc::new(move || Arc::new(onvif::LiveCamera::new(onvif::OnvifClient::new(conn.clone()))) as Arc<dyn onvif::OnvifDevice>);
    let (id, name, h) = (d.id.clone(), d.name.clone(), host.clone());
    let device_id = id.clone();
    let on_event: onvif::CameraEventSink = Arc::new(move |e: onvif::CameraEvent| {
        h.emit_event(
            event_type::CAMERA_EVENT,
            format!("{} on {}", e.label, name),
            Some(json!({"deviceId": device_id, "eventType": e.event_type, "topic": e.metadata.get("topic")})),
            e.timestamp,
        );
    });
    Ok(util::collector(move |sink| onvif::run(id, cfg, factory, sink, Some(on_event))))
}

pub struct Intelbras {
    host: HostRef,
}

pub fn adapter(host: HostRef) -> Arc<dyn Adapter> {
    Arc::new(Intelbras { host })
}

/// What the camera's refusals and our step deadlines look like (see the original rules).
fn map_probe_error(err: &anyhow::Error, host: &str, port: u16, password: &str) -> OnboardingError {
    let msg = format!("{err:#}");
    let low = msg.to_lowercase();
    if low.contains("digest authentication failed") || low.contains("not authorized") || low.contains("notauthorized") || low.contains("unauthorized") {
        return OnboardingError::new(
            "bad_credentials",
            "The camera refused the user or password. For Intelbras Mibo cameras the user is admin and the password is the one set in the Mibo Smart app.",
        )
        .field("password");
    }
    if low.contains("timed out after") || low.contains("network timeout") {
        return OnboardingError::new("timeout", "The camera did not answer in time. Check the address, and that it is on a network this server can reach.");
    }
    let mapped = map_error(err, &format!("the camera at {host}"), &[password]);
    if mapped.code == "failed" {
        return OnboardingError::new(
            "unreachable",
            format!("Nothing at {host}:{port} answered as an ONVIF camera. Check the address and the ONVIF port. ({})", mapped.message),
        )
        .field("host");
    }
    util::onboarding_error(mapped)
}

impl Adapter for Intelbras {
    fn id(&self) -> &'static str {
        "intelbras"
    }
    fn state(&self) -> ProviderState {
        ProviderState { available: true, unavailable_reason: None, connected: false, account_label: None }
    }
    fn scan<'a>(&'a self, devices: Vec<Device>) -> Option<BoxFuture<'a, Result<Vec<Value>, OnboardingError>>> {
        Some(Box::pin(async move {
            let found = tokio::time::timeout(Duration::from_secs(10), onvif::discover(Duration::from_secs(4))).await.unwrap_or_default();
            let known: Vec<String> = devices.iter().filter(|d| d.kind == "intelbras_camera").filter_map(|d| d.conn_str("host").map(str::to_string)).collect();
            Ok(found
                .into_iter()
                .map(|f| {
                    let mut v = json!({"host": f.host, "alreadyAdded": known.contains(&f.host)});
                    if let Some(n) = f.name.or(f.hardware) {
                        v["name"] = json!(n);
                    }
                    v
                })
                .collect())
        }))
    }
    fn connect<'a>(&'a self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        let _ = &self.host;
        Box::pin(async move {
            let c = creds.ok_or_else(|| OnboardingError::new("invalid_input", "Send the camera address and password.").field("host"))?;
            let g = |k: &str| c.get(k).cloned().unwrap_or_default();
            let conn = onvif::OnvifConn {
                host: g("host"),
                port: nunsolar_collector_common::parse_int_prefix(&g("port")).filter(|p| *p > 0 && *p < 65536).map_or(80, |p| p as u16),
                username: Some(g("username")).filter(|u| !u.is_empty()).unwrap_or_else(|| "admin".into()),
                password: g("password"),
            };
            let probe = async {
                tokio::time::timeout(Duration::from_secs(25), onvif::probe(&conn, Duration::from_secs(10)))
                    .await
                    .map_err(|_| anyhow::anyhow!("Camera at {} timed out after 25000 ms", conn.host))?
            };
            let info = probe.await.map_err(|e| map_probe_error(&e, &conn.host, conn.port, &conn.password))?;
            let existing = devices.into_iter().find(|d| d.kind == "intelbras_camera" && d.conn_str("host") == Some(conn.host.as_str()));
            let label = [info.manufacturer.as_str(), info.model.as_str()].iter().filter(|s| !s.is_empty()).cloned().collect::<Vec<_>>().join(" ");
            let detail = [conn.host.clone(), if info.serial.is_empty() { String::new() } else { format!("serial {}", info.serial) }]
                .into_iter()
                .filter(|s| !s.is_empty())
                .collect::<Vec<_>>()
                .join(" · ");
            let mut f = Found::new(
                &conn.host,
                if label.trim().is_empty() { format!("Camera {}", conn.host) } else { label.trim().to_string() },
                "intelbras_camera",
                // The same shape the Cameras page and the manual form store.
                json!({
                    "type": "onvif", "host": conn.host, "port": conn.port, "username": conn.username, "password": conn.password, "profile": "sub",
                    "manufacturer": info.manufacturer, "model": info.model, "serial": info.serial, "firmware": info.firmware,
                }),
            );
            f.model = Some(info.model.clone()).filter(|m| !m.is_empty());
            f.detail = Some(detail);
            f.online = Some(true);
            f.existing = existing;
            Ok(AdapterResult { account_label: conn.host.clone(), devices: vec![f.into_found()], warnings: vec![] })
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
    fn probe_errors_map_to_actionable_codes() {
        let e = anyhow::anyhow!("ONVIF GetCapabilities: Sender not Authorized (ter:NotAuthorized)");
        assert_eq!(map_probe_error(&e, "h", 80, "pw").code, "bad_credentials");
        let e = anyhow::anyhow!("GetStreamUri timed out after 10000 ms");
        assert_eq!(map_probe_error(&e, "h", 80, "pw").code, "timeout");
        let e = anyhow::anyhow!("ONVIF GetCapabilities HTTP 404");
        let m = map_probe_error(&e, "h", 80, "pw");
        assert_eq!((m.code, m.field.as_deref()), ("unreachable", Some("host")));
        assert!(m.message.starts_with("Nothing at h:80 answered as an ONVIF camera."));
    }
}

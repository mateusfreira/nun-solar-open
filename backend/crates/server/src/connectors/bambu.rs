//! Wiring of the Bambu Lab connector: collector (LAN MQTT), commands on its
//! live connection, onboarding with a one-shot probe.

use std::collections::HashMap;
use std::sync::Arc;
use std::time::Duration;

use futures_util::future::BoxFuture;
use nunsolar_bambu::{commands_to_bambu, config_of, probe_printer, send_command, ProbeError, ProbeFailure, SendError};
use nunsolar_collector_common::HostRef;
use nunsolar_core::Device;
use serde_json::{json, Value};

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

pub fn collector(d: &Device, host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let cfg = config_of(d)?;
    let (id, host) = (d.id.clone(), host.clone());
    Ok(util::collector(move |sink| nunsolar_bambu::run(id, cfg, host, sink)))
}

pub async fn command(_host: &HostRef, device: &Device, commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
    let cmd = commands_to_bambu(commands).ok_or((400, "Printer supports pause, resume, stop (value true) and light (true/false)".to_string()))?;
    match send_command(&device.id, cmd).await {
        Ok(()) => Ok(json!({"success": true, "deviceId": device.id, "command": cmd.as_str()})),
        Err(SendError::NotRunning) => Err((400, "Printer connection not running — check host, serial and access code".into())),
        Err(SendError::Failed(e)) => {
            tracing::error!(device = %device.id, "Printer command failed: {e:#}");
            Err((502, format!("Command failed: {e}")))
        }
    }
}

/// Bambu Lab printer on the local network (its own MQTT broker, LAN access
/// code). Verified with one short connection that waits for a status report,
/// so a wrong address, code or serial number is told apart before saving.
pub struct BambuAdapter;

pub fn adapter(_host: HostRef) -> Arc<dyn Adapter> {
    Arc::new(BambuAdapter)
}

fn probe_error(e: ProbeError, host: &str) -> OnboardingError {
    match e.reason {
        ProbeFailure::BadAccessCode => OnboardingError::new(
            "bad_credentials",
            "The printer refused the LAN access code. Read it again on the printer screen: Settings → Network.",
        )
        .field("accessCode"),
        ProbeFailure::NoReport => OnboardingError::new(
            "invalid_input",
            "The printer accepted the access code but sent no status for that serial number. Check the serial: Settings → Device on the printer.",
        )
        .field("serial"),
        ProbeFailure::Timeout => OnboardingError::new(
            "timeout",
            format!("Nothing answered at {host} in time. Check the address, and that the printer is on and on a network this server can reach."),
        )
        .field("host"),
        ProbeFailure::Unreachable => OnboardingError::new(
            "unreachable",
            format!("Could not connect to a printer at {host}. Check the address, and that the printer is on a network this server can reach."),
        )
        .field("host"),
    }
}

impl Adapter for BambuAdapter {
    fn id(&self) -> &'static str {
        "bambu"
    }
    fn state(&self) -> ProviderState {
        ProviderState { available: true, unavailable_reason: None, connected: false, account_label: None }
    }
    fn connect<'a>(&'a self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move {
            let c = creds.ok_or_else(|| OnboardingError::new("invalid_input", "Send the printer address, serial number and LAN access code.").field("host"))?;
            let g = |k: &str| c.get(k).cloned().unwrap_or_default();
            let (host, serial, code) = (g("host"), g("serial").to_uppercase(), g("accessCode").trim().to_string());
            if let Err(e) = probe_printer(&host, &serial, &code, Duration::from_secs(10)).await {
                return Err(probe_error(e, &host));
            }
            let existing = devices.into_iter().find(|d| d.kind == "bambu_printer" && d.conn_str("serial").map(str::to_uppercase) == Some(serial.clone()));
            let mut f = Found::new(
                &serial,
                "Bambu Lab printer",
                "bambu_printer",
                json!({"type": "bambu_lan", "host": host, "serial": serial, "accessCode": code}),
            );
            f.detail = Some(format!("{host} · {serial}"));
            f.online = Some(true);
            f.existing = existing;
            Ok(AdapterResult { account_label: host, devices: vec![f.into_found()], warnings: vec![] })
        })
    }
    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>> {
        Box::pin(async move { util::add_from_payload(items) })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn dev() -> Device {
        Device { id: "p1".into(), name: "P".into(), kind: "bambu_printer".into(), connection_info: json!({}), enabled: true, last_seen: None, metadata: None }
    }

    #[tokio::test]
    async fn command_answers() {
        let h: HostRef = nunsolar_collector_common::MemHost::with_settings(&[]);
        let e = command(&h, &dev(), &[("stop".into(), json!(false))]).await.unwrap_err();
        assert_eq!(e, (400, "Printer supports pause, resume, stop (value true) and light (true/false)".into()));
        let e = command(&h, &dev(), &[("pause".into(), json!(true))]).await.unwrap_err();
        assert_eq!(e, (400, "Printer connection not running — check host, serial and access code".into()));
    }

    #[test]
    fn probe_failures_map_to_fields() {
        let e = probe_error(ProbeError { reason: ProbeFailure::BadAccessCode, message: String::new() }, "h");
        assert_eq!((e.code, e.field.as_deref()), ("bad_credentials", Some("accessCode")));
        let e = probe_error(ProbeError { reason: ProbeFailure::NoReport, message: String::new() }, "h");
        assert_eq!((e.code, e.field.as_deref()), ("invalid_input", Some("serial")));
        let e = probe_error(ProbeError { reason: ProbeFailure::Timeout, message: String::new() }, "1.2.3.4");
        assert!(e.message.starts_with("Nothing answered at 1.2.3.4"));
    }

    #[tokio::test]
    async fn needs_credentials() {
        assert_eq!(BambuAdapter.connect(None, vec![]).await.err().map(|e| e.code), Some("invalid_input"));
    }
}

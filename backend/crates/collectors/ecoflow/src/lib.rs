//! EcoFlow connector (DELTA 2): signed IoT Open REST API, MQTT real-time data,
//! the dashboard's allow-listed settings, rule `ecoflow_set_quota` actions,
//! and onboarding by developer keys.

pub mod collector;
pub mod commands;
pub mod metrics;
pub mod onboarding;
pub mod rest;
pub mod sign;

use nunsolar_collector_common::{Device, Host};
use serde_json::Value;

pub use collector::{config, run, saved_keys, Config};
pub use commands::{controls_from_quota, normalize, parse_quick_command, EcoFlowCommand, EcoFlowControls};
pub use rest::RestClient;

pub const NOT_CONFIGURED: &str = "EcoFlow API not configured — set ecoflow_access_key / ecoflow_secret_key";

/// Rule actions store the NunSolar device id, the API wants the serial number:
/// resolve it (raw serials pass through) and normalize legacy command shapes.
pub fn resolve_serial(host: &dyn Host, device_id_or_sn: &str) -> String {
    host.device(device_id_or_sn)
        .and_then(|d| d.connection_info.get("serialNumber").and_then(Value::as_str).map(str::to_string))
        .unwrap_or_else(|| device_id_or_sn.to_string())
}

/// Sends a (normalized) command to a device given by NunSolar id or serial.
pub async fn set_quota(host: &dyn Host, device_id_or_sn: &str, cmd: &EcoFlowCommand) -> anyhow::Result<()> {
    let keys = saved_keys(&host.settings()).ok_or_else(|| anyhow::anyhow!(NOT_CONFIGURED))?;
    let sn = resolve_serial(host, device_id_or_sn);
    let normalized = normalize(cmd);
    if sn != device_id_or_sn || normalized.operate_type != cmd.operate_type || normalized.module_type != cmd.module_type {
        tracing::info!(device = device_id_or_sn, %sn, from = %format!("{}/{}", cmd.module_type, cmd.operate_type),
            to = %format!("{}/{}", normalized.module_type, normalized.operate_type), "EcoFlow action resolved/normalized");
    }
    RestClient::new(keys).set_quota(&sn, &normalized).await
}

/// Current settings of a DELTA 2 (a fresh `quota/all`), for the dashboard's controls.
pub async fn controls_snapshot(host: &dyn Host, device: &Device) -> anyhow::Result<EcoFlowControls> {
    let keys = saved_keys(&host.settings()).ok_or_else(|| anyhow::anyhow!(NOT_CONFIGURED))?;
    let sn = device.connection_info.get("serialNumber").and_then(Value::as_str).unwrap_or(&device.id).to_string();
    let props = RestClient::new(keys).get_device_properties(&sn).await?;
    Ok(controls_from_quota(&props))
}

#[cfg(test)]
mod tests {
    use super::*;
    use nunsolar_collector_common::MemHost;
    use serde_json::json;

    #[test]
    fn resolves_device_id_to_serial_and_passes_raw_serials() {
        let h = MemHost::with_settings(&[]);
        h.devices.lock().unwrap().push(Device {
            id: "uuid-1".into(),
            name: "Delta".into(),
            kind: "ecoflow_delta".into(),
            connection_info: json!({"type":"ecoflow_api","serialNumber":"R331ZAB5SG3F1685"}),
            enabled: true,
            last_seen: None,
            metadata: None,
        });
        assert_eq!(resolve_serial(&*h, "uuid-1"), "R331ZAB5SG3F1685");
        assert_eq!(resolve_serial(&*h, "R331XXXX"), "R331XXXX");
    }

    #[tokio::test]
    async fn set_quota_without_keys_is_not_configured() {
        let h = MemHost::with_settings(&[]);
        let e = set_quota(&*h, "x", &EcoFlowCommand::new(5, "mpptCar", json!({"enabled": 1}))).await.unwrap_err();
        assert_eq!(e.to_string(), NOT_CONFIGURED);
    }
}

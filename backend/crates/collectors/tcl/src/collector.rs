//! Polls one TCL air conditioner's shadow and emits ac_* metrics. One shared
//! client serves every AC on the account.

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::Duration;

use nunsolar_collector_common::{now_ms, poll_secs, send, Device, Sink};
use serde_json::Value;

use crate::client::{saved_account, shared_client, TclClient};
use crate::mappings::shadow_to_readings;

pub struct Config {
    pub device_id: String,
    pub tcl_device_id: String,
    pub client: Arc<TclClient>,
    pub poll: Duration,
}

pub fn config(device: &Device, settings: &BTreeMap<String, String>) -> Result<Config, String> {
    let Some((user, pass)) = saved_account(settings) else {
        return Err("TCL Home is not signed in, so this air conditioner cannot be read. Connect TCL first.".into());
    };
    let tcl_device_id = device.connection_info.get("deviceId").and_then(Value::as_str).unwrap_or("").to_string();
    if tcl_device_id.is_empty() {
        return Err("This air conditioner has no TCL device id.".into());
    }
    Ok(Config { device_id: device.id.clone(), tcl_device_id, client: shared_client(&user, &pass), poll: poll_secs(settings, "tcl_poll_interval", 60) })
}

/// Runs until aborted (or the sink closes). Poll failures are logged and retried next tick.
pub async fn run(cfg: Config, sink: Sink) -> anyhow::Result<()> {
    tracing::info!(device = %cfg.device_id, tcl = %cfg.tcl_device_id, "TCL collector starting");
    let mut tick = tokio::time::interval(cfg.poll);
    let mut errors = 0u32;
    loop {
        tick.tick().await;
        if sink.is_closed() {
            return Ok(());
        }
        match cfg.client.get_state(&cfg.tcl_device_id).await {
            Ok(state) => {
                errors = 0;
                send(&sink, &cfg.device_id, now_ms(), shadow_to_readings(&state))?;
            }
            Err(e) => {
                errors += 1;
                if errors <= 2 {
                    tracing::warn!(device = %cfg.device_id, "TCL poll failed: {e:#}");
                } else {
                    tracing::error!(device = %cfg.device_id, "TCL poll failed: {e:#}");
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn config_needs_sign_in_and_device_id() {
        let dev = |ci: Value| Device { id: "a".into(), name: "AC".into(), kind: "tcl_ac".into(), connection_info: ci, enabled: true, last_seen: None, metadata: None };
        let mut s = BTreeMap::new();
        assert!(config(&dev(json!({"deviceId":"X"})), &s).err().unwrap().contains("Connect TCL first"));
        s.insert("tcl_username".to_string(), "u".to_string());
        s.insert("tcl_password".to_string(), "p".to_string());
        assert_eq!(config(&dev(json!({})), &s).err().unwrap(), "This air conditioner has no TCL device id.");
        let c = config(&dev(json!({"type":"tcl_cloud","deviceId":"X"})), &s).unwrap();
        assert_eq!((c.tcl_device_id.as_str(), c.poll), ("X", Duration::from_secs(60)));
    }
}

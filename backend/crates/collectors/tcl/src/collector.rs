//! Polls one TCL air conditioner's shadow and emits ac_* metrics. One shared
//! client serves every AC on the account.
//!
//! It also emits `ac_online` (1/0): whether the unit is connected to the TCL
//! cloud. While it is not, the shadow still holds the unit's last values, so
//! they are NOT emitted again: the climate metrics go stale, which is what a
//! "no data for N minutes" rule and the device status rely on.

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::Duration;

use nunsolar_collector_common::{now_ms, poll_secs, send, Device, Sink};
use nunsolar_core::Reading;
use serde_json::{Map, Value};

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

/// What an offline AC reports: only that it is offline.
pub fn offline_readings() -> Vec<Reading> {
    vec![Reading::new("ac_online", 0.0, None)]
}

/// What a reachable AC reports: its climate values, plus `ac_online` 1 when the
/// cloud said so (`online` = None: the cloud did not say, report as before).
pub fn state_readings(online: Option<bool>, state: &Map<String, Value>) -> Vec<Reading> {
    let mut readings = shadow_to_readings(state);
    if online == Some(true) {
        readings.push(Reading::new("ac_online", 1.0, None));
    }
    readings
}

/// Runs until aborted (or the sink closes). Poll failures are logged and retried next tick.
pub async fn run(cfg: Config, sink: Sink) -> anyhow::Result<()> {
    tracing::info!(device = %cfg.device_id, tcl = %cfg.tcl_device_id, "TCL collector starting");
    let mut tick = tokio::time::interval(cfg.poll);
    let mut errors = 0u32;
    let mut last_online: Option<bool> = None;
    loop {
        tick.tick().await;
        if sink.is_closed() {
            return Ok(());
        }
        let online = cfg.client.is_online(&cfg.tcl_device_id).await;
        if online.is_some() && online != last_online {
            if online == Some(false) {
                tracing::warn!(device = %cfg.device_id, "TCL AC is offline in the TCL cloud: its readings stop until it reconnects");
            } else if last_online == Some(false) {
                tracing::info!(device = %cfg.device_id, "TCL AC is online again");
            }
            last_online = online;
        }
        if online == Some(false) {
            errors = 0;
            send(&sink, &cfg.device_id, now_ms(), offline_readings())?;
            continue;
        }
        match cfg.client.get_state(&cfg.tcl_device_id).await {
            Ok(state) => {
                errors = 0;
                send(&sink, &cfg.device_id, now_ms(), state_readings(online, &state))?;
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

    fn metrics(readings: Vec<Reading>) -> Vec<(String, f64)> {
        readings.into_iter().map(|r| (r.metric_name, r.value)).collect()
    }

    #[test]
    fn an_offline_ac_reports_only_that_it_is_offline() {
        assert_eq!(metrics(offline_readings()), vec![("ac_online".to_string(), 0.0)]);
    }

    #[test]
    fn a_reachable_ac_reports_its_values_and_ac_online_only_when_the_cloud_said_so() {
        let shadow = json!({"powerSwitch":0,"targetTemperature":26,"currentTemperature":26,"workMode":1});
        let state = shadow.as_object().unwrap();
        let climate = vec![("ac_power".to_string(), 0.0), ("ac_set_temp".to_string(), 26.0), ("ac_room_temp".to_string(), 26.0), ("ac_mode".to_string(), 1.0)];
        let mut online = climate.clone();
        online.push(("ac_online".to_string(), 1.0));
        assert_eq!(metrics(state_readings(Some(true), state)), online);
        assert_eq!(metrics(state_readings(None, state)), climate);
    }
}

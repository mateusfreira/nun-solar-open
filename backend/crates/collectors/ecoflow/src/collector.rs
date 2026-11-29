//! EcoFlow collector: real-time data over the EcoFlow MQTT broker, with REST
//! `quota/all` polling as the fallback whenever MQTT is down or quiet.

use std::sync::atomic::{AtomicBool, AtomicI64, Ordering};
use std::sync::Arc;
use std::time::Duration;

use nunsolar_collector_common::{mqtt, now_ms, poll_secs, send, tls, Device, Sink};
use serde_json::Value;

use crate::metrics::{flatten_numeric, map_readings, readings_from_mqtt};
use crate::rest::{Keys, RestClient, DEFAULT_HOST};

#[derive(Debug, Clone, PartialEq)]
pub struct Config {
    pub device_id: String,
    pub serial: String,
    pub keys: Keys,
    pub poll: Duration,
}

/// The saved API keys (settings ecoflow_access_key / ecoflow_secret_key / ecoflow_host).
pub fn saved_keys(settings: &std::collections::BTreeMap<String, String>) -> Option<Keys> {
    let get = |k: &str| settings.get(k).filter(|v| !v.is_empty()).cloned();
    let access_key = get("ecoflow_access_key")?;
    let secret_key = get("ecoflow_secret_key")?;
    Some(Keys { access_key, secret_key, host: get("ecoflow_host").unwrap_or_else(|| DEFAULT_HOST.into()) })
}

/// What reading this device needs, or why it cannot be read.
pub fn config(device: &Device, settings: &std::collections::BTreeMap<String, String>) -> Result<Config, String> {
    let Some(keys) = saved_keys(settings) else {
        return Err("The EcoFlow API keys are not configured, so this power station cannot be read. Connect EcoFlow first.".into());
    };
    let serial = device.connection_info.get("serialNumber").and_then(Value::as_str).unwrap_or("").to_string();
    if serial.is_empty() {
        return Err("This power station has no EcoFlow serial number.".into());
    }
    Ok(Config { device_id: device.id.clone(), serial, keys, poll: poll_secs(settings, "ecoflow_poll_interval", 10) })
}

struct MqttState {
    connected: AtomicBool,
    last_message: AtomicI64,
}

async fn mqtt_session(cfg: &Config, rest: &RestClient, sink: &Sink, state: &MqttState) -> anyhow::Result<()> {
    let creds = rest.mqtt_credentials().await?;
    let stream = tls::connect(&creds.url, creds.port, true, Duration::from_secs(15)).await?;
    let opts = mqtt::Options::new(format!("nunsolar_{}_{}", cfg.serial, now_ms()))
        .credentials(creds.certificate_account.clone(), creds.certificate_password.clone());
    let (client, mut rx) = mqtt::Client::connect(stream, &opts, Duration::from_secs(15)).await?;
    let topic = format!("/open/{}/{}/quota", creds.certificate_account, cfg.serial);
    client.subscribe(&topic, 1)?;
    tracing::info!(%topic, serial = %cfg.serial, "connected to EcoFlow MQTT");
    state.connected.store(true, Ordering::SeqCst);
    while let Some(msg) = rx.recv().await {
        let readings = readings_from_mqtt(&msg.payload);
        if !readings.is_empty() {
            state.last_message.store(now_ms(), Ordering::SeqCst);
            send(sink, &cfg.device_id, now_ms(), readings)?;
        }
    }
    state.connected.store(false, Ordering::SeqCst);
    anyhow::bail!("EcoFlow MQTT connection closed")
}

/// Runs until aborted (or the sink closes).
pub async fn run(cfg: Config, sink: Sink) -> anyhow::Result<()> {
    let rest = Arc::new(RestClient::new(cfg.keys.clone()));
    let state = Arc::new(MqttState { connected: AtomicBool::new(false), last_message: AtomicI64::new(0) });
    tracing::info!(device = %cfg.device_id, serial = %cfg.serial, "EcoFlow collector starting");

    let mqtt_task = {
        let (cfg, rest, sink, state) = (cfg.clone(), rest.clone(), sink.clone(), state.clone());
        tokio::spawn(async move {
            loop {
                if let Err(e) = mqtt_session(&cfg, &rest, &sink, &state).await {
                    state.connected.store(false, Ordering::SeqCst);
                    if sink.is_closed() {
                        return;
                    }
                    tracing::warn!(device = %cfg.device_id, "EcoFlow MQTT: {e:#}; REST polling continues");
                }
                tokio::time::sleep(Duration::from_secs(5)).await;
            }
        })
    };
    struct AbortOnDrop(tokio::task::JoinHandle<()>);
    impl Drop for AbortOnDrop {
        fn drop(&mut self) {
            self.0.abort();
        }
    }
    let _guard = AbortOnDrop(mqtt_task);

    let mut tick = tokio::time::interval(cfg.poll);
    loop {
        tick.tick().await;
        if sink.is_closed() {
            return Ok(());
        }
        // MQTT is live and recent: no REST call needed.
        if state.connected.load(Ordering::SeqCst) && now_ms() - state.last_message.load(Ordering::SeqCst) < 60_000 {
            continue;
        }
        match rest.get_device_properties(&cfg.serial).await {
            Ok(props) => {
                let mut flat = vec![];
                flatten_numeric(&props, "", &mut flat);
                send(&sink, &cfg.device_id, now_ms(), map_readings(&flat))?;
            }
            Err(e) => tracing::error!(device = %cfg.device_id, "EcoFlow REST poll failed: {e:#}"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;
    use std::collections::BTreeMap;

    fn dev(ci: Value) -> Device {
        Device { id: "d1".into(), name: "Delta".into(), kind: "ecoflow_delta".into(), connection_info: ci, enabled: true, last_seen: None, metadata: None }
    }

    #[test]
    fn config_needs_keys_and_serial() {
        let mut s = BTreeMap::new();
        assert!(config(&dev(json!({"serialNumber":"R331"})), &s).unwrap_err().contains("Connect EcoFlow first"));
        s.insert("ecoflow_access_key".to_string(), "ak".to_string());
        s.insert("ecoflow_secret_key".to_string(), "sk".to_string());
        assert!(config(&dev(json!({})), &s).is_err());
        let c = config(&dev(json!({"type":"ecoflow_api","serialNumber":"R331"})), &s).unwrap();
        assert_eq!((c.serial.as_str(), c.keys.host.as_str(), c.poll), ("R331", DEFAULT_HOST, Duration::from_secs(10)));
        s.insert("ecoflow_poll_interval".to_string(), "30".to_string());
        s.insert("ecoflow_host".to_string(), "https://api-a.ecoflow.com".to_string());
        let c = config(&dev(json!({"serialNumber":"R331"})), &s).unwrap();
        assert_eq!((c.keys.host.as_str(), c.poll), ("https://api-a.ecoflow.com", Duration::from_secs(30)));
    }
}

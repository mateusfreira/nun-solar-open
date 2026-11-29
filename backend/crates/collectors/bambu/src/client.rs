//! The live connection to one printer's local MQTT broker and the collector
//! loop around it. One connection per device is registered so commands reuse
//! it (the original kept them in `__nunsolarBambuClients`).

use std::collections::HashMap;
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Arc, LazyLock, Mutex};
use std::time::Duration;

use nunsolar_collector_common::{mqtt, now_ms, send, tls, Device, HostRef, Sink};
use serde_json::{json, Value};

use crate::collector::{CollectorCore, CoreOptions};
use crate::mappings::{command_payload, merge_report, pushall_payload, BambuCommand};

const PUSHALL_EVERY: Duration = Duration::from_secs(5 * 60);
const RECONNECT_EVERY: Duration = Duration::from_secs(5);
const CONNECT_TIMEOUT: Duration = Duration::from_secs(10);

#[derive(Debug, Clone, PartialEq)]
pub struct BambuConfig {
    pub host: String,
    pub serial: String,
    pub access_code: String,
    pub port: u16,
}

/// `connectionInfo` `{type:'bambu_lan', host, serial, accessCode, port?}`, or why it cannot be read.
pub fn config_of(d: &Device) -> Result<BambuConfig, String> {
    let c = &d.connection_info;
    let s = |k: &str| c.get(k).and_then(Value::as_str).map(str::trim).filter(|v| !v.is_empty()).map(str::to_string);
    match (d.connection_type(), s("host"), s("serial"), s("accessCode")) {
        ("bambu_lan", Some(host), Some(serial), Some(access_code)) => Ok(BambuConfig {
            host,
            serial,
            access_code,
            port: c.get("port").and_then(Value::as_u64).map(|p| p as u16).unwrap_or(8883),
        }),
        _ => Err("The printer address, serial number or LAN access code is missing.".into()),
    }
}

struct Live {
    serial: String,
    client: Mutex<Option<mqtt::Client>>,
    seq: AtomicU32,
}

impl Live {
    fn next_seq(&self) -> u32 {
        self.seq.fetch_add(1, Ordering::Relaxed)
    }
    fn publish(&self, body: &Value) -> anyhow::Result<mqtt::Client> {
        let client = self.client.lock().unwrap().clone().filter(|c| !c.is_closed());
        let client = client.ok_or_else(|| anyhow::anyhow!("Printer not connected"))?;
        client.publish(&format!("device/{}/request", self.serial), body.to_string().as_bytes(), 0)?;
        Ok(client)
    }
}

static LIVE: LazyLock<Mutex<HashMap<String, Arc<Live>>>> = LazyLock::new(|| Mutex::new(HashMap::new()));

/// Removes the registration when the collector ends (only if still its own).
struct Registration {
    device_id: String,
    live: Arc<Live>,
}

impl Drop for Registration {
    fn drop(&mut self) {
        let mut m = LIVE.lock().unwrap();
        if m.get(&self.device_id).map_or(false, |l| Arc::ptr_eq(l, &self.live)) {
            m.remove(&self.device_id);
        }
    }
}

#[derive(Debug)]
pub enum SendError {
    /// No collector (so no connection) for this device.
    NotRunning,
    Failed(anyhow::Error),
}

/// Sends a command on the device's live connection, then asks for a fresh
/// report so the UI sees the new state quickly.
pub async fn send_command(device_id: &str, cmd: BambuCommand) -> Result<(), SendError> {
    let live = LIVE.lock().unwrap().get(device_id).cloned().ok_or(SendError::NotRunning)?;
    let client = live.publish(&command_payload(cmd, live.next_seq())).map_err(SendError::Failed)?;
    let topic = format!("device/{}/request", live.serial);
    let seq = live.next_seq();
    tokio::spawn(async move {
        tokio::time::sleep(Duration::from_millis(1500)).await;
        let _ = client.publish(&topic, pushall_payload(seq).to_string().as_bytes(), 0);
    });
    Ok(())
}

async fn connect(cfg: &BambuConfig) -> anyhow::Result<(mqtt::Client, tokio::sync::mpsc::UnboundedReceiver<mqtt::Message>)> {
    let stream = tls::connect(&cfg.host, cfg.port, false, CONNECT_TIMEOUT).await?;
    let opts = mqtt::Options::new(format!("nunsolar_{}_{}", cfg.serial, now_ms())).credentials("bblp", cfg.access_code.clone());
    mqtt::Client::connect(stream, &opts, CONNECT_TIMEOUT).await
}

fn emit_job(host: &HostRef, device_id: &str, job: &crate::jobs::PrintJob) {
    tracing::info!(device = %device_id, job = %job.name, result = job.result, "Print job ended");
    let mut meta = json!({"deviceId": device_id});
    if let (Some(m), Ok(Value::Object(j))) = (meta.as_object_mut(), serde_json::to_value(job)) {
        m.extend(j);
    }
    host.emit_event(nunsolar_core::event_type::PRINT_JOB, format!("Print {}: {}", job.result, job.name), Some(meta), job.ended_at);
}

/// The collector: keeps a connection (reconnecting every 5 s), merges the
/// reports, publishes readings, records print jobs. Runs until aborted.
pub async fn run(device_id: String, cfg: BambuConfig, host: HostRef, sink: Sink) -> anyhow::Result<()> {
    let live = Arc::new(Live { serial: cfg.serial.clone(), client: Mutex::new(None), seq: AtomicU32::new(1) });
    LIVE.lock().unwrap().insert(device_id.clone(), live.clone());
    let _reg = Registration { device_id: device_id.clone(), live: live.clone() };

    let opts = CoreOptions::default();
    let mut core = CollectorCore::new(opts);
    let mut state = json!({});
    let mut down_since: Option<i64> = Some(now_ms());
    let watchdog = Duration::from_millis(opts.watchdog_ms as u64);

    loop {
        match connect(&cfg).await {
            Ok((client, mut rx)) => {
                tracing::info!(host = %cfg.host, serial = %cfg.serial, "Bambu printer MQTT connected");
                down_since = None;
                client.subscribe(&format!("device/{}/report", cfg.serial), 0)?;
                *live.client.lock().unwrap() = Some(client.clone());
                let _ = live.publish(&pushall_payload(live.next_seq()));
                let mut pushall = tokio::time::interval(PUSHALL_EVERY);
                pushall.tick().await;
                loop {
                    let flush_in = core.flush_at.map(|at| Duration::from_millis((at - now_ms()).max(0) as u64));
                    tokio::select! {
                        m = rx.recv() => {
                            let Some(m) = m else { break };
                            match serde_json::from_slice::<Value>(&m.payload) {
                                Ok(v) => {
                                    state = merge_report(&state, &v);
                                    let now = now_ms();
                                    let out = core.handle_state(&state, now);
                                    if let Some(job) = &out.job {
                                        emit_job(&host, &device_id, job);
                                    }
                                    if let Some(rs) = out.publish {
                                        send(&sink, &device_id, now, rs)?;
                                    }
                                }
                                Err(e) => tracing::warn!(serial = %cfg.serial, "Bambu report not parseable: {e}"),
                            }
                        }
                        _ = async { tokio::time::sleep(flush_in.unwrap_or_default()).await }, if flush_in.is_some() => {
                            let now = now_ms();
                            if let Some(rs) = core.flush(now) {
                                send(&sink, &device_id, now, rs)?;
                            }
                        }
                        _ = pushall.tick() => {
                            let _ = live.publish(&pushall_payload(live.next_seq()));
                        }
                    }
                }
                tracing::warn!(host = %cfg.host, "Bambu MQTT connection closed");
                *live.client.lock().unwrap() = None;
                down_since.get_or_insert(now_ms());
            }
            Err(e) => {
                tracing::warn!(host = %cfg.host, "Bambu MQTT error: {e:#}");
            }
        }
        // Down: check the watchdog while waiting to reconnect.
        let until = tokio::time::Instant::now() + RECONNECT_EVERY;
        loop {
            let now = now_ms();
            if let Some(rs) = core.check_connection(down_since, now) {
                tracing::warn!(device = %device_id, "Bambu printer offline");
                send(&sink, &device_id, now, rs)?;
            }
            let left = until.saturating_duration_since(tokio::time::Instant::now());
            if left.is_zero() {
                break;
            }
            tokio::time::sleep(left.min(watchdog)).await;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn dev(ci: Value) -> Device {
        Device { id: "p1".into(), name: "Printer".into(), kind: "bambu_printer".into(), connection_info: ci, enabled: true, last_seen: None, metadata: None }
    }

    #[test]
    fn config_from_connection_info() {
        let c = config_of(&dev(json!({"type":"bambu_lan","host":"192.168.1.60","serial":"01P","accessCode":"abc"}))).unwrap();
        assert_eq!(c, BambuConfig { host: "192.168.1.60".into(), serial: "01P".into(), access_code: "abc".into(), port: 8883 });
        assert!(config_of(&dev(json!({"type":"bambu_lan","host":"h","serial":"s"}))).is_err());
        assert!(config_of(&dev(json!({"type":"other","host":"h","serial":"s","accessCode":"a"}))).is_err());
    }

    #[tokio::test]
    async fn commands_need_a_running_collector() {
        assert!(matches!(send_command("nope", BambuCommand::Pause).await, Err(SendError::NotRunning)));
        let live = Arc::new(Live { serial: "S".into(), client: Mutex::new(None), seq: AtomicU32::new(1) });
        LIVE.lock().unwrap().insert("p-test".into(), live.clone());
        let reg = Registration { device_id: "p-test".into(), live };
        match send_command("p-test", BambuCommand::Pause).await {
            Err(SendError::Failed(e)) => assert_eq!(e.to_string(), "Printer not connected"),
            other => panic!("{other:?}"),
        }
        drop(reg);
        assert!(LIVE.lock().unwrap().get("p-test").is_none());
    }

    #[test]
    fn job_event_shape() {
        let h = nunsolar_collector_common::MemHost::with_settings(&[]);
        let host: HostRef = h.clone();
        let job = crate::jobs::PrintJob {
            name: "benchy".into(),
            gcode_file: None,
            task_id: Some("7".into()),
            started_at: 1,
            ended_at: 2,
            result: "finished",
            total_layers: None,
        };
        emit_job(&host, "p1", &job);
        let ev = h.events.lock().unwrap();
        assert_eq!(ev[0].0, "print_job");
        assert_eq!(ev[0].1, "Print finished: benchy");
        assert_eq!(ev[0].2, Some(json!({"deviceId":"p1","name":"benchy","taskId":"7","startedAt":1,"endedAt":2,"result":"finished"})));
    }
}

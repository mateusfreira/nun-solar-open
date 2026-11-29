//! SRNE MPPT charge controller through the SRNE cloud (the WiFi dongle
//! uploads its Modbus telemetry there; the controller has no usable local
//! Modbus path). Collector, dashboard commands (load on/off, restart, safe
//! parameter changes), controls snapshot and onboarding check.

pub mod client;
pub mod crypto;
pub mod health;
pub mod registers;
pub mod settings;

use std::collections::HashMap;
use std::sync::{Arc, LazyLock, Mutex};
use std::time::Duration;

use nunsolar_collector_common::{map_error, now_ms, poll_secs, r, send, ConnError, HostRef, Sink};
use serde_json::{json, Value};

pub use client::{SrneCloudClient, SrneConfig};
use settings::{key_index, SrneSettingsTarget};

/// Credentials from a device's connectionInfo (`username`, `password`, `clientId`, `baseUrl`).
pub fn config_from(conn: &Value) -> Result<SrneConfig, String> {
    let s = |k: &str| conn.get(k).and_then(Value::as_str).filter(|v| !v.is_empty()).map(str::to_string);
    match (s("username"), s("password"), s("clientId")) {
        (Some(username), Some(password), Some(client_id)) => Ok(SrneConfig { username, password, client_id, base_url: s("baseUrl") }),
        _ => Err("The SRNE account email, password or Wi-Fi module id is missing on this device.".into()),
    }
}

static CLIENTS: LazyLock<Mutex<HashMap<String, Arc<SrneCloudClient>>>> = LazyLock::new(|| Mutex::new(HashMap::new()));

/// The device's cloud client, shared by its collector and commands (reused
/// while the credentials stay the same, so the JWT is kept).
pub fn client_for(device_id: &str, cfg: SrneConfig) -> Arc<SrneCloudClient> {
    let mut m = CLIENTS.lock().unwrap();
    if let Some(c) = m.get(device_id).filter(|c| c.config == cfg) {
        return c.clone();
    }
    let c = Arc::new(SrneCloudClient::new(cfg));
    m.insert(device_id.to_string(), c.clone());
    c
}

/// The running client of a device, if any.
pub fn existing_client(device_id: &str) -> Option<Arc<SrneCloudClient>> {
    CLIENTS.lock().unwrap().get(device_id).cloned()
}

/// Polls every `srne_poll_interval` seconds (default 30). Poll errors are
/// logged and retried at the next tick, like the original.
pub async fn run(device_id: String, client: Arc<SrneCloudClient>, host: HostRef, sink: Sink) -> anyhow::Result<()> {
    let mut errors = 0u32;
    loop {
        match client.get_telemetry().await {
            Ok(t) => {
                let mut readings = t.readings;
                if let Some(s) = &t.settings {
                    // The protection the controller enforces itself (history + health checks).
                    readings.push(r("system_voltage_detected", s.system_voltage_detected as f64, "V"));
                    readings.push(r("system_voltage_setting", s.system_voltage_setting.unwrap_or(0) as f64, "V"));
                    readings.push(r("load_cutoff_voltage", s.volt("overDischarge"), "V"));
                    readings.push(r("load_return_voltage", s.volt("overDischargeReturn"), "V"));
                }
                if !t.online {
                    tracing::debug!(device = %device_id, "SRNE device offline, using last cloud sample");
                }
                errors = 0;
                send(&sink, &device_id, now_ms(), readings)?;
            }
            Err(e) => {
                errors += 1;
                if errors <= 2 {
                    tracing::warn!(device = %device_id, "SRNE poll failed: {e:#}");
                } else {
                    tracing::error!(device = %device_id, "SRNE poll failed: {e:#}");
                }
            }
        }
        tokio::time::sleep(poll_secs(&host.settings(), "srne_poll_interval", 30)).await;
    }
}

// ── Commands ─────────────────────────────────────────────────────────────

fn as_bool(v: &Value) -> Option<bool> {
    match v {
        Value::Bool(b) => Some(*b),
        Value::Number(n) if n.as_f64() == Some(1.0) => Some(true),
        Value::Number(n) if n.as_f64() == Some(0.0) => Some(false),
        Value::String(s) if s == "true" || s == "on" => Some(true),
        Value::String(s) if s == "false" || s == "off" => Some(false),
        _ => None,
    }
}

/// `[{code:'restart', value:true}]`: restart charging.
pub fn is_restart_command(commands: &[(String, Value)]) -> bool {
    commands.len() == 1 && commands[0].0 == "restart" && as_bool(&commands[0].1) == Some(true)
}

/// `{code:'settings', value:{systemVoltage?:24, volts?:{…}, overDischargeDelayS?, equalizeIntervalDays?}}`.
/// None when this is not a settings command; shape check only (ranges and
/// the chain are validated against the controller's values when planning).
pub fn parse_settings_command(commands: &[(String, Value)]) -> Option<Result<SrneSettingsTarget, String>> {
    if commands.len() != 1 || commands[0].0 != "settings" {
        return None;
    }
    Some((|| {
        let v = commands[0].1.as_object().ok_or("SRNE 'settings' value must be an object")?;
        let mut out = SrneSettingsTarget::default();
        if let Some(sv) = v.get("systemVoltage").filter(|x| !x.is_null()) {
            if sv.as_f64() != Some(24.0) {
                return Err("systemVoltage can only be locked to 24".to_string());
            }
            out.system_voltage = Some(24);
        }
        if let Some(volts) = v.get("volts").filter(|x| !x.is_null()) {
            let obj = volts.as_object().ok_or("volts must be an object")?;
            for (k, x) in obj {
                let i = key_index(k).ok_or_else(|| format!("unknown voltage setting '{k}'"))?;
                let n = x.as_f64().filter(|_| x.is_number()).ok_or_else(|| format!("{k} must be a number"))?;
                out.volts.push((i, n));
            }
        }
        for k in ["overDischargeDelayS", "equalizeIntervalDays"] {
            let Some(x) = v.get(k).filter(|x| !x.is_null()) else { continue };
            let n = x.as_f64().filter(|_| x.is_number()).ok_or_else(|| format!("{k} must be a number"))?;
            if k == "overDischargeDelayS" {
                out.over_discharge_delay_s = Some(n);
            } else {
                out.equalize_interval_days = Some(n);
            }
        }
        let has_volts = v.get("volts").map_or(false, |x| !x.is_null());
        if out.system_voltage.is_none() && !has_volts && out.over_discharge_delay_s.is_none() && out.equalize_interval_days.is_none() {
            return Err("nothing to change".into());
        }
        Ok(out)
    })())
}

/// `{code:'load', value:boolean}`: load output on/off.
pub fn parse_load_command(commands: &[(String, Value)]) -> Result<bool, String> {
    if commands.len() != 1 || commands[0].0 != "load" {
        return Err("SRNE supports only the 'load', 'restart' and 'settings' commands".into());
    }
    as_bool(&commands[0].1).ok_or_else(|| "SRNE 'load' value must be true or false".into())
}

fn cmd_json(commands: &[(String, Value)]) -> Value {
    Value::Array(commands.iter().map(|(c, v)| json!({"code": c, "value": v})).collect())
}

/// Runs a dashboard command; same answers as the original route.
/// `client` is the device's cloud client (None → 400).
pub async fn command(device_id: &str, client: Option<Arc<SrneCloudClient>>, commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
    let missing = || (400, "SRNE cloud client not running for this device".to_string());
    if is_restart_command(commands) {
        let c = client.ok_or_else(missing)?;
        // Own task: the switch always comes back on, even if the request goes away.
        let res = tokio::spawn(async move { c.restart(Duration::from_secs(10)).await }).await;
        return match res {
            Ok(Ok(())) => Ok(json!({"success": true, "deviceId": device_id, "commands": cmd_json(commands)})),
            Ok(Err(e)) => Err((502, format!("Restart failed: {e:#}"))),
            Err(e) => Err((502, format!("Restart failed: {e}"))),
        };
    }
    if let Some(parsed) = parse_settings_command(commands) {
        let target = parsed.map_err(|e| (400, e))?;
        let c = client.ok_or_else(missing)?;
        let res = tokio::spawn(async move { c.apply_settings(&target, client::ApplyOpts::default()).await }).await;
        let res = match res {
            Ok(r) => r,
            Err(e) => return Err((502, e.to_string())),
        };
        return match res {
            Ok(r) => {
                let not: Vec<&str> = r.not_applied.iter().map(|w| w.key).collect();
                if !not.is_empty() {
                    return Err((502, format!("Some settings did not apply: {}", not.join(", "))));
                }
                Ok(json!({
                    "success": true, "deviceId": device_id,
                    "written": r.writes.iter().map(|w| w.key).collect::<Vec<_>>(),
                    "notApplied": not,
                    "settings": r.settings.map(|s| s.to_json()),
                }))
            }
            Err(e) => {
                let m = e.to_string();
                let bad_input = m.starts_with("Invalid settings") || m.starts_with("Unsupported") || m.contains("must be") || m.contains("Cannot order");
                Err((if bad_input { 400 } else { 502 }, m))
            }
        };
    }
    let on = parse_load_command(commands).map_err(|e| (400, e))?;
    let c = client.ok_or_else(missing)?;
    match c.set_load(on).await {
        Ok(()) => Ok(json!({"success": true, "deviceId": device_id, "commands": cmd_json(commands)})),
        Err(e) => Err((502, format!("Command failed: {e:#}"))),
    }
}

// ── Controls snapshot ────────────────────────────────────────────────────

/// What GET /api/devices/:id/controls answers for an SRNE controller.
/// `latest` = metric → (value, timestamp) of the device's latest readings.
/// Health is classified from those readings (the original's health monitor
/// also tracked since-when and whether Telegram was told; here `since` is the
/// fault_bits timestamp and `notified` false). Settings come from the
/// device's running cloud client (last poll, no extra cloud call).
pub fn controls_json(device_id: &str, latest: &HashMap<String, (f64, i64)>) -> Value {
    let v = |m: &str| latest.get(m).map(|x| x.0);
    let load = latest.get("load_state");
    let health = latest.get("fault_bits").map(|fb| {
        let snap = health::Snapshot {
            fault_bits: Some(fb.0),
            battery_voltage: v("battery_voltage"),
            pv_voltage: v("pv_voltage"),
            pv_power: v("pv_power"),
            charging_state: v("charging_state"),
            system_voltage_detected: v("system_voltage_detected"),
        };
        let h = health::classify(&snap);
        json!({
            "deviceId": device_id, "health": h.to_json(),
            "since": if h.state == "ok" { Value::Null } else { json!(fb.1) },
            "notified": false, "updatedAt": fb.1,
        })
    });
    let last = existing_client(device_id).and_then(|c| c.last_settings.lock().unwrap().clone());
    json!({
        "deviceId": device_id,
        "type": "srne_controller",
        "load": load.map(|l| l.0 != 0.0),
        "updatedAt": load.map(|l| l.1),
        "health": health,
        "settings": last.as_ref().map(|(s, _)| s.to_json()),
        "settingsAt": last.as_ref().map(|(_, at)| *at),
        "recommended": settings::recommended_json(),
    })
}

// ── Onboarding ───────────────────────────────────────────────────────────

/// Verifies the account and Wi-Fi module id: (device name, online).
pub async fn verify(cfg: SrneConfig) -> Result<(Option<String>, bool), ConnError> {
    let password = cfg.password.clone();
    let c = SrneCloudClient::with_http(cfg, client::reqwest_http(nunsolar_collector_common::ONBOARDING_TIMEOUT));
    match nunsolar_collector_common::with_timeout(nunsolar_collector_common::ONBOARDING_TIMEOUT, c.test_connection()).await {
        Ok(v) => Ok(v),
        Err(e) => Err(map_verify_error(&e, &password)),
    }
}

pub fn map_verify_error(e: &anyhow::Error, password: &str) -> ConnError {
    let m = e.to_string();
    if let Some(rest) = m.strip_prefix("SRNE login failed") {
        let detail = rest.trim_start_matches(':').trim();
        return ConnError::new(
            "bad_credentials",
            nunsolar_collector_common::scrub(&format!("SRNE did not accept this sign-in ({detail}). Use the email and password of the SRNE monitoring app."), &[password]),
        )
        .field("password");
    }
    if m.contains("not found on the account") {
        return ConnError::new("invalid_input", "This SRNE account has no Wi-Fi module with that id. Copy the WIFI-… id from the device card in the SRNE app.")
            .field("clientId");
    }
    map_error(e, "SRNE", &[password])
}

#[cfg(test)]
mod tests {
    use super::*;

    fn c(code: &str, v: Value) -> Vec<(String, Value)> {
        vec![(code.to_string(), v)]
    }

    #[test]
    fn restart_and_load_parsing() {
        assert!(is_restart_command(&c("restart", json!(true))));
        assert!(!is_restart_command(&c("restart", json!(false))));
        assert_eq!(parse_load_command(&c("load", json!("on"))), Ok(true));
        assert_eq!(parse_load_command(&c("load", json!(0))), Ok(false));
        assert_eq!(parse_load_command(&c("load", json!("x"))), Err("SRNE 'load' value must be true or false".into()));
        assert_eq!(parse_load_command(&c("horn", json!(true))), Err("SRNE supports only the 'load', 'restart' and 'settings' commands".into()));
    }

    #[test]
    fn settings_command_shape_checks() {
        assert!(parse_settings_command(&c("load", json!(true))).is_none());
        let e = |v: Value| parse_settings_command(&c("settings", v)).unwrap().unwrap_err();
        assert_eq!(e(json!(5)), "SRNE 'settings' value must be an object");
        assert_eq!(e(json!({"systemVoltage": 12})), "systemVoltage can only be locked to 24");
        assert_eq!(e(json!({"volts": {"nope": 1}})), "unknown voltage setting 'nope'");
        assert_eq!(e(json!({"volts": {"float": "27"}})), "float must be a number");
        assert_eq!(e(json!({"overDischargeDelayS": "x"})), "overDischargeDelayS must be a number");
        assert_eq!(e(json!({})), "nothing to change");
        let ok = parse_settings_command(&c("settings", json!({"systemVoltage": 24, "volts": {"overDischarge": 24.0}, "overDischargeDelayS": 30})))
            .unwrap()
            .unwrap();
        assert_eq!(ok.system_voltage, Some(24));
        assert_eq!(ok.volts, vec![(8, 24.0)]);
        assert_eq!(ok.over_discharge_delay_s, Some(30.0));
    }

    #[tokio::test]
    async fn commands_without_a_client_are_refused_after_validation() {
        assert_eq!(command("d", None, &c("load", json!("x"))).await.unwrap_err().0, 400);
        assert_eq!(command("d", None, &c("load", json!(true))).await.unwrap_err(), (400, "SRNE cloud client not running for this device".into()));
    }

    #[test]
    fn credentials_from_connection_info() {
        assert!(config_from(&json!({"type": "srne_cloud", "username": "u"})).is_err());
        let cfg = config_from(&json!({"username": "u", "password": "p", "clientId": "WIFI-1"})).unwrap();
        assert_eq!(cfg.base_url, None);
        let a = client_for("dev-x", cfg.clone());
        assert!(Arc::ptr_eq(&a, &client_for("dev-x", cfg)));
    }

    #[test]
    fn controls_snapshot_shape() {
        let mut latest = HashMap::new();
        latest.insert("load_state".to_string(), (1.0, 10));
        latest.insert("fault_bits".to_string(), ((1u32 << 26) as f64, 11));
        latest.insert("battery_voltage".to_string(), (24.0, 11));
        let v = controls_json("nope", &latest);
        assert_eq!(v["load"], true);
        assert_eq!(v["updatedAt"], 10);
        assert_eq!(v["health"]["health"]["state"], "stuck");
        assert_eq!(v["health"]["since"], 11);
        assert_eq!(v["recommended"]["volts"]["overDischarge"], 24.0);
        assert_eq!(v["recommended"]["systemVoltage"], 24);
        assert!(v["settings"].is_null());
    }

    #[test]
    fn verify_errors() {
        let m = map_verify_error(&anyhow::anyhow!("SRNE login failed: wrong password"), "pw");
        assert_eq!((m.code, m.field.as_deref()), ("bad_credentials", Some("password")));
        assert!(m.message.contains("(wrong password)"));
        let m = map_verify_error(&anyhow::anyhow!("SRNE device WIFI-1 not found on the account"), "pw");
        assert_eq!((m.code, m.field.as_deref()), ("invalid_input", Some("clientId")));
    }
}

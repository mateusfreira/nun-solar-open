//! Pure helpers for the Bambu Lab local MQTT protocol (P1/P2/A1 dialect).
//!
//! The printer publishes on `device/<serial>/report`: a full state after a
//! `pushall` request, then partial deltas (only the changed keys of `print`).
//! One merged state per printer is turned into numeric readings.

use nunsolar_collector_common::{parse_int_prefix, r, Reading};
use serde_json::{json, Map, Value};

/// printer_state codes.
pub mod printer_state {
    pub const IDLE: f64 = 0.0;
    pub const PRINTING: f64 = 1.0;
    pub const PAUSED: f64 = 2.0;
    pub const FINISHED: f64 = 3.0;
    pub const FAILED: f64 = 4.0;
    pub const PREPARING: f64 = 5.0;
}

/// `gcode_state` (any case) → printer_state code.
pub fn gcode_state(s: &str) -> Option<f64> {
    use printer_state::*;
    Some(match s.to_uppercase().as_str() {
        "IDLE" | "INIT" | "OFFLINE" | "UNKNOWN" => IDLE,
        "RUNNING" => PRINTING,
        "PAUSE" => PAUSED,
        "FINISH" => FINISHED,
        "FAILED" => FAILED,
        "PREPARE" | "SLICING" => PREPARING,
        _ => return None,
    })
}

/// Deep-merges a report message into the cached state (arrays are replaced).
pub fn merge_report(state: &Value, msg: &Value) -> Value {
    let Some(m) = msg.as_object() else { return state.clone() };
    let mut out: Map<String, Value> = state.as_object().cloned().unwrap_or_default();
    for (k, v) in m {
        let merged = match (v.is_object(), out.get(k)) {
            (true, Some(prev)) if prev.is_object() => merge_report(prev, v),
            _ => v.clone(),
        };
        out.insert(k.clone(), merged);
    }
    Value::Object(out)
}

/// A finite number, or a numeric string (JavaScript `Number(...)`).
pub(crate) fn num(v: Option<&Value>) -> Option<f64> {
    match v? {
        Value::Number(n) => n.as_f64().filter(|x| x.is_finite()),
        Value::String(s) if !s.trim().is_empty() => s.trim().parse::<f64>().ok().filter(|x| x.is_finite()),
        _ => None,
    }
}

/// Newer firmware (H2/P2) may report the nozzle as
/// `device.extruder.info[0].temp`, packed as (target << 16) | current.
fn extruder_temps(p: &Value) -> (Option<f64>, Option<f64>) {
    let raw = num(p.pointer("/device/extruder/info/0/temp"));
    match raw {
        None => (None, None),
        Some(raw) if raw > 65535.0 => {
            let i = raw as i64;
            (Some((i & 0xffff) as f64), Some(((i as u32) >> 16) as f64))
        }
        Some(raw) => (Some(raw), None),
    }
}

pub fn state_to_readings(state: &Value) -> Vec<Reading> {
    let empty = json!({});
    let p = state.get("print").filter(|p| p.is_object()).unwrap_or(&empty);
    let mut out = vec![];
    let mut push = |m: &str, v: Option<f64>, unit: &str| {
        if let Some(v) = v.filter(|v| v.is_finite()) {
            out.push(r(m, v, unit));
        }
    };
    push("printer_state", p.get("gcode_state").and_then(Value::as_str).and_then(gcode_state), "");
    push("print_progress", num(p.get("mc_percent")), "%");
    push("print_remaining_min", num(p.get("mc_remaining_time")), "min");
    push("print_layer", num(p.get("layer_num")), "");
    push("print_total_layers", num(p.get("total_layer_num")), "");

    let (ext_cur, ext_target) = extruder_temps(p);
    push("nozzle_temp", num(p.get("nozzle_temper")).or(ext_cur), "C");
    push("nozzle_target", num(p.get("nozzle_target_temper")).or(ext_target), "C");
    push("bed_temp", num(p.get("bed_temper")), "C");
    push("bed_target", num(p.get("bed_target_temper")), "C");
    push("chamber_temp", num(p.get("chamber_temper")).or_else(|| num(p.pointer("/device/ctc/info/temp"))), "C");

    push("printer_error", num(p.get("print_error")), "");
    if let Some(h) = p.get("hms").and_then(Value::as_array) {
        push("printer_hms_count", Some(h.len() as f64), "");
    }
    if let Some(lights) = p.get("lights_report").and_then(Value::as_array) {
        if let Some(ch) = lights.iter().find(|l| l.get("node").and_then(Value::as_str) == Some("chamber_light")) {
            push("chamber_light", Some(if ch.get("mode").and_then(Value::as_str) == Some("on") { 1.0 } else { 0.0 }), "");
        }
    }
    let wifi = match p.get("wifi_signal") {
        Some(Value::String(s)) => parse_int_prefix(s).map(|n| n as f64),
        other => num(other),
    };
    push("printer_wifi_dbm", wifi, "dBm");
    out
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BambuCommand {
    Pause,
    Resume,
    Stop,
    LightOn,
    LightOff,
}

impl BambuCommand {
    pub fn as_str(self) -> &'static str {
        match self {
            BambuCommand::Pause => "pause",
            BambuCommand::Resume => "resume",
            BambuCommand::Stop => "stop",
            BambuCommand::LightOn => "light_on",
            BambuCommand::LightOff => "light_off",
        }
    }
    pub fn parse(s: &str) -> Option<Self> {
        Some(match s {
            "pause" => BambuCommand::Pause,
            "resume" => BambuCommand::Resume,
            "stop" => BambuCommand::Stop,
            "light_on" => BambuCommand::LightOn,
            "light_off" => BambuCommand::LightOff,
            _ => return None,
        })
    }
}

/// Request JSON for a user command, published on device/<serial>/request.
pub fn command_payload(cmd: BambuCommand, seq: u32) -> Value {
    let sequence_id = seq.to_string();
    match cmd {
        BambuCommand::LightOn | BambuCommand::LightOff => json!({"system": {
            "sequence_id": sequence_id, "command": "ledctrl", "led_node": "chamber_light",
            "led_mode": if cmd == BambuCommand::LightOn { "on" } else { "off" },
            "led_on_time": 500, "led_off_time": 500, "loop_times": 0, "interval_time": 0,
        }}),
        _ => json!({"print": {"sequence_id": sequence_id, "command": cmd.as_str(), "param": ""}}),
    }
}

pub fn pushall_payload(seq: u32) -> Value {
    json!({"pushing": {"sequence_id": seq.to_string(), "command": "pushall", "version": 1, "push_target": 1}})
}

fn truthy(v: &Value) -> bool {
    matches!(v, Value::Bool(true)) || v.as_f64() == Some(1.0) || v.as_str() == Some("true")
}

/// `/api/devices/:id/command` commands → one Bambu command. Accepts
/// `{code:'pause'|'resume'|'stop', value:true}`, `{code:'light'|'chamber_light', value:bool}`
/// and `{code:'command', value:'pause'}`.
pub fn commands_to_bambu(commands: &[(String, Value)]) -> Option<BambuCommand> {
    for (code, value) in commands {
        let code = code.to_lowercase();
        if code == "command" {
            if let Some(c) = value.as_str().and_then(BambuCommand::parse) {
                return Some(c);
            }
        }
        if matches!(code.as_str(), "pause" | "resume" | "stop") && truthy(value) {
            return BambuCommand::parse(&code);
        }
        if code == "light" || code == "chamber_light" {
            let on = truthy(value) || value.as_str() == Some("on");
            return Some(if on { BambuCommand::LightOn } else { BambuCommand::LightOff });
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeMap;

    fn full() -> Value {
        json!({"print": {
            "gcode_state": "RUNNING", "mc_percent": 45, "mc_remaining_time": 80, "layer_num": 120, "total_layer_num": 300,
            "nozzle_temper": 219.6, "nozzle_target_temper": 220, "bed_temper": 59.8, "bed_target_temper": 60, "chamber_temper": 31,
            "print_error": 0, "hms": [], "wifi_signal": "-52dBm", "lights_report": [{"node": "chamber_light", "mode": "on"}],
            "subtask_name": "benchy",
        }})
    }

    fn by(rs: Vec<Reading>) -> BTreeMap<String, f64> {
        rs.into_iter().map(|r| (r.metric_name, r.value)).collect()
    }

    #[test]
    fn maps_a_full_report_into_readings() {
        let expected: BTreeMap<String, f64> = [
            ("printer_state", 1.0), ("print_progress", 45.0), ("print_remaining_min", 80.0), ("print_layer", 120.0),
            ("print_total_layers", 300.0), ("nozzle_temp", 219.6), ("nozzle_target", 220.0), ("bed_temp", 59.8),
            ("bed_target", 60.0), ("chamber_temp", 31.0), ("printer_error", 0.0), ("printer_hms_count", 0.0),
            ("chamber_light", 1.0), ("printer_wifi_dbm", -52.0),
        ]
        .into_iter()
        .map(|(k, v)| (k.to_string(), v))
        .collect();
        assert_eq!(by(state_to_readings(&full())), expected);
        let units: BTreeMap<String, Option<String>> = state_to_readings(&full()).into_iter().map(|r| (r.metric_name, r.unit)).collect();
        assert_eq!(units["nozzle_temp"].as_deref(), Some("C"));
        assert_eq!(units["print_progress"].as_deref(), Some("%"));
        assert_eq!(units["print_remaining_min"].as_deref(), Some("min"));
        assert_eq!(units["printer_wifi_dbm"].as_deref(), Some("dBm"));
        assert_eq!(units["printer_state"], None);
    }

    #[test]
    fn merges_partial_deltas_without_losing_the_rest_of_the_state() {
        let mut s = merge_report(&json!({}), &full());
        s = merge_report(&s, &json!({"print": {"mc_percent": 46, "layer_num": 121}}));
        s = merge_report(&s, &json!({"print": {"gcode_state": "FINISH", "lights_report": [{"node": "chamber_light", "mode": "off"}]}}));
        let r = by(state_to_readings(&s));
        assert_eq!(r["print_progress"], 46.0);
        assert_eq!(r["print_layer"], 121.0);
        assert_eq!(r["bed_target"], 60.0);
        assert_eq!(r["printer_state"], 3.0);
        assert_eq!(r["chamber_light"], 0.0);
    }

    #[test]
    fn maps_every_gcode_state_and_ignores_unknown_ones() {
        let st = |g: &str| by(state_to_readings(&json!({"print": {"gcode_state": g}}))).get("printer_state").copied();
        let all: Vec<Option<f64>> = ["IDLE", "RUNNING", "PAUSE", "FINISH", "FAILED", "PREPARE", "SLICING"].iter().map(|g| st(g)).collect();
        assert_eq!(all, [0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 5.0].map(Some).to_vec());
        assert_eq!(st("SOMETHING_NEW"), None);
    }

    #[test]
    fn reads_packed_extruder_temperatures_from_newer_firmware() {
        let r = by(state_to_readings(&json!({"print": {"device": {"extruder": {"info": [{"temp": (220 << 16) | 215}]}}}})));
        assert_eq!(r["nozzle_temp"], 215.0);
        assert_eq!(r["nozzle_target"], 220.0);
    }

    #[test]
    fn builds_command_and_pushall_payloads() {
        assert_eq!(command_payload(BambuCommand::Pause, 7), json!({"print": {"sequence_id": "7", "command": "pause", "param": ""}}));
        let l = command_payload(BambuCommand::LightOn, 8);
        assert_eq!(l["system"]["sequence_id"], "8");
        assert_eq!(l["system"]["command"], "ledctrl");
        assert_eq!(l["system"]["led_node"], "chamber_light");
        assert_eq!(l["system"]["led_mode"], "on");
        assert_eq!(pushall_payload(1), json!({"pushing": {"sequence_id": "1", "command": "pushall", "version": 1, "push_target": 1}}));
    }

    #[test]
    fn translates_api_commands() {
        let c = |code: &str, v: Value| commands_to_bambu(&[(code.to_string(), v)]);
        assert_eq!(c("pause", json!(true)), Some(BambuCommand::Pause));
        assert_eq!(c("stop", json!(true)), Some(BambuCommand::Stop));
        assert_eq!(c("stop", json!(false)), None);
        assert_eq!(c("light", json!(false)), Some(BambuCommand::LightOff));
        assert_eq!(c("command", json!("resume")), Some(BambuCommand::Resume));
        assert_eq!(c("command", json!("rm -rf")), None);
    }
}

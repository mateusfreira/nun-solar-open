//! The assistant's tool layer. Every tier (intent engine, local model, a
//! browser model over HTTP) calls these in-process.
//!
//! Risky actions answer { needsConfirm, summary, confirmToken } first; the
//! client re-calls with the token and the args stored with it are executed.

use std::sync::Arc;

use nunsolar_core::status::{device_status, Reads, Status};
use nunsolar_core::{event_type, now_ms, Device, DeviceReading, EventLog, Rule};
use nunsolar_rules as rules;
use serde_json::{json, Map, Value};

use super::answers::js_string;
use super::catalog::{build_catalog, resolve_device, Resolution};
use super::energy;
use super::intents::obj;
use super::support::{local_date, period_range, start_of_day, ConfirmStore};
use super::text::{fold, Lang};
use super::topics::{is_page, topic, TOPICS};
use crate::app::{to_latest, App};

pub const TOOL_NAMES: &[&str] = &[
    "get_state", "device_command", "query_history", "library", "rules", "sisteminha", "cameras", "navigate", "rentals",
    "energy_advice", "battery_runtime", "forecast", "telegram_send",
];

pub struct ToolDeps {
    pub app: Arc<App>,
    pub tz: String,
    /// Validate and describe device commands / rule runs without sending anything.
    pub dry_run: bool,
    pub confirm: Arc<ConfirmStore>,
    /// Fixed clock (tests).
    pub now: Option<i64>,
}

#[derive(Default, Clone)]
pub struct ToolOpts {
    pub user: Option<String>,
    pub confirm_token: Option<String>,
    /// Language of confirmation summaries (default English).
    pub lang: Option<Lang>,
    /// Asked by a model (Tier 2/3): device commands and rule changes need a confirmation.
    pub from_model: bool,
}

fn say(opts: &ToolOpts, pt: &str, en: &str) -> String {
    if opts.lang == Some(Lang::Pt) {
        pt.into()
    } else {
        en.into()
    }
}

pub fn js_number(v: &Value) -> f64 {
    match v {
        Value::Number(n) => n.as_f64().unwrap_or(f64::NAN),
        Value::String(s) if s.trim().is_empty() => 0.0,
        Value::String(s) => s.trim().parse().unwrap_or(f64::NAN),
        Value::Bool(b) => f64::from(u8::from(*b)),
        Value::Null => 0.0,
        _ => f64::NAN,
    }
}

fn is_camera(t: &str) -> bool {
    matches!(t, "intelbras_camera" | "onvif_camera" | "nest_camera")
}
fn can_snapshot(t: &str) -> bool {
    matches!(t, "intelbras_camera" | "onvif_camera" | "bambu_printer")
}
fn ref_of(d: &Device) -> Value {
    json!({"id": d.id, "name": d.name, "type": d.kind})
}

/// Argument as JS `String(x ?? '')`.
fn arg(args: &Map<String, Value>, k: &str) -> String {
    match args.get(k) {
        None | Some(Value::Null) => String::new(),
        Some(v) => js_string(v),
    }
}

fn arg_or(args: &Map<String, Value>, a: &str, b: &str) -> String {
    match args.get(a) {
        None | Some(Value::Null) => arg(args, b),
        Some(v) => js_string(v),
    }
}

impl ToolDeps {
    pub fn now(&self) -> i64 {
        self.now.unwrap_or_else(now_ms)
    }
    pub fn all_devices(&self) -> Vec<Device> {
        self.app.store.devices().unwrap_or_default()
    }
    pub fn enabled_devices(&self) -> Vec<Device> {
        self.all_devices().into_iter().filter(|d| d.enabled).collect()
    }
    pub fn latest(&self, device: &str, metric: &str) -> Option<f64> {
        self.app.store.latest_by_device(device).ok()?.into_iter().find(|r| r.metric_name == metric).map(|r| r.value)
    }
    fn latest_rows(&self, device: &str) -> Vec<DeviceReading> {
        self.app.store.latest_by_device(device).unwrap_or_default()
    }
    pub fn reads(&self, device: &str) -> Reads {
        self.latest_rows(device).into_iter().map(|r| (r.metric_name, (r.value, r.timestamp))).collect()
    }
    /// Readings oldest → newest (the store returns newest first, keeping the newest `limit`).
    pub fn history_asc(&self, device: &str, metric: &str, from: i64, to: i64, limit: i64) -> Vec<DeviceReading> {
        let mut h = self.app.store.history(device, metric, from, to, limit).unwrap_or_default();
        h.reverse();
        h
    }
    /// Left-sum integral of a power metric (Wh), gaps capped at `max_gap_ms`; the last sample counts nothing.
    pub fn sum_energy_since(&self, device: &str, metric: &str, since: i64, max_gap_ms: i64, until: i64) -> (f64, i64) {
        const SQL: &str = "WITH s AS (
              SELECT value, timestamp,
                MIN(LEAD(timestamp) OVER (ORDER BY timestamp) - timestamp, ?1) / 3600000.0 AS dt
              FROM readings
              WHERE device_id = ?2 AND metric_name = ?3 AND timestamp >= ?4 AND timestamp <= ?5
            )
            SELECT COALESCE(SUM(CASE WHEN value > 0 THEN value * dt END), 0), COUNT(*) FROM s";
        self.app
            .store
            .with_conn(|c| c.query_row(SQL, rusqlite::params![max_gap_ms, device, metric, since, until], |r| Ok((r.get::<_, f64>(0)?, r.get::<_, i64>(1)?))))
            .unwrap_or((0.0, 0))
    }
    /// forecast_cache rows of a type, oldest date first.
    pub fn forecast_rows(&self, kind: &str) -> Vec<String> {
        self.app
            .store
            .with_conn(|c| -> rusqlite::Result<Vec<String>> {
                let mut st = c.prepare("SELECT data FROM forecast_cache WHERE type = ? ORDER BY date ASC")?;
                let rows = st.query_map([kind], |r| r.get::<_, String>(0))?;
                rows.collect()
            })
            .unwrap_or_default()
    }

    /// A device by id, else by spoken name. Ambiguous names are an error listing the candidates.
    pub fn find_device(&self, key: &str, pred: Option<&dyn Fn(&str) -> bool>) -> Result<Device, (String, Option<Vec<Value>>)> {
        let key = key.trim();
        if key.is_empty() {
            return Err(("device is required".into(), None));
        }
        if let Ok(Some(d)) = self.app.store.device(key) {
            if pred.map_or(true, |p| p(&d.kind)) {
                return Ok(d);
            }
        }
        let devices = self.enabled_devices();
        match resolve_device(key, &build_catalog(&devices), pred) {
            Resolution::Found(c, _) => devices.into_iter().find(|d| d.id == c.id).ok_or_else(|| ("device not found".into(), None)),
            Resolution::Ambiguous(c) => Err((format!("\"{key}\" matches more than one device"), Some(c.iter().map(|d| json!({"id": d.id, "name": d.name})).collect()))),
            Resolution::None => Err((format!("no device matching \"{key}\""), None)),
        }
    }

    fn audit(&self, message: String, metadata: Value, ok: bool) {
        let mut e = EventLog::new(if ok { event_type::ACTION_EXECUTED } else { event_type::ACTION_FAILED }, message, now_ms());
        let mut m = obj(json!({"source": "assistant"}));
        for (k, v) in obj(metadata) {
            m.insert(k, v);
        }
        e.metadata = Some(Value::Object(m));
        self.app.emit_event(e);
    }

    fn needs_confirm(&self, tool: &str, args: Map<String, Value>, summary: String, user: Option<&str>) -> Value {
        let token = self.confirm.issue(tool, args.clone(), user);
        json!({"needsConfirm": true, "summary": summary, "confirmToken": token, "tool": tool, "args": args})
    }

    fn status_line(&self, d: &Device, now: i64) -> Value {
        let reads = self.reads(&d.id);
        let (status, text) = device_status(&d.kind, &reads, now);
        if status == Status::NoData {
            let last = reads.values().map(|x| x.1).max().unwrap_or(0).max(0);
            if last > 0 {
                let (_, at) = device_status(&d.kind, &reads, last);
                let min = ((now - last) as f64 / 60_000.0 + 0.5).floor() as i64;
                let age = if min < 120 { format!("{min} min") } else { format!("{} h", (min as f64 / 60.0 + 0.5).floor() as i64) };
                return json!({"id": d.id, "name": d.name, "type": d.kind, "status": "nodata", "text": format!("{at} (last report {age} ago)")});
            }
        }
        let s = match status {
            Status::On => "on",
            Status::Off => "off",
            Status::Idle => "idle",
            Status::NoData => "nodata",
        };
        json!({"id": d.id, "name": d.name, "type": d.kind, "status": s, "text": text})
    }
}

/* ── metric labels ───────────────────────────────────────────────────── */

const METRICS: &[(&str, &str)] = &[
    ("pv_power", "PV Power (W)"), ("pv_voltage", "PV Voltage (V)"), ("battery_soc", "Battery SOC (%)"), ("battery_voltage", "Battery Voltage (V)"),
    ("battery_power", "Battery Power (W, +charge/-discharge)"), ("battery_charge_power", "Battery Charge Power (W)"),
    ("battery_discharge_power", "Battery Discharge Power (W)"), ("battery_charge_current", "Battery Charge Current (A)"),
    ("ac_output_power", "AC Output Power (W)"), ("total_output_power", "Total Output Power (W)"), ("grid_input_power", "Grid Input Power (W)"),
    ("grid_meter_power", "Grid Meter Power (W)"), ("grid_voltage", "Grid Voltage (V)"), ("load_percent", "Load (%)"), ("gen_power", "Generator Power (W)"),
    ("smart_load_power", "Smart Load Power (W)"), ("ct_power", "CT Sensor Power (W)"), ("load_power", "Load Power (W)"), ("battery_temperature", "Battery Temp (C)"),
    ("generation_today_wh", "Solar Generated Today (Wh)"), ("charging_state", "Charging State (0-6)"), ("load_state", "Load Output State (0/1)"),
    ("water_level", "Water Level (%)"), ("water_depth", "Water Depth (cm)"), ("input_power", "EcoFlow Input Power (W)"), ("output_power", "EcoFlow Output Power (W)"),
    ("switch_state", "Switch State (0/1)"), ("power_consumption", "Power Consumption (W)"), ("inverter_temperature", "Inverter Temp (C)"),
    ("inverter_stage_temperature", "Inverter Power-Stage Temp (C)"), ("battery_current", "Battery Current (A, +charge/-discharge)"), ("cloud_cover", "Cloud Cover (%)"),
    ("temperature", "Temperature (C)"), ("rain", "Current Rainfall (mm)"), ("wind_speed", "Wind Speed (km/h)"), ("weather_code", "Weather Code (WMO)"),
    ("storm_severity", "Storm Severity (0-4)"), ("hours_to_storm", "Hours to Next Storm"), ("rain_prob_next_1h", "Rain probability next hour (%)"),
    ("rain_prob_next_6h", "Rain probability next 6h (%)"), ("rain_prob_next_10h", "Rain probability next 10h (%)"), ("rain_prob_next_24h", "Rain probability next 24h (%)"),
    ("rain_mm_next_24h", "Rainfall next 24h (mm)"), ("rain_prob_tomorrow", "Rain probability tomorrow (%)"), ("rain_mm_tomorrow", "Rainfall tomorrow (mm)"),
    ("expected_kwh_today", "Expected Solar Today (kWh)"), ("camera_online", "Camera Online (0/1)"), ("camera_motion", "Camera Motion (0/1)"),
    ("camera_person", "Camera Person (0/1)"), ("egg_count", "Egg count"), ("battery_remaining_ah", "Battery Remaining (Ah)"),
    ("battery_capacity_ah", "Battery Design Capacity (Ah)"), ("battery_full_capacity_ah", "Battery Full Capacity (Ah)"), ("battery_cycles", "Battery Cycles"),
    ("cell_voltage_min", "Weakest Cell (V)"), ("cell_voltage_max", "Strongest Cell (V)"), ("cell_voltage_delta", "Cell Spread (mV)"),
    ("bms_protection_bits", "BMS Protection (0 = none tripped)"), ("bms_charge_fet", "BMS Allows Charging (1/0)"), ("bms_discharge_fet", "BMS Allows Discharging (1/0)"),
    ("bms_balancing_bits", "BMS Balancing Cells (0 = none)"), ("battery_soh", "Battery Health (%)"),
    ("bms_charge_voltage", "BMS Charge Voltage (V)"), ("bms_low_voltage_cutoff", "BMS Low-Voltage Cut-off (V)"), ("bms_charge_current_limit", "BMS Charge Current Limit (A)"),
    ("bms_pack_count", "Packs Linked"), ("bms_status", "BMS Status (raw)"), ("branch_current", "Measured String Current (A)"),
    ("series_voltage_delta", "Difference Between Series Batteries (V)"), ("series_current_delta", "Current Difference Between Series Batteries (A)"),
    ("series_soc_delta", "Charge Difference Between Series Batteries (%)"), ("bank_batteries_reporting", "Batteries Reporting"),
    ("printer_state", "Printer State (0 idle, 1 printing, 2 paused, 3 finished, 4 failed, 5 preparing)"), ("printer_online", "Printer Online (1/0)"),
    ("print_progress", "Print Progress (%)"), ("print_remaining_min", "Print Time Left (min)"), ("print_layer", "Print Layer"), ("nozzle_temp", "Nozzle Temp (C)"),
    ("bed_temp", "Bed Temp (C)"), ("chamber_temp", "Chamber Temp (C)"), ("printer_error", "Printer Error Code (0 = none)"), ("printer_hms_count", "Printer HMS Alerts"),
    ("chamber_light", "Chamber Light (1/0)"),
];

pub fn metric_label(value: &str) -> String {
    if let Some((_, l)) = METRICS.iter().find(|(m, _)| *m == value) {
        return l.to_string();
    }
    if let Some(n) = value.strip_prefix("cell_voltage_").filter(|n| !n.is_empty() && n.chars().all(|c| c.is_ascii_digit())) {
        return format!("Cell {n} Voltage (V)");
    }
    if let Some(i) = value.rfind('_') {
        let (base, n) = (&value[..i], &value[i + 1..]);
        if !n.is_empty() && n.chars().all(|c| c.is_ascii_digit()) {
            if let Some((_, l)) = METRICS.iter().find(|(m, _)| *m == base) {
                return format!("{l} — inverter {n}");
            }
        }
    }
    value.to_string()
}

/* ── device_command ──────────────────────────────────────────────────── */

const AC_MIN: f64 = 16.0;
const AC_MAX: f64 = 31.0;

/// Assistant action → the /command codes for that device type.
pub fn commands_for(device: &Device, action: &str, value: Option<&Value>, reads: &Reads) -> Result<Vec<(String, Value)>, String> {
    let a = action.to_lowercase();
    let t = device.kind.as_str();
    let c = |code: &str, v: Value| (code.to_string(), v);
    let temp_err = || format!("temperature must be {}-{} °C", AC_MIN as i64, AC_MAX as i64);
    let temp = |v: Option<&Value>| -> Option<f64> {
        let n = v.map_or(f64::NAN, js_number);
        (n.is_finite() && (AC_MIN..=AC_MAX).contains(&n)).then_some(n)
    };
    if t == "byd_car" {
        if a == "lock" {
            return Ok(vec![c("lock", json!(true))]);
        }
        if a == "unlock" {
            return Ok(vec![c("unlock", json!(true))]);
        }
    }
    if t == "tcl_ac" {
        if a == "on" {
            let empty = value.map_or(true, |v| v.is_null() || v == "");
            if empty {
                return Ok(vec![c("power", json!(true))]);
            }
            return temp(value).map(|n| vec![c("power", json!(true)), c("temp", super::intents::num_value(n))]).ok_or_else(temp_err);
        }
        if a == "off" {
            return Ok(vec![c("power", json!(false))]);
        }
        if a == "set_temp" || a == "temp" {
            return temp(value).map(|n| vec![c("temp", super::intents::num_value(n))]).ok_or_else(temp_err);
        }
        if a == "temp_up" || a == "temp_down" {
            let cur = reads.get("ac_set_temp").map(|x| x.0).ok_or("current set temperature unknown")?;
            let n = (cur + if a == "temp_up" { 1.0 } else { -1.0 }).clamp(AC_MIN, AC_MAX);
            return Ok(vec![c("temp", super::intents::num_value(n))]);
        }
        if a == "mode" {
            let m = value.map(js_string).unwrap_or_default().to_lowercase();
            return if ["auto", "cool", "dehumidify", "fan", "heat"].contains(&m.as_str()) {
                Ok(vec![c("mode", json!(m))])
            } else {
                Err("mode must be auto, cool, dehumidify, fan or heat".into())
            };
        }
    }
    if t.starts_with("tuya_") {
        if a == "on" || a == "light_on" {
            return Ok(vec![c("switch_1", json!(true))]);
        }
        if a == "off" || a == "light_off" {
            return Ok(vec![c("switch_1", json!(false))]);
        }
    }
    if t == "bambu_printer" {
        if matches!(a.as_str(), "pause" | "resume" | "stop") {
            return Ok(vec![c(&a, json!(true))]);
        }
        if a == "on" || a == "light_on" {
            return Ok(vec![c("light", json!(true))]);
        }
        if a == "off" || a == "light_off" {
            return Ok(vec![c("light", json!(false))]);
        }
    }
    if t == "srne_controller" {
        if a == "on" {
            return Ok(vec![c("load", json!(true))]);
        }
        if a == "off" {
            return Ok(vec![c("load", json!(false))]);
        }
    }
    if t == "ecoflow_delta" && a == "setting" {
        let v = value.cloned().unwrap_or(Value::Null);
        let code = v.get("code").map(js_string).filter(|s| !s.is_empty());
        let Some(code) = code else { return Err("EcoFlow setting needs { code, value }".into()) };
        return Ok(vec![(code, v.get("value").cloned().unwrap_or(Value::Null))]);
    }
    Err(format!("\"{action}\" is not supported for {} ({t})", device.name))
}

/// The EcoFlow allow-list (AC output is never switchable from the dashboard / assistant).
fn check_ecoflow(cmds: &[(String, Value)]) -> Result<(), String> {
    if cmds.len() != 1 {
        return Err("Send exactly one EcoFlow command".into());
    }
    let (code, value) = &cmds[0];
    let range = |lo: f64, hi: f64| move |v: &Value| -> bool {
        let n = js_number(v);
        n.is_finite() && n >= lo && n <= hi
    };
    let as_bool = |v: &Value| matches!(v, Value::Bool(_)) || matches!(js_number(v), x if x == 0.0 || x == 1.0) || matches!(v.as_str(), Some("on" | "off" | "true" | "false"));
    let (field, ok): (&str, Box<dyn Fn(&Value) -> bool>) = match code.as_str() {
        "watthConfig" => ("bpPowerSoc", Box::new(range(5.0, 100.0))),
        "acChgCfg" => ("chgWatts", Box::new(range(200.0, 1200.0))),
        "upsConfig" => ("maxChgSoc", Box::new(range(50.0, 100.0))),
        "dsgCfg" => ("minDsgSoc", Box::new(range(0.0, 30.0))),
        "mpptCar" | "dcOutCfg" => ("enabled", Box::new(as_bool)),
        _ => return Err(format!("EcoFlow command '{code}' is not allowed from the dashboard")),
    };
    let raw = if value.is_object() { value.get(field).cloned().unwrap_or(Value::Null) } else { value.clone() };
    if raw.is_null() || !ok(&raw) {
        return Err(format!("Invalid value for EcoFlow '{code}'"));
    }
    Ok(())
}

fn risky_action(d: &Device, action: &str) -> bool {
    (d.kind == "byd_car" && action == "unlock") || (d.kind == "bambu_printer" && action == "stop") || d.kind == "ecoflow_delta"
}

fn confirm_summary(d: &Device, action: &str, value: Option<&Value>, opts: &ToolOpts) -> String {
    let n = &d.name;
    if action == "unlock" {
        return say(opts, &format!("destrancar {n}"), &format!("unlock {n}"));
    }
    if action == "stop" {
        return say(opts, &format!("cancelar a impressão em {n} (não dá para retomar)"), &format!("stop the print on {n} (it cannot be resumed)"));
    }
    if d.kind == "ecoflow_delta" {
        let j = value.map(|v| v.to_string()).unwrap_or_else(|| "undefined".into());
        return say(opts, &format!("mudar a configuração {j} de {n}"), &format!("change {n} setting {j}"));
    }
    let v = value.filter(|v| !v.is_null() && *v != "").map(js_string).unwrap_or_default();
    let at_pt = if v.is_empty() { String::new() } else { format!(" em {v} °C") };
    let at_en = if v.is_empty() { String::new() } else { format!(" at {v} °C") };
    let (pt, en) = match action {
        "on" => (format!("ligar {n}{at_pt}"), format!("turn on {n}{at_en}")),
        "off" => (format!("desligar {n}"), format!("turn off {n}")),
        "set_temp" => (format!("ajustar {n} para {v} °C"), format!("set {n} to {v} °C")),
        "temp_up" => (format!("subir a temperatura de {n}"), format!("raise {n}'s temperature")),
        "temp_down" => (format!("baixar a temperatura de {n}"), format!("lower {n}'s temperature")),
        "mode" => (format!("colocar {n} no modo {v}"), format!("set {n} to {v} mode")),
        "lock" => (format!("trancar {n}"), format!("lock {n}")),
        "pause" => (format!("pausar {n}"), format!("pause {n}")),
        "resume" => (format!("retomar {n}"), format!("resume {n}")),
        "light_on" => (format!("acender a luz de {n}"), format!("turn on {n}'s light")),
        "light_off" => (format!("apagar a luz de {n}"), format!("turn off {n}'s light")),
        other => return format!("{other} {n}"),
    };
    say(opts, &pt, &en)
}

fn cmds_json(cmds: &[(String, Value)]) -> Value {
    Value::Array(cmds.iter().map(|(c, v)| json!({"code": c, "value": v})).collect())
}

async fn device_command(deps: &ToolDeps, args: &Map<String, Value>, opts: &ToolOpts, confirmed: bool) -> Value {
    let action = arg(args, "action").to_lowercase();
    if action.is_empty() {
        return json!({"ok": false, "error": "action is required"});
    }
    let key = arg_or(args, "device", "deviceName");
    let device = match deps.find_device(&key, None) {
        Ok(d) => d,
        Err((e, c)) => {
            let mut r = obj(json!({"ok": false, "error": e}));
            if let Some(c) = c {
                r.insert("candidates".into(), Value::Array(c));
            }
            return Value::Object(r);
        }
    };
    let value = args.get("value");
    let cmds = match commands_for(&device, &action, value, &deps.reads(&device.id)) {
        Ok(c) => c,
        Err(e) => return json!({"ok": false, "device": ref_of(&device), "action": action, "error": e}),
    };
    if device.kind == "ecoflow_delta" {
        if let Err(e) = check_ecoflow(&cmds) {
            return json!({"ok": false, "device": ref_of(&device), "action": action, "error": e});
        }
    }
    if (risky_action(&device, &action) || opts.from_model) && !confirmed {
        let mut stored = obj(json!({"device": device.id, "action": action}));
        if let Some(v) = value {
            stored.insert("value".into(), v.clone());
        }
        return deps.needs_confirm("device_command", stored, confirm_summary(&device, &action, value, opts), opts.user.as_deref());
    }
    let who = "Assistant command";
    let meta = |dry: bool| {
        let mut m = obj(json!({"deviceId": device.id, "commands": cmds_json(&cmds), "userId": opts.user}));
        if dry {
            m.insert("dryRun".into(), json!(true));
        }
        Value::Object(m)
    };
    let (ok, error, dry) = if deps.dry_run {
        deps.audit(format!("{who}: {} (dry run)", device.name), meta(true), true);
        (true, None, true)
    } else {
        match deps.app.device_command(&device, &cmds).await {
            Ok(_) => {
                deps.audit(format!("{who}: {}", device.name), meta(false), true);
                (true, None, false)
            }
            Err((_, msg)) => {
                deps.audit(format!("{who} failed: {} — {msg}", device.name), meta(false), false);
                (false, Some(msg), false)
            }
        }
    };
    let temp_value = cmds.iter().find(|(c, _)| c == "temp").map(|(_, v)| v.clone());
    let mut r = obj(json!({"ok": ok, "device": ref_of(&device), "action": action, "commands": cmds_json(&cmds)}));
    if let Some(v) = temp_value.or_else(|| value.cloned()) {
        r.insert("value".into(), v);
    }
    if dry {
        r.insert("dryRun".into(), json!(true));
    }
    if let Some(e) = error {
        r.insert("error".into(), json!(e));
    }
    Value::Object(r)
}

/* ── get_state ───────────────────────────────────────────────────────── */

fn mv(d: &Device, metric: &str, r: &DeviceReading) -> Value {
    let mut m = obj(json!({"deviceId": d.id, "device": d.name, "type": d.kind, "metric": metric, "value": r.value, "ts": r.timestamp}));
    if let Some(u) = &r.unit {
        m.insert("unit".into(), json!(u));
    }
    Value::Object(m)
}

fn topic_values(deps: &ToolDeps, key: &str, device_id: Option<&str>) -> (Map<String, Value>, Map<String, Value>) {
    let Some(tp) = topic(key) else { return (Map::new(), Map::new()) };
    let latest = deps.app.store.latest_all(None).unwrap_or_default();
    let devices = deps.enabled_devices();
    let candidates: Vec<&Device> = match device_id {
        Some(id) => devices.iter().filter(|d| d.id == id).collect(),
        None => tp.types.iter().flat_map(|t| devices.iter().filter(move |d| d.kind == *t)).collect(),
    };
    let mut values = Map::new();
    let mut all = Map::new();
    for metric in tp.metrics {
        for d in &candidates {
            let Some(r) = latest.get(&d.id).and_then(|m| m.get(*metric)) else { continue };
            let v = mv(d, metric, r);
            all.entry(metric.to_string()).or_insert_with(|| json!([])).as_array_mut().unwrap().push(v.clone());
            values.entry(metric.to_string()).or_insert(v);
        }
        if device_id.is_none() {
            for d in &candidates {
                let prefix = format!("{metric}_");
                let per: Vec<(&String, &DeviceReading)> = latest
                    .get(&d.id)
                    .map(|m| m.iter().filter(|(k, _)| k.strip_prefix(&prefix).map_or(false, |n| !n.is_empty() && n.chars().all(|c| c.is_ascii_digit()))).collect())
                    .unwrap_or_default();
                if per.len() > 1 {
                    all.insert(metric.to_string(), Value::Array(per.iter().map(|(m, r)| mv(d, m, r)).collect()));
                }
            }
        }
    }
    (values, all)
}

fn active_alerts(deps: &ToolDeps, now: i64) -> Vec<String> {
    // Sisteminha and rentals alerts are not part of the open backend.
    let mut out: Vec<String> = deps
        .app
        .store
        .events_range(now - 24 * 3_600_000, now, 200)
        .unwrap_or_default()
        .into_iter()
        .filter(|e| e.kind == event_type::ACTION_FAILED || e.kind == event_type::DEVICE_OFFLINE)
        .map(|e| e.message)
        .collect();
    out.truncate(12);
    out
}

fn get_state(deps: &ToolDeps, args: &Map<String, Value>) -> Value {
    let now = deps.now();
    let scope = args.get("scope").filter(|v| !v.is_null()).map(js_string).unwrap_or_else(|| "all".into());
    let devices: Vec<Device> = deps.enabled_devices().into_iter().filter(|d| d.kind != "virtual" || d.id == "weather").collect();
    let has_device = args.get("device").map_or(false, |v| !v.is_null() && v != "" && v != false);

    if scope == "device" || (scope == "topic" && has_device) {
        let d = match deps.find_device(&arg_or(args, "device", "deviceName"), None) {
            Ok(d) => d,
            Err((e, _)) => return json!({"scope": scope, "values": {}, "error": e}),
        };
        let topic_key = args.get("topic").and_then(Value::as_str);
        if let Some(tp) = topic_key.and_then(topic).filter(|t| t.types.contains(&d.kind.as_str())) {
            let (values, all) = topic_values(deps, tp.key, Some(&d.id));
            return json!({"scope": "topic", "topic": tp.key, "values": values, "all": all, "device": ref_of(&d), "devices": [deps.status_line(&d, now)]});
        }
        let mut values = Map::new();
        if scope == "device" {
            for r in deps.latest_rows(&d.id) {
                values.insert(r.metric_name.clone(), mv(&d, &r.metric_name, &r));
            }
        }
        let mut out = obj(json!({"scope": if scope == "device" { "device" } else { "topic" }, "values": values, "device": ref_of(&d), "devices": [deps.status_line(&d, now)]}));
        if let Some(k) = topic_key {
            out.insert("topic".into(), json!(k));
        }
        return Value::Object(out);
    }

    if scope == "topic" {
        let key = arg(args, "topic");
        if topic(&key).is_none() {
            return json!({"scope": scope, "values": {}, "error": format!("unknown topic {key}")});
        }
        let (values, all) = topic_values(deps, &key, None);
        let mut out = obj(json!({"scope": scope, "topic": key, "values": values, "all": all}));
        if key == "ac" || key == "printer" {
            let tp = topic(&key).unwrap();
            let lines: Vec<Value> = devices.iter().filter(|d| tp.types.contains(&d.kind.as_str())).map(|d| deps.status_line(d, now)).collect();
            out.insert("devices".into(), Value::Array(lines));
        }
        return Value::Object(out);
    }

    if scope == "events" {
        let period = period_range(&args.get("period").filter(|v| !v.is_null()).map(js_string).unwrap_or_else(|| "24h".into()), now, &deps.tz);
        let (from, to) = (period["from"].as_i64().unwrap_or(0), period["to"].as_i64().unwrap_or(0));
        let evs: Vec<EventLog> = deps.app.store.events_range(from, to, 500).unwrap_or_default().into_iter().filter(|e| e.kind != event_type::SYSTEM_START).collect();
        let mut counts = Map::new();
        for e in &evs {
            let c = counts.entry(e.kind.clone()).or_insert(json!(0));
            *c = json!(c.as_i64().unwrap_or(0) + 1);
        }
        let mut out = obj(json!({"scope": scope, "values": {}, "counts": counts, "period": period}));
        if let Some(inv) = devices.iter().find(|d| d.kind == "felicity_inverter") {
            let h = deps.history_asc(&inv.id, "battery_soc", from, to, 5000);
            if let (Some(first), Some(last)) = (h.first(), h.last()) {
                let min = h.iter().map(|x| x.value).fold(f64::INFINITY, f64::min);
                let max = h.iter().map(|x| x.value).fold(f64::NEG_INFINITY, f64::max);
                out.insert("battery".into(), json!({"first": first.value, "last": last.value, "min": min, "max": max}));
            }
        }
        out.insert("events".into(), Value::Array(evs.iter().take(40).map(|e| json!({"ts": e.timestamp, "type": e.kind, "message": e.message})).collect()));
        return Value::Object(out);
    }

    if scope == "alerts" {
        return json!({"scope": scope, "values": {}, "alerts": active_alerts(deps, now)});
    }

    let mut values = Map::new();
    let mut add = |key: &str| {
        for (m, v) in topic_values(deps, key, None).0 {
            values.entry(m).or_insert(v);
        }
    };
    if scope == "all" || scope == "energy" {
        for k in ["battery", "solar", "consumption", "grid"] {
            add(k);
        }
    }
    if scope == "all" || scope == "water" {
        add("water_level");
        add("water_quality");
    }
    if scope == "all" || scope == "car" {
        add("car");
    }
    let pick = |pred: &dyn Fn(&Device) -> bool| -> Value { Value::Array(devices.iter().filter(|d| pred(d)).map(|d| deps.status_line(d, now)).collect()) };
    let ar_ac = regex::Regex::new(r"(?i)\b(ar|ac)\b").expect("regex");
    let lines = match scope.as_str() {
        "climate" => Some(pick(&|d| d.kind == "tcl_ac" || (d.kind.starts_with("tuya_") && ar_ac.is_match(&d.name)))),
        "cameras" => Some(pick(&|d| is_camera(&d.kind))),
        "printer" => Some(pick(&|d| d.kind == "bambu_printer")),
        "car" => Some(pick(&|d| d.kind == "byd_car")),
        "all" => Some(pick(&|d| d.kind != "virtual")),
        _ => None,
    };
    let mut out = obj(json!({"scope": scope, "values": values}));
    if let Some(l) = lines {
        out.insert("devices".into(), l);
    }
    if scope == "all" {
        out.insert("alerts".into(), json!(active_alerts(deps, now)));
    }
    Value::Object(out)
}

/* ── query_history ───────────────────────────────────────────────────── */

const SOLAR_MAX_GAP_MS: i64 = 30 * 60_000;

fn query_history(deps: &ToolDeps, args: &Map<String, Value>) -> Value {
    let now = deps.now();
    let tp = args.get("topic").and_then(Value::as_str).and_then(topic);
    let metric = match args.get("metric").filter(|v| !v.is_null()) {
        Some(v) => js_string(v),
        None => tp.map(|t| t.metrics[0].to_string()).unwrap_or_default(),
    };
    if metric.is_empty() {
        return json!({"error": "metric or topic is required"});
    }
    let stat = args.get("stat").filter(|v| !v.is_null()).map(js_string).unwrap_or_else(|| "max".into());
    let period = period_range(&args.get("period").filter(|v| !v.is_null()).map(js_string).unwrap_or_else(|| "today".into()), now, &deps.tz);
    let (from, to) = (period["from"].as_i64().unwrap_or(0), period["to"].as_i64().unwrap_or(0));
    let has_device = args.get("device").map_or(false, |v| !v.is_null() && v != "");
    if stat == "energy" && metric == "pv_power" && !has_device {
        return solar_energy(deps, period, now);
    }
    let device = if has_device {
        match deps.find_device(&arg(args, "device"), None) {
            Ok(d) => Some(d),
            Err((e, _)) => return json!({"metric": metric, "stat": stat, "period": period, "samples": 0, "error": e}),
        }
    } else {
        let latest = deps.app.store.latest_all(None).unwrap_or_default();
        let types: Vec<&str> = tp.map(|t| t.types.to_vec()).unwrap_or_default();
        let rank = |k: &str| (types.iter().position(|t| *t == k).map_or(-1, |i| i as i64) + 99) % 100;
        let mut cands: Vec<Device> = deps.enabled_devices().into_iter().filter(|d| latest.get(&d.id).map_or(false, |m| m.contains_key(&metric))).collect();
        cands.sort_by_key(|d| rank(&d.kind));
        cands.into_iter().next()
    };
    let Some(device) = device else {
        return json!({"metric": metric, "stat": stat, "period": period, "samples": 0, "error": format!("no device reports {}", metric_label(&metric))});
    };
    if stat == "energy" {
        let (wh, samples) = deps.sum_energy_since(&device.id, &metric, from, 10 * 60_000, to);
        let mut r = obj(json!({"metric": metric, "device": ref_of(&device), "period": period, "stat": stat, "unit": "kWh", "samples": samples}));
        if samples > 0 {
            r.insert("value".into(), json!(wh / 1000.0));
        }
        return Value::Object(r);
    }
    let h = deps.history_asc(&device.id, &metric, from, to, 20_000);
    let Some(first) = h.first() else { return json!({"metric": metric, "device": ref_of(&device), "period": period, "stat": stat, "samples": 0}) };
    let (mut min, mut max, mut sum) = (first, first, 0.0);
    for r in &h {
        if r.value < min.value {
            min = r;
        }
        if r.value > max.value {
            max = r;
        }
        sum += r.value;
    }
    let last = h.last().unwrap();
    let avg = sum / h.len() as f64;
    let chosen = match stat.as_str() {
        "min" => min,
        "now" => last,
        _ => max,
    };
    let mut r = obj(json!({
        "metric": metric, "device": ref_of(&device), "period": period, "stat": stat,
        "value": if stat == "avg" { avg } else { chosen.value },
        "now": last.value, "min": min.value, "max": max.value, "avg": avg, "samples": h.len(),
    }));
    if stat != "avg" {
        r.insert("at".into(), json!(chosen.timestamp));
    }
    if let Some(u) = &last.unit {
        r.insert("unit".into(), json!(u));
    }
    Value::Object(r)
}

/// Solar energy for a window: every panel source (not the EcoFlow, whose "PV" is the SRNE's output).
fn solar_energy(deps: &ToolDeps, period: Value, now: i64) -> Value {
    let (from, to) = (period["from"].as_i64().unwrap_or(0), period["to"].as_i64().unwrap_or(0));
    let latest = deps.app.store.latest_all(None).unwrap_or_default();
    let sources: Vec<Device> = deps
        .enabled_devices()
        .into_iter()
        .filter(|d| d.kind != "ecoflow_delta" && latest.get(&d.id).map_or(false, |m| m.contains_key("pv_power")))
        .collect();
    if sources.is_empty() {
        return json!({"metric": "pv_power", "stat": "energy", "period": period, "samples": 0, "error": "no device reports solar power"});
    }
    let (mut wh, mut samples) = (0.0, 0i64);
    let mut parts = vec![];
    for d in &sources {
        let (e, n) = deps.sum_energy_since(&d.id, "pv_power", from, SOLAR_MAX_GAP_MS, to);
        if n == 0 {
            continue;
        }
        wh += e;
        samples += n;
        parts.push(json!({"device": d.name, "kWh": (e / 100.0).round() / 10.0}));
    }
    let mut r = obj(json!({"metric": "pv_power", "stat": "energy", "period": period, "samples": samples, "unit": "kWh"}));
    if samples > 0 {
        r.insert("value".into(), json!(wh / 1000.0));
    }
    if sources.len() == 1 {
        r.insert("device".into(), ref_of(&sources[0]));
    }
    if parts.len() > 1 {
        r.insert("parts".into(), Value::Array(parts));
    }
    if period["label"] == "today" {
        if let Some(x) = solar_forecast_kwh(deps, &local_date(now, &deps.tz)) {
            r.insert("expectedKwh".into(), json!(x));
        }
    }
    Value::Object(r)
}

/* ── forecast ────────────────────────────────────────────────────────── */

fn latest_cache(deps: &ToolDeps, kind: &str) -> Option<Value> {
    deps.forecast_rows(kind).iter().rev().find_map(|r| serde_json::from_str(r).ok())
}

/// Forecast.Solar's expected generation for a local date (kWh): the newest cache row that has it.
fn solar_forecast_kwh(deps: &ToolDeps, date: &str) -> Option<f64> {
    deps.forecast_rows("solar").iter().rev().find_map(|r| {
        let v: Value = serde_json::from_str(r).ok()?;
        let wh = v.get("watt_hours_day")?.get(date)?.as_f64()?;
        Some((wh / 100.0).round() / 10.0)
    })
}

fn forecast_tool(deps: &ToolDeps, args: &Map<String, Value>) -> Value {
    let now = deps.now();
    let day = match args.get("day").and_then(Value::as_str) {
        Some("today") => "today",
        Some("day_after") => "day_after",
        _ => "tomorrow",
    };
    let offset = match day {
        "today" => 0,
        "tomorrow" => 1,
        _ => 2,
    };
    let date = local_date(start_of_day(now, &deps.tz) + (offset * 24 + 12) * 3_600_000, &deps.tz);
    let mut r = obj(json!({"day": day, "date": date}));
    if let Some(s) = solar_forecast_kwh(deps, &date) {
        r.insert("solarKwh".into(), json!(s));
    }
    let w = latest_cache(deps, "weather");
    let daily = w.as_ref().and_then(|w| w.get("daily"));
    let i = daily.and_then(|d| d.get("time")).and_then(Value::as_array).and_then(|t| t.iter().position(|x| x == &json!(date)));
    if let (Some(i), Some(daily)) = (i, daily) {
        let at = |k: &str| daily.get(k).and_then(Value::as_array).and_then(|a| a.get(i)).and_then(Value::as_f64);
        let mut put = |k: &str, v: Option<f64>| {
            if let Some(v) = v {
                r.insert(k.into(), json!(v));
            }
        };
        put("rainProbMax", at("precipitation_probability_max"));
        put("rainMm", at("precipitation_sum"));
        put("weatherCode", at("weathercode").or_else(|| at("weather_code")));
        put("tempMax", at("temperature_2m_max"));
        put("tempMin", at("temperature_2m_min"));
        let sunrise = daily.get("sunrise").and_then(|a| a.get(i)).and_then(Value::as_str).map(str::to_string);
        let sunset = daily.get("sunset").and_then(|a| a.get(i)).and_then(Value::as_str).map(str::to_string);
        if let Some(s) = &sunrise {
            r.insert("sunrise".into(), json!(s));
        }
        if let Some(s) = &sunset {
            r.insert("sunset".into(), json!(s));
        }
        let hourly = w.as_ref().and_then(|w| w.get("hourly"));
        let times = hourly.and_then(|h| h.get("time")).and_then(Value::as_array);
        let cc = hourly.and_then(|h| h.get("cloud_cover")).and_then(Value::as_array);
        if let (Some(times), Some(cc)) = (times, cc) {
            let from = sunrise.unwrap_or_else(|| format!("{date}T06:00"));
            let to = sunset.unwrap_or_else(|| format!("{date}T18:00"));
            let vals: Vec<f64> = times
                .iter()
                .enumerate()
                .filter_map(|(k, t)| {
                    let t = t.as_str()?;
                    let v = cc.get(k)?.as_f64()?;
                    (t >= from.as_str() && t <= to.as_str()).then_some(v)
                })
                .collect();
            if !vals.is_empty() {
                r.insert("cloudCover".into(), json!((vals.iter().sum::<f64>() / vals.len() as f64 + 0.5).floor()));
            }
        }
    }
    if !r.contains_key("solarKwh") && i.is_none() {
        let has_cache = !deps.forecast_rows("solar").is_empty() || !deps.forecast_rows("weather").is_empty();
        r.insert("error".into(), json!(if has_cache { "no forecast cached for that day" } else { "forecast not available" }));
    }
    Value::Object(r)
}

/* ── library ─────────────────────────────────────────────────────────── */

fn library(_deps: &ToolDeps, args: &Map<String, Value>) -> Value {
    // The manual library (manuals, code tables, search index) is a separate module of the
    // open backend; the assistant answers like the original does when the library is absent.
    json!({"query": arg(args, "query"), "hits": [], "error": "manual library not available"})
}

/* ── cameras ─────────────────────────────────────────────────────────── */

fn cameras(deps: &ToolDeps, args: &Map<String, Value>) -> Value {
    let now = deps.now();
    let op = args.get("op").filter(|v| !v.is_null()).map(js_string).unwrap_or_else(|| "list".into());
    let cams: Vec<Device> = deps.enabled_devices().into_iter().filter(|d| is_camera(&d.kind)).collect();
    let period_arg = args.get("period").filter(|v| !v.is_null()).map(js_string).unwrap_or_else(|| "today".into());
    match op.as_str() {
        "count" => {
            let metric = args.get("metric").filter(|v| !v.is_null()).map(js_string).unwrap_or_else(|| "egg_count".into());
            let period = period_range(&period_arg, now, &deps.tz);
            let (from, to) = (period["from"].as_i64().unwrap_or(0), period["to"].as_i64().unwrap_or(0));
            // No camera-counter definitions in the open backend: cameras that report the metric.
            let ids: Vec<String> = cams.iter().filter(|d| deps.latest_rows(&d.id).iter().any(|r| r.metric_name == metric)).map(|d| d.id.clone()).collect();
            let counts: Vec<Value> = ids
                .iter()
                .map(|id| {
                    let name = deps.app.device_name(id).unwrap_or_else(|| id.clone());
                    let h = deps.history_asc(id, &metric, from, to, 5000);
                    let mut c = obj(json!({"deviceId": id, "device": name}));
                    if let Some(last) = h.last() {
                        c.insert("value".into(), json!(last.value));
                        c.insert("at".into(), json!(last.timestamp));
                        c.insert("max".into(), json!(h.iter().map(|x| x.value).fold(f64::NEG_INFINITY, f64::max)));
                    }
                    Value::Object(c)
                })
                .collect();
            json!({"op": "count", "metric": metric, "counts": counts})
        }
        "events" => {
            let period = period_range(&period_arg, now, &deps.tz);
            let (from, to) = (period["from"].as_i64().unwrap_or(0), period["to"].as_i64().unwrap_or(0));
            let evs: Vec<Value> = deps
                .app
                .store
                .events_range(from, to, 500)
                .unwrap_or_default()
                .into_iter()
                .filter(|e| e.kind == event_type::CAMERA_EVENT)
                .take(30)
                .map(|e| json!({"ts": e.timestamp, "type": e.kind, "message": e.message}))
                .collect();
            json!({"op": "events", "events": evs})
        }
        "snapshot" => {
            let key = match args.get("camera").filter(|v| !v.is_null()) {
                Some(v) => js_string(v),
                None => arg_or(args, "device", "deviceName"),
            };
            let pred = |t: &str| is_camera(t) || t == "bambu_printer";
            match deps.find_device(&key, Some(&pred)) {
                Ok(d) => json!({"op": "snapshot", "device": ref_of(&d), "snapshotUrl": format!("/api/cameras/{}/snapshot.jpg", d.id)}),
                Err((e, _)) => json!({"op": "snapshot", "error": e, "cameras": cams.iter().map(ref_of).collect::<Vec<_>>()}),
            }
        }
        _ => json!({"op": "list", "cameras": cams.iter().map(ref_of).collect::<Vec<_>>()}),
    }
}

/* ── rules ───────────────────────────────────────────────────────────── */

fn condition_text(c: &Value, name: &dyn Fn(&str) -> String) -> String {
    if let Some(logic) = c.get("logic").and_then(Value::as_str) {
        let parts: Vec<String> = c.get("conditions").and_then(Value::as_array).map(|a| a.iter().map(|x| condition_text(x, name)).collect()).unwrap_or_default();
        return parts.join(&format!(" {logic} "));
    }
    let s = |k: &str| c.get(k).map(js_string).unwrap_or_else(|| "undefined".into());
    match c.get("type").and_then(Value::as_str) {
        Some("time") => format!("between {} and {}", s("after"), s("before")),
        Some("stale") => format!("{} sends no data for {} min", name(&s("deviceId")), s("staleMinutes")),
        Some("change") => {
            let dir = s("direction");
            format!("{} {} changes{}", name(&s("deviceId")), metric_label(&s("metricName")), if dir != "any" { format!(" {dir}") } else { String::new() })
        }
        _ => format!("{} {} {} {}", name(&s("deviceId")), metric_label(&s("metricName")), s("operator"), s("value")),
    }
}

fn action_text(a: &Value, name: &dyn Fn(&str) -> String) -> String {
    match a.get("type").and_then(Value::as_str).unwrap_or("") {
        "telegram_message" => "send a Telegram message".into(),
        "tcl_set_state" => format!(
            "set {} {}",
            name(a.get("targetDeviceId").and_then(Value::as_str).unwrap_or("")),
            ac_action_text(a.get("payload").unwrap_or(&Value::Null))
        ),
        "tuya_set_state" => {
            let v = a.get("payload").and_then(|p| p.get("value"));
            let off = v == Some(&json!(false)) || v.and_then(Value::as_f64) == Some(0.0);
            format!("switch {} {}", name(a.get("targetDeviceId").and_then(Value::as_str).unwrap_or("")), if off { "off" } else { "on" })
        }
        "bambu_command" => format!("printer {}", a.get("payload").and_then(|p| p.get("command")).map(js_string).unwrap_or_default()),
        "ecoflow_set_quota" => "change an EcoFlow setting".into(),
        "webhook" => "call a webhook".into(),
        _ => "log an event".into(),
    }
}

/// An AC rule step (`tcl_set_state`) in words: "ON · Cool · 24°C · fan Auto" or "OFF".
pub fn ac_action_text(payload: &Value) -> String {
    let cmds = rules::commands_of(payload).unwrap_or_default();
    let truthy = |v: &Value| v == &json!(true) || v.as_f64() == Some(1.0) || matches!(v.as_str().map(str::to_lowercase).as_deref(), Some("1" | "true" | "on"));
    let num = |v: &Value| v.as_f64().or_else(|| v.as_str().and_then(|s| s.trim().parse::<f64>().ok()));
    const MODES: [(&str, &str); 5] = [("auto", "Auto"), ("cool", "Cool"), ("dehumidify", "Dry"), ("fan", "Fan"), ("heat", "Heat")];
    let fan_name = |v: &Value| -> Option<&'static str> {
        let key = match num(v) {
            Some(n) => match n.round() as i64 { 0 => "auto", 1 | 2 => "low", 3 | 4 => "mid", 5 => "high", 6 => "turbo", _ => return None },
            None => match v.as_str()?.to_lowercase().as_str() { "auto" => "auto", "low" => "low", "mid" | "medium" => "mid", "high" => "high", "turbo" => "turbo", _ => return None },
        };
        Some(match key { "auto" => "Auto", "low" => "Low", "mid" => "Medium", "high" => "High", _ => "Turbo" })
    };
    let (mut power, mut temp, mut mode, mut fan) = (true, None, None, None);
    for (code, v) in &cmds {
        match code.to_lowercase().as_str() {
            "power" | "powerswitch" | "switch" | "switch_1" | "on" | "ac_power" => power = truthy(v),
            "temp" | "temperature" | "target_temp" | "targettemperature" | "set_temp" | "settemp" | "ac_set_temp" => {
                temp = num(v).map(|n| (n.round() as i64).clamp(16, 31))
            }
            "mode" | "workmode" | "ac_mode" => {
                mode = match num(v) {
                    Some(n) => MODES.get(n.round() as usize).map(|m| m.1),
                    None => v.as_str().and_then(|s| MODES.iter().find(|m| m.0 == s.to_lowercase()).map(|m| m.1)),
                }
            }
            "fan" | "fanspeed" | "fan_speed" | "windspeed" | "ac_fan" => fan = fan_name(v),
            _ => {}
        }
    }
    if !power {
        return "OFF".into();
    }
    let mut parts = vec!["ON".to_string()];
    parts.extend(mode.map(String::from));
    parts.extend(temp.map(|t| format!("{t}°C")));
    parts.extend(fan.map(|f| format!("fan {f}")));
    parts.join(" · ")
}

#[cfg(test)]
mod ac_action_text_tests {
    use super::*;

    #[test]
    fn describes_an_ac_rule_step() {
        let on = json!({"commands":[{"code":"power","value":true},{"code":"mode","value":"cool"},{"code":"temp","value":24},{"code":"fan","value":"auto"}]});
        assert_eq!(ac_action_text(&on), "ON · Cool · 24°C · fan Auto");
        assert_eq!(ac_action_text(&json!({"commands":[{"code":"power","value":false}]})), "OFF");
        assert_eq!(ac_action_text(&json!({"code":"ac_mode","value":4})), "ON · Heat");
        let rule_action = json!({"type":"tcl_set_state","targetDeviceId":"ac","payload":on});
        assert_eq!(action_text(&rule_action, &|_| "Office AC".to_string()), "set Office AC ON · Cool · 24°C · fan Auto");
    }
}

pub fn rule_summary(rule: &Rule, name: &dyn Fn(&str) -> String) -> String {
    let actions: Vec<String> = rule.actions.as_array().map(|a| a.iter().map(|x| action_text(x, name)).collect()).unwrap_or_default();
    format!("when {} → {}", condition_text(&rule.condition, name), if actions.is_empty() { "nothing".into() } else { actions.join(", ") })
}

fn find_rule(all: &[Rule], key: &str) -> Result<Rule, String> {
    let k = key.trim();
    if k.is_empty() {
        return Err("rule name is required".into());
    }
    if let Some(r) = all.iter().find(|r| r.id == k) {
        return Ok(r.clone());
    }
    let fk = fold(k);
    let exact: Vec<&Rule> = all.iter().filter(|r| fold(&r.name) == fk).collect();
    if exact.len() == 1 {
        return Ok(exact[0].clone());
    }
    let words: Vec<&str> = fk.split(' ').filter(|w| w.chars().count() > 1).collect();
    let mut scored: Vec<&Rule> = all
        .iter()
        .filter(|r| {
            let n = fold(&r.name);
            words.iter().filter(|w| n.contains(*w) || n.contains(w.strip_suffix('s').unwrap_or(w))).count() == words.len()
        })
        .collect();
    scored.sort_by_key(|r| r.name.chars().count());
    match scored.len() {
        1 => Ok(scored[0].clone()),
        0 => Err(format!("no rule matching \"{k}\"")),
        n => Err(format!("\"{k}\" matches {n} rules: {}", scored.iter().take(4).map(|r| r.name.as_str()).collect::<Vec<_>>().join(", "))),
    }
}

async fn rules_tool(deps: &ToolDeps, args: &Map<String, Value>, opts: &ToolOpts, confirmed: bool) -> Value {
    let op = args.get("op").filter(|v| !v.is_null()).map(js_string).unwrap_or_else(|| "list".into());
    let app = deps.app.clone();
    let name = |id: &str| app.device_name(id).unwrap_or_else(|| id.to_string());
    let line = |r: &Rule| {
        let mut m = obj(json!({"id": r.id, "name": r.name, "enabled": r.enabled, "summary": rule_summary(r, &name)}));
        if let Some(t) = r.last_triggered {
            m.insert("lastTriggered".into(), json!(t));
        }
        Value::Object(m)
    };
    let all = deps.app.store.rules().unwrap_or_default();
    let user = opts.user.as_deref();
    let origin = || json!(opts.user);
    if op == "list" {
        let enabled_only = args.get("filter").and_then(Value::as_str) == Some("enabled");
        return json!({"op": op, "rules": all.iter().filter(|r| !enabled_only || r.enabled).map(line).collect::<Vec<_>>()});
    }
    if op == "create" {
        let body = args.get("rule").cloned().unwrap_or(json!({}));
        let rule_name = body.get("name").and_then(Value::as_str).filter(|s| !s.is_empty());
        if rule_name.is_none() || body.get("condition").map_or(true, Value::is_null) || !body.get("actions").map_or(false, Value::is_array) {
            return json!({"op": op, "error": "a new rule needs name, condition and actions"});
        }
        if let Some(e) = rules::validate_rule_body(&body) {
            return json!({"op": op, "error": e});
        }
        let rule_name = rule_name.unwrap().to_string();
        if !confirmed {
            return deps.needs_confirm("rules", obj(json!({"op": op, "rule": body})), say(opts, &format!("criar a automação \"{rule_name}\""), &format!("create automation \"{rule_name}\"")), user);
        }
        let rule = Rule {
            id: uuid::Uuid::new_v4().to_string(),
            name: rule_name,
            description: body.get("description").and_then(Value::as_str).map(str::to_string),
            condition: body["condition"].clone(),
            actions: body["actions"].clone(),
            enabled: body.get("enabled").and_then(Value::as_bool).unwrap_or(true),
            cooldown_ms: body.get("cooldownMs").and_then(Value::as_i64).unwrap_or(300_000),
            last_triggered: None,
            on_failure: None,
            on_failure_policy: None,
            retry_after_ms: None,
        };
        if let Err(e) = deps.app.store.upsert_rule(&rule) {
            return json!({"error": e.to_string()});
        }
        deps.audit(format!("Assistant created rule: {}", rule.name), json!({"ruleId": rule.id, "userId": origin()}), true);
        return json!({"op": op, "ok": true, "rule": line(&rule)});
    }
    let key = match args.get("rule").filter(|v| !v.is_null()) {
        Some(v) => js_string(v),
        None => arg(args, "id"),
    };
    let rule = match find_rule(&all, &key) {
        Ok(r) => r,
        Err(e) => return json!({"op": op, "error": e}),
    };
    match op.as_str() {
        "explain" => json!({"op": op, "rule": line(&rule)}),
        "enable" | "disable" => {
            if opts.from_model && !confirmed {
                let (pt, en) = (if op == "enable" { "ativar" } else { "desativar" }, op.as_str());
                return deps.needs_confirm("rules", obj(json!({"op": op, "rule": rule.id})), say(opts, &format!("{pt} a automação \"{}\"", rule.name), &format!("{en} automation \"{}\"", rule.name)), user);
            }
            let mut updated = rule.clone();
            updated.enabled = op == "enable";
            if let Err(e) = deps.app.store.upsert_rule(&updated) {
                return json!({"error": e.to_string()});
            }
            deps.audit(format!("Assistant {op}d rule: {}", rule.name), json!({"ruleId": rule.id, "userId": origin()}), true);
            json!({"op": op, "ok": true, "rule": line(&updated)})
        }
        "test" => {
            let latest = to_latest(&deps.app.store.latest_all(None).unwrap_or_default());
            let ok = rules::evaluate(&rule.condition, &latest, None, &deps.tz, deps.now());
            json!({"op": op, "ok": ok, "rule": line(&rule)})
        }
        "delete" => {
            if !confirmed {
                return deps.needs_confirm("rules", obj(json!({"op": op, "rule": rule.id})), say(opts, &format!("apagar a automação \"{}\"", rule.name), &format!("delete automation \"{}\"", rule.name)), user);
            }
            if let Err(e) = deps.app.store.delete_rule(&rule.id) {
                return json!({"error": e.to_string()});
            }
            deps.audit(format!("Assistant deleted rule: {}", rule.name), json!({"ruleId": rule.id, "userId": origin()}), true);
            json!({"op": op, "ok": true, "rule": line(&rule)})
        }
        "trigger" => {
            if !confirmed {
                return deps.needs_confirm("rules", obj(json!({"op": op, "rule": rule.id})), say(opts, &format!("executar a automação \"{}\" agora", rule.name), &format!("run automation \"{}\" now", rule.name)), user);
            }
            if deps.dry_run {
                deps.audit(format!("Assistant triggered rule (dry run): {}", rule.name), json!({"ruleId": rule.id, "userId": origin(), "dryRun": true}), true);
                let results: Vec<Value> = rule.actions.as_array().map(|a| a.iter().map(|x| json!({"type": x.get("type").cloned().unwrap_or(Value::Null), "ok": true})).collect()).unwrap_or_default();
                return json!({"op": op, "ok": true, "dryRun": true, "rule": line(&rule), "results": results});
            }
            let all_latest = deps.app.store.latest_all(None).unwrap_or_default();
            let latest = to_latest(&all_latest);
            let mut context = rules::condition_context(&rule.condition, &latest, None);
            if let Some(c) = context.as_mut() {
                if let Some(id) = c.device_id.clone() {
                    c.device = Some(name(&id));
                    if let (Some(m), Some(v), Some(ts)) = (c.metric.clone(), c.value, c.timestamp) {
                        if rules::has_change_condition(&rule.condition) {
                            if let Ok(Some(prev)) = deps.app.store.previous_reading(&id, &m, ts) {
                                c.previous = Some(prev.value);
                                c.delta = Some(v - prev.value);
                            }
                        }
                    }
                }
            }
            let executor = deps.app.executor();
            let emit_app = deps.app.clone();
            let emit = move |e: EventLog| emit_app.emit_event(e);
            let run = rules::run_rule_actions(&rule, &executor, rules::RunOptions { is_conflicted: None, emit: Some(&emit), now: now_ms(), context, skip_steps: None }).await;
            deps.audit(format!("Assistant triggered rule: {}", rule.name), json!({"ruleId": rule.id, "userId": origin()}), !run.any_failed);
            let results: Vec<Value> = run
                .results
                .iter()
                .map(|r| {
                    let mut m = obj(json!({"type": r.kind, "ok": r.outcome != "failed"}));
                    if let Some(e) = &r.error {
                        m.insert("error".into(), json!(e));
                    }
                    Value::Object(m)
                })
                .collect();
            json!({"op": op, "ok": !run.any_failed, "rule": line(&rule), "results": results})
        }
        "update" => {
            let patch = args.get("patch").cloned().unwrap_or(json!({}));
            if let Some(e) = rules::validate_rule_body(&patch) {
                return json!({"op": op, "error": e});
            }
            if !confirmed {
                return deps.needs_confirm("rules", obj(json!({"op": op, "rule": rule.id, "patch": patch})), say(opts, &format!("alterar a automação \"{}\"", rule.name), &format!("change automation \"{}\"", rule.name)), user);
            }
            let mut merged = serde_json::to_value(&rule).unwrap_or(json!({}));
            if let (Some(m), Some(p)) = (merged.as_object_mut(), patch.as_object()) {
                for (k, v) in p {
                    m.insert(k.clone(), v.clone());
                }
                m.insert("id".into(), json!(rule.id));
            }
            let updated: Rule = match serde_json::from_value(merged) {
                Ok(r) => r,
                Err(e) => return json!({"op": op, "error": e.to_string()}),
            };
            if let Err(e) = deps.app.store.upsert_rule(&updated) {
                return json!({"error": e.to_string()});
            }
            deps.audit(format!("Assistant updated rule: {}", rule.name), json!({"ruleId": rule.id, "userId": origin()}), true);
            json!({"op": op, "ok": true, "rule": line(&updated)})
        }
        _ => json!({"op": op, "error": format!("unknown op {op}")}),
    }
}

/* ── telegram_send ───────────────────────────────────────────────────── */

fn chat_ids(v: Option<&String>) -> Vec<String> {
    let mut out: Vec<String> = vec![];
    for s in v.map(String::as_str).unwrap_or("").split(|c: char| c.is_whitespace() || c == ',' || c == ';') {
        let s = s.trim();
        let digits = s.strip_prefix('-').unwrap_or(s);
        if !digits.is_empty() && digits.chars().all(|c| c.is_ascii_digit()) && !out.iter().any(|x| x == s) {
            out.push(s.to_string());
        }
    }
    out
}

async fn send_to_telegram(deps: &ToolDeps, text: &str, cam: Option<&Device>, user: Option<&str>) -> Result<(String, bool), String> {
    let s = deps.app.store.settings().unwrap_or_default();
    let token = s.get("telegram_bot_token").filter(|t| !t.is_empty()).ok_or("Telegram bot token not configured")?;
    let chat = chat_ids(s.get("telegram_chat_id"))
        .into_iter()
        .next()
        .or_else(|| chat_ids(s.get("telegram_allowed_chat_ids")).into_iter().next())
        .ok_or("No Telegram chat configured — set telegram_chat_id")?;
    let mut meta = obj(json!({"source": "assistant", "channel": "telegram", "chatId": chat, "userId": user}));
    if let Some(c) = cam {
        // Camera pictures come from the cameras module, which this build does not have.
        meta.insert("cameraDeviceId".into(), json!(c.id));
        deps.audit(format!("Telegram photo failed: {} — camera snapshots are not available", c.name), Value::Object(meta), false);
        return Err("camera snapshot failed: camera snapshots are not available".into());
    }
    meta.insert("text".into(), json!(text.chars().take(200).collect::<String>()));
    let http = deps.app.ext.get::<super::Clients>().short.clone();
    if let Err(e) = crate::app::send_telegram(&http, token, &chat, text).await {
        let m = e.to_string();
        let msg = if m.starts_with("Telegram API error") { m } else { format!("Telegram: {m}") };
        deps.audit(format!("Telegram message failed — {msg}"), Value::Object(meta), false);
        return Err(msg);
    }
    deps.audit("Telegram message sent".into(), Value::Object(meta), true);
    Ok((chat, false))
}

async fn telegram_send(deps: &ToolDeps, args: &Map<String, Value>, opts: &ToolOpts, confirmed: bool) -> Value {
    let text: String = arg_or(args, "text", "message").trim().chars().take(3500).collect();
    let cam_key = match args.get("camera").filter(|v| !v.is_null()) {
        Some(v) => js_string(v),
        None => arg(args, "cameraDeviceId"),
    };
    let mut cam: Option<Device> = None;
    if !cam_key.trim().is_empty() {
        match deps.find_device(&cam_key, Some(&can_snapshot)) {
            Ok(d) => cam = Some(d),
            Err((e, _)) => return json!({"ok": false, "error": e}),
        }
    }
    if text.is_empty() && cam.is_none() {
        return json!({"ok": false, "error": say(opts, "nada para enviar", "nothing to send")});
    }
    if !confirmed {
        let quoted: String = if text.chars().count() > 120 { text.chars().take(117).collect::<String>() + "…" } else { text.clone() };
        let summary = match &cam {
            Some(c) => {
                let q = if quoted.is_empty() { String::new() } else { format!(": \"{quoted}\"") };
                say(opts, &format!("enviar a foto de {} para o Telegram{q}", c.name), &format!("send the {} picture to Telegram{q}", c.name))
            }
            None => say(opts, &format!("enviar para o Telegram: \"{quoted}\""), &format!("send to Telegram: \"{quoted}\"")),
        };
        let mut stored = Map::new();
        if !text.is_empty() {
            stored.insert("text".into(), json!(text));
        }
        if let Some(c) = &cam {
            stored.insert("camera".into(), json!(c.id));
        }
        return deps.needs_confirm("telegram_send", stored, summary, opts.user.as_deref());
    }
    let mut r = Map::new();
    if deps.app.is_demo() {
        // A demo never messages anyone.
        r.insert("ok".into(), json!(true));
        r.insert("dryRun".into(), json!(true));
        r.insert("photo".into(), json!(cam.is_some()));
    } else {
        match send_to_telegram(deps, &text, cam.as_ref(), opts.user.as_deref()).await {
            Ok((chat, photo)) => {
                r.insert("ok".into(), json!(true));
                r.insert("chatId".into(), json!(chat));
                r.insert("photo".into(), json!(photo));
            }
            Err(e) => {
                r.insert("ok".into(), json!(false));
                r.insert("error".into(), json!(e));
            }
        }
    }
    if !text.is_empty() && r["ok"] == json!(true) {
        r.insert("text".into(), json!(text));
    }
    if let Some(c) = &cam {
        r.insert("camera".into(), ref_of(c));
    }
    Value::Object(r)
}

/* ── dispatcher ──────────────────────────────────────────────────────── */

pub async fn execute_tool(deps: &ToolDeps, name: &str, raw: &Map<String, Value>, opts: &ToolOpts) -> Value {
    let mut args = raw.clone();
    let mut confirmed = false;
    if let Some(token) = &opts.confirm_token {
        match deps.confirm.consume(token, name, opts.user.as_deref()) {
            Some(stored) => {
                args = stored;
                confirmed = true;
            }
            None => return json!({"error": "confirmation expired or invalid — ask again"}),
        }
    }
    match name {
        "device_command" => device_command(deps, &args, opts, confirmed).await,
        "get_state" => get_state(deps, &args),
        "query_history" => query_history(deps, &args),
        "library" => library(deps, &args),
        "cameras" => cameras(deps, &args),
        "rules" => rules_tool(deps, &args, opts, confirmed).await,
        // The Sisteminha farm planner and the rentals ledger are not part of the open backend.
        "sisteminha" => json!({"op": args.get("op").filter(|v| !v.is_null()).map(js_string).unwrap_or_else(|| "summary".into()), "error": "Sisteminha is not available"}),
        "rentals" => json!({"op": args.get("op").filter(|v| !v.is_null()).map(js_string).unwrap_or_else(|| "status".into()), "error": "rentals are not available"}),
        "battery_runtime" => energy::battery_runtime(deps, &args),
        "energy_advice" => energy::energy_advice(deps, &args),
        "forecast" => forecast_tool(deps, &args),
        "telegram_send" => telegram_send(deps, &args, opts, confirmed).await,
        "navigate" => {
            let page = arg(&args, "page");
            if is_page(&page) {
                json!({"page": page})
            } else {
                json!({"error": format!("unknown page {page}")})
            }
        }
        _ => json!({"error": format!("unknown tool {name}")}),
    }
}

#[allow(dead_code)]
fn topics_count() -> usize {
    TOPICS.len()
}

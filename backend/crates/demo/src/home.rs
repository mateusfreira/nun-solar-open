//! The simulated home behind demo mode: one small off-grid installation whose
//! numbers stay coherent with each other and move like a real system.
//!
//!   sun → inverter (2 × 5 kW) ⇄ main battery bank (19.2 kWh)
//!         inverter AC out → house loads, air conditioners, smart plugs,
//!                           and the plug that charges the 24 V bank
//!   sun → SRNE controller ⇄ 24 V bank (7.68 kWh)
//!         SRNE load output → EcoFlow DC input
//!   EcoFlow AC out → network gear (Starlink, office network)
//!
//! Pure: no I/O, no timers. Every reading uses the metric names and units of
//! the real collectors, because the dashboard reads those and nothing else.

use std::collections::BTreeMap;
use std::f64::consts::PI;

use nunsolar_core::Reading;
use serde_json::Value;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Role {
    Plant,
    Ecoflow,
    Srne,
    Charger24,
    Network,
    Plug,
    Pump,
    Tank,
    Ac,
    Camera,
    Printer,
    Car,
    Bms,
}

/// Which simulated role a device plays, from its type (and name for Tuya plugs).
pub fn role_for(kind: &str, name: &str) -> Option<Role> {
    let lname = name.to_lowercase();
    Some(match kind {
        "felicity_inverter" => Role::Plant,
        "ecoflow_delta" => Role::Ecoflow,
        "srne_controller" => Role::Srne,
        "tcl_ac" => Role::Ac,
        "intelbras_camera" | "nest_camera" => Role::Camera,
        "bambu_printer" => Role::Printer,
        "byd_car" => Role::Car,
        "jbd_bms" => Role::Bms,
        k if k.starts_with("tuya_") => {
            if is_24v(&lname) {
                Role::Charger24
            } else if ["network", "starlink", "rede"].iter().any(|w| lname.contains(w)) {
                Role::Network
            } else if k == "tuya_sensor" {
                Role::Tank
            } else if lname.contains("pump") || lname.contains("bomba") {
                Role::Pump
            } else {
                Role::Plug
            }
        }
        _ => return None,
    })
}

/// `/24\s*v/i`
fn is_24v(lname: &str) -> bool {
    let b = lname.as_bytes();
    for i in 0..b.len().saturating_sub(1) {
        if b[i] == b'2' && b[i + 1] == b'4' {
            let rest = lname[i + 2..].trim_start();
            if rest.starts_with('v') {
                return true;
            }
        }
    }
    false
}

fn default_watts(role: Role) -> f64 {
    match role {
        Role::Charger24 => 240.0,
        Role::Network => 40.0,
        Role::Plug => 60.0,
        Role::Pump => 380.0,
        Role::Ac => 640.0,
        _ => 0.0,
    }
}

fn hash_phase(id: &str) -> f64 {
    let mut h: u32 = 0;
    for c in id.encode_utf16() {
        h = (h * 31 + c as u32) % 9973;
    }
    (h as f64 / 9973.0) * PI * 2.0
}

/// JavaScript `Math.round` (halves go toward +∞), so numbers match the original.
pub fn js_round(v: f64) -> f64 {
    (v + 0.5).floor()
}

pub fn round(v: f64, digits: i32) -> f64 {
    let f = 10f64.powi(digits);
    js_round(v * f) / f
}

fn clamp(v: f64, lo: f64, hi: f64) -> f64 {
    v.max(lo).min(hi)
}

pub fn truthy(v: &Value) -> bool {
    match v {
        Value::Bool(b) => *b,
        Value::Number(n) => n.as_f64() == Some(1.0),
        Value::String(s) => matches!(s.as_str(), "1" | "true" | "on"),
        _ => false,
    }
}

#[derive(Debug, Clone)]
struct Sim {
    name: String,
    role: Role,
    active: bool,
    on: bool,
    watts: f64,
    set_temp: f64,
    locked: bool,
    paused: bool,
    phase: f64,
}

#[derive(Debug, Clone, Copy, Default)]
struct Flows {
    sun: f64,
    pv: f64,
    ac_out: f64,
    battery: f64,
    srne_pv: f64,
    srne_load: f64,
    srne_charge: f64,
    charger: f64,
    eco_in: f64,
    eco_out: f64,
}

const MAIN_WH: f64 = 19_200.0;
const B24_WH: f64 = 7_680.0;
const ECO_WH: f64 = 1_024.0;
const PV_PEAK_W: f64 = 4_800.0;
const SRNE_PV_PEAK_W: f64 = 820.0;
const SRNE_LOAD_W: f64 = 110.0;
const MAX_STEP_MS: f64 = 60_000.0;

#[derive(Debug, Clone, Copy)]
struct Soc {
    main: f64,
    b24: f64,
    eco: f64,
}

const OPENING_SOC: Soc = Soc { main: 74.0, b24: 81.0, eco: 88.0 };

pub struct DemoHome {
    sims: BTreeMap<String, Sim>,
    real_clock: bool,
    t0: i64,
    last_step: Option<i64>,
    soc: Soc,
    srne_load_on: bool,
    srne_gen_today_wh: f64,
    srne_use_today_wh: f64,
    print_pct: f64,
    tank: f64,
    cache: Option<(i64, Flows)>,
}

impl DemoHome {
    /// `t0` is the simulation start (ms). With `real_clock` PV follows the
    /// local time of day; otherwise daylight is pinned.
    pub fn new(t0: i64, real_clock: bool) -> Self {
        DemoHome {
            sims: BTreeMap::new(),
            real_clock,
            t0,
            last_step: None,
            soc: OPENING_SOC,
            srne_load_on: true,
            srne_gen_today_wh: 1840.0,
            srne_use_today_wh: 640.0,
            print_pct: 42.0,
            tank: 68.0,
            cache: None,
        }
    }

    /// Start simulating a device. Returns false when the type has nothing to report.
    pub fn attach(&mut self, id: &str, name: &str, kind: &str, metadata: Option<&Value>) -> bool {
        let Some(role) = role_for(kind, name) else { return false };
        let lname = name.to_lowercase();
        let existing = self.sims.get(id).cloned();
        let default_on = match role {
            Role::Pump => false,
            Role::Ac => lname.contains("living") || lname.contains("sala"),
            _ => true,
        };
        let meta_on = metadata.and_then(|m| m.get("demoOn")).and_then(Value::as_bool);
        let meta_watts = metadata.and_then(|m| m.get("demoWatts")).and_then(Value::as_f64);
        let watts = meta_watts.unwrap_or(if lname.contains("starlink") { 55.0 } else { default_watts(role) });
        self.sims.insert(
            id.to_string(),
            Sim {
                name: name.to_string(),
                role,
                active: true,
                on: existing.as_ref().map(|s| s.on).or(meta_on).unwrap_or(default_on),
                watts,
                set_temp: existing.as_ref().map_or(23.0, |s| s.set_temp),
                locked: existing.as_ref().map_or(true, |s| s.locked),
                paused: existing.as_ref().map_or(false, |s| s.paused),
                phase: hash_phase(id),
            },
        );
        self.cache = None;
        true
    }

    /// Stop simulating a device; its switch state is kept in case it comes back.
    pub fn detach(&mut self, id: &str) {
        if let Some(s) = self.sims.get_mut(id) {
            s.active = false;
        }
        self.cache = None;
    }

    pub fn has(&self, id: &str) -> bool {
        self.sims.get(id).map_or(false, |s| s.active)
    }

    pub fn name_of(&self, id: &str) -> Option<&str> {
        self.sims.get(id).map(|s| s.name.as_str())
    }

    /// Back to the opening state.
    pub fn reset(&mut self) {
        let t0 = self.t0;
        let real = self.real_clock;
        *self = DemoHome::new(t0, real);
    }

    fn sun(&self, now: i64) -> f64 {
        let t = (now - self.t0) as f64 / 1000.0;
        let clouds = 0.1 * (2.0 * PI * t / 180.0).sin() + 0.04 * (2.0 * PI * t / 37.0).sin();
        if !self.real_clock {
            return clamp(0.8 + clouds, 0.0, 1.0);
        }
        use chrono::{Local, TimeZone, Timelike};
        let d = Local.timestamp_millis_opt(now).single().unwrap_or_else(Local::now);
        let hour = d.hour() as f64 + d.minute() as f64 / 60.0;
        clamp(((hour - 6.0) / 12.0 * PI).sin(), 0.0, 1.0) * clamp(0.9 + clouds, 0.0, 1.0)
    }

    fn wobble(&self, now: i64, period_s: f64, phase: f64) -> f64 {
        (2.0 * PI * (now - self.t0) as f64 / 1000.0 / period_s + phase).sin()
    }

    fn by_role(&self, role: Role) -> impl Iterator<Item = &Sim> {
        self.sims.values().filter(move |s| s.active && s.role == role)
    }

    fn draw_of(&self, s: &Sim, now: i64) -> f64 {
        if !s.on || s.watts <= 0.0 {
            return 0.0;
        }
        s.watts * (1.0 + 0.03 * self.wobble(now, 23.0, s.phase))
    }

    fn flows(&mut self, now: i64) -> Flows {
        if let Some((at, f)) = self.cache {
            if (now - at).abs() < 1000 {
                return f;
            }
        }
        let sum = |h: &Self, role: Role| h.by_role(role).map(|s| h.draw_of(s, now)).sum::<f64>();
        let has = |h: &Self, role: Role| h.by_role(role).next().is_some();
        let sun = self.sun(now);

        let srne_load = if has(self, Role::Srne) && self.srne_load_on {
            SRNE_LOAD_W + 4.0 * self.wobble(now, 41.0, 0.0)
        } else {
            0.0
        };
        let mut srne_pv = if has(self, Role::Srne) { SRNE_PV_PEAK_W * sun } else { 0.0 };
        if self.soc.b24 >= 99.5 {
            srne_pv = srne_pv.min(srne_load + 15.0);
        }
        let srne_charge = (srne_pv - srne_load).max(0.0);
        let charger = sum(self, Role::Charger24);

        let network = sum(self, Role::Network);
        let has_eco = has(self, Role::Ecoflow);
        let eco_out = if has_eco && network > 0.0 { network + 14.0 } else { 0.0 };
        let eco_in = if has_eco { srne_load } else { 0.0 };

        let base = if has(self, Role::Plant) {
            720.0 + 90.0 * self.wobble(now, 240.0, 0.0) + 40.0 * self.wobble(now, 53.0, 0.0)
        } else {
            0.0
        };
        let ac_out = base
            + sum(self, Role::Plug)
            + sum(self, Role::Pump)
            + sum(self, Role::Ac)
            + charger
            + if has_eco { 0.0 } else { network };
        let mut pv = if has(self, Role::Plant) { PV_PEAK_W * sun } else { 0.0 };
        let mut battery = pv - ac_out;
        let taper = ((97.0 - self.soc.main) * 450.0).max(80.0);
        if battery > taper {
            battery = taper;
            pv = ac_out + taper;
        }
        if self.soc.main <= 5.0 && battery < 0.0 {
            battery = 0.0;
        }
        let f = Flows { sun, pv, ac_out, battery, srne_pv, srne_load, srne_charge, charger, eco_in, eco_out };
        self.cache = Some((now, f));
        f
    }

    fn step(&mut self, now: i64) {
        let Some(last) = self.last_step else {
            self.last_step = Some(now);
            return;
        };
        let dt_ms = clamp((now - last) as f64, 0.0, MAX_STEP_MS);
        if dt_ms < 250.0 {
            return;
        }
        self.last_step = Some(now);
        let h = dt_ms / 3_600_000.0;
        let f = self.flows(now);
        let main_in = if f.battery > 0.0 { f.battery * 0.95 } else { f.battery };
        self.soc.main = clamp(self.soc.main + main_in * h * 100.0 / MAIN_WH, 0.0, 100.0);
        let b24_net = f.srne_pv - f.srne_load + f.charger * 0.9;
        self.soc.b24 = clamp(self.soc.b24 + b24_net * h * 100.0 / B24_WH, 0.0, 100.0);
        self.soc.eco = clamp(self.soc.eco + (f.eco_in - f.eco_out) * h * 100.0 / ECO_WH, 0.0, 100.0);
        self.srne_gen_today_wh += f.srne_pv * h;
        self.srne_use_today_wh += f.srne_load * h;
        if self.by_role(Role::Printer).any(|p| !p.paused) {
            self.print_pct = if self.print_pct >= 100.0 { 1.0 } else { (self.print_pct + dt_ms / 60_000.0 * 0.6).min(100.0) };
        }
        self.tank = clamp(68.0 + 5.0 * self.wobble(now, 900.0, 0.0), 0.0, 100.0);
    }

    /// Current readings of one device, in the real collectors' vocabulary.
    pub fn readings_for(&mut self, id: &str, now: i64) -> Vec<Reading> {
        let Some(sim) = self.sims.get(id).filter(|s| s.active).cloned() else { return vec![] };
        self.step(now);
        let f = self.flows(now);
        let r = |m: &str, v: f64, u: &str| Reading::new(m, v, if u.is_empty() { None } else { Some(u) });
        let w = |p: f64, ph: f64| self.wobble(now, p, ph);

        match sim.role {
            Role::Plant => {
                let voltage = round(48.0 + self.soc.main * 0.055, 2);
                let half = f.ac_out / 2.0;
                let stage1 = round(38.0 + half / 62.0 + f.sun * 8.0 + w(70.0, 0.0), 1);
                let stage2 = round(stage1 - 3.2, 1);
                let amps = round(f.battery / 2.0 / voltage, 1);
                let load_pct = round(half / 5000.0 * 100.0, 0);
                let pos = |v: f64| if v > 0.0 { round(v, 0) } else { 0.0 };
                let mut out = vec![
                    r("pv_power", round(f.pv, 0), "W"),
                    r("battery_soc", round(self.soc.main, 0), "%"),
                    r("battery_voltage", voltage, "V"),
                    r("battery_power", round(f.battery, 0), "W"),
                    r("battery_charge_power", pos(f.battery), "W"),
                    r("battery_discharge_power", pos(-f.battery), "W"),
                    r("battery_charge_current", pos(f.battery), "W"),
                    r("ac_output_power", round(f.ac_out, 0), "W"),
                    r("grid_input_power", 0.0, "W"),
                    r("grid_meter_power", 0.0, "W"),
                    r("gen_power", 0.0, "W"),
                    r("smart_load_power", 0.0, "W"),
                    r("total_output_power", round(f.ac_out, 0), "W"),
                    r("ct_power", 0.0, "W"),
                ];
                let per: [(&str, f64, f64, &str, bool); 4] = [
                    ("inverter_temperature", round(stage1 - 6.0, 1), round(stage2 - 6.0, 1), "C", true),
                    ("inverter_stage_temperature", stage1, stage2, "C", true),
                    ("battery_current", amps, amps, "A", false),
                    ("load_percent", load_pct, load_pct, "%", true),
                ];
                for (m, a, b, u, max) in per {
                    out.push(r(&format!("{m}_1"), a, u));
                    out.push(r(&format!("{m}_2"), b, u));
                    out.push(r(m, if max { a.max(b) } else { round(a + b, 1) }, u));
                }
                out
            }
            Role::Ecoflow => vec![
                r("battery_soc", round(self.soc.eco, 0), "%"),
                r("input_power", round(f.eco_in, 0), "W"),
                r("output_power", round(f.eco_out, 0), "W"),
                r("ac_output_power", round(f.eco_out, 0), "W"),
                r("pv_power", round(f.eco_in, 0), "W"),
                r("battery_voltage", round(46.0 + self.soc.eco * 0.06, 2), "V"),
                r("battery_temperature", round(30.0 + w(300.0, 0.0), 1), "C"),
            ],
            Role::Srne => {
                let voltage = round(25.2 + self.soc.b24 * 0.012, 2);
                let charge_a = round(f.srne_charge / voltage, 2);
                let pv_v = 66.0 + f.sun * 3.0;
                vec![
                    r("battery_soc", round(self.soc.b24, 0), "%"),
                    r("battery_voltage", voltage, "V"),
                    r("battery_charge_current", charge_a, "A"),
                    r("battery_charge_power", round(voltage * charge_a, 1), "W"),
                    r("inverter_temperature", round(40.0 + f.sun * 4.0, 0), "°C"),
                    r("battery_temperature", 29.0, "°C"),
                    r("load_voltage", voltage, "V"),
                    r("load_current", round(f.srne_load / voltage, 2), "A"),
                    r("load_power", round(f.srne_load, 0), "W"),
                    r("pv_voltage", round(pv_v, 1), "V"),
                    r("pv_current", round(f.srne_pv / pv_v, 2), "A"),
                    r("pv_power", round(f.srne_pv, 0), "W"),
                    r("generation_today_wh", round(self.srne_gen_today_wh, 0), "Wh"),
                    r("consumption_today_wh", round(self.srne_use_today_wh, 0), "Wh"),
                    r("load_state", if self.srne_load_on { 1.0 } else { 0.0 }, ""),
                    r("charging_state", if f.srne_pv > 0.0 { 2.0 } else { 0.0 }, ""),
                    r("fault_bits", 0.0, ""),
                    r("system_voltage_detected", 24.0, "V"),
                    r("system_voltage_setting", 24.0, "V"),
                    r("load_cutoff_voltage", 22.2, "V"),
                    r("load_return_voltage", 25.2, "V"),
                ]
            }
            Role::Bms => {
                let bias = js_round(sim.phase / (2.0 * PI) * 9973.0).sin();
                let bank_v = 25.2 + self.soc.b24 * 0.012;
                let voltage = round(bank_v / 2.0 + bias * 0.02, 2);
                let current = round((f.srne_pv - f.srne_load + f.charger * 0.9) / bank_v / 3.0, 2);
                let soc = clamp(js_round(self.soc.b24 + bias * 1.5), 0.0, 100.0);
                let cells: Vec<f64> =
                    [-0.001, 0.001, 0.0, 0.002].iter().map(|d| round(voltage / 4.0 + d * (1.0 + bias.abs()), 3)).collect();
                let min = cells.iter().cloned().fold(f64::INFINITY, f64::min);
                let max = cells.iter().cloned().fold(f64::NEG_INFINITY, f64::max);
                let mut out = vec![
                    r("battery_voltage", voltage, "V"),
                    r("battery_current", current, "A"),
                    r("battery_power", round(voltage * current, 1), "W"),
                    r("battery_soc", soc, "%"),
                    r("battery_remaining_ah", round(soc * 0.96, 2), "Ah"),
                    r("battery_temperature", round(26.0 + bias + w(600.0, sim.phase) * 0.4, 1), "C"),
                    r("cell_voltage_min", min, "V"),
                    r("cell_voltage_max", max, "V"),
                    r("cell_voltage_delta", js_round((max - min) * 1000.0), "mV"),
                ];
                for (i, v) in cells.iter().enumerate() {
                    out.push(r(&format!("cell_voltage_{}", i + 1), *v, "V"));
                }
                out.extend([
                    r("battery_cycles", 236.0 + js_round(bias.abs() * 6.0), ""),
                    r("battery_capacity_ah", 100.0, "Ah"),
                    r("battery_full_capacity_ah", 96.0, "Ah"),
                    r("bms_protection_bits", 0.0, ""),
                    r("bms_charge_fet", 1.0, ""),
                    r("bms_discharge_fet", 1.0, ""),
                    r("bms_balancing_bits", 0.0, ""),
                ]);
                out
            }
            Role::Charger24 | Role::Network | Role::Plug | Role::Pump => {
                let watts = self.draw_of(&sim, now);
                let volts = round(220.0 + 2.0 * w(97.0, sim.phase), 1);
                vec![
                    // The original sends unit "" for switch_state.
                    Reading { metric_name: "switch_state".into(), value: if sim.on { 1.0 } else { 0.0 }, unit: Some(String::new()) },
                    r("power_consumption", round(watts, 1), "W"),
                    r("grid_voltage", volts, "V"),
                    r("current", round(watts / volts, 3), "A"),
                ]
            }
            Role::Tank => vec![r("water_level", round(self.tank, 0), "%"), r("water_depth", round(self.tank * 1.8, 0), "cm")],
            Role::Ac => vec![
                r("ac_power", if sim.on { 1.0 } else { 0.0 }, ""),
                r("ac_set_temp", sim.set_temp, "C"),
                r(
                    "ac_room_temp",
                    round((if sim.on { sim.set_temp + 1.4 } else { 27.5 }) + 0.4 * w(200.0, sim.phase), 1),
                    "C",
                ),
                r("ac_mode", 1.0, ""),
                r("ac_fan", 0.0, ""),
            ],
            Role::Camera => vec![r("camera_online", 1.0, "")],
            Role::Printer => {
                let total = 210.0;
                vec![
                    r("printer_online", 1.0, ""),
                    r("printer_state", if sim.paused { 2.0 } else { 1.0 }, ""),
                    r("print_progress", round(self.print_pct, 0), "%"),
                    r("print_remaining_min", round((100.0 - self.print_pct) * 1.3, 0), "min"),
                    r("print_layer", round(self.print_pct / 100.0 * total, 0), ""),
                    r("print_total_layers", total, ""),
                    r("nozzle_temp", round(220.0 + w(19.0, 0.0), 1), "C"),
                    r("nozzle_target", 220.0, "C"),
                    r("bed_temp", round(60.0 + 0.4 * w(31.0, 0.0), 1), "C"),
                    r("bed_target", 60.0, "C"),
                    r("chamber_temp", 38.0, "C"),
                    r("printer_error", 0.0, ""),
                    r("printer_hms_count", 0.0, ""),
                    r("chamber_light", if sim.on { 1.0 } else { 0.0 }, ""),
                    r("printer_wifi_dbm", -52.0, "dBm"),
                ]
            }
            Role::Car => vec![
                r("car_soc", 64.0, "%"),
                r("car_range", 290.0, "km"),
                r("car_locked", if sim.locked { 1.0 } else { 0.0 }, ""),
            ],
        }
    }

    /// Apply a dashboard / rule command. False when the device is not simulated
    /// or the command means nothing for its kind.
    pub fn apply_command(&mut self, id: &str, commands: &[(String, Value)]) -> bool {
        let mut applied = false;
        let Some(role) = self.sims.get(id).filter(|s| s.active).map(|s| s.role) else { return false };
        for (code, value) in commands {
            let code = code.to_lowercase();
            match role {
                Role::Charger24 | Role::Network | Role::Plug | Role::Pump => {
                    if code.starts_with("switch") {
                        self.sims.get_mut(id).unwrap().on = truthy(value);
                        applied = true;
                    }
                }
                Role::Ac => {
                    let s = self.sims.get_mut(id).unwrap();
                    if code == "power" || code == "switch" {
                        s.on = truthy(value);
                        applied = true;
                    } else if code == "temp" || code == "temperature" {
                        let t = value.as_f64().or_else(|| value.as_str().and_then(|v| v.parse().ok()));
                        if let Some(t) = t.filter(|t| t.is_finite()) {
                            s.set_temp = clamp(js_round(t), 16.0, 31.0);
                            applied = true;
                        }
                    }
                }
                Role::Srne => {
                    if code == "load" {
                        self.srne_load_on = truthy(value);
                    }
                    applied = true;
                }
                Role::Printer => {
                    let s = self.sims.get_mut(id).unwrap();
                    match code.as_str() {
                        "light" | "chamber_light" => s.on = truthy(value),
                        "pause" => s.paused = true,
                        "resume" => s.paused = false,
                        "stop" => {
                            s.paused = true;
                            self.print_pct = 0.0;
                        }
                        _ => continue,
                    }
                    applied = true;
                }
                Role::Car => {
                    let s = self.sims.get_mut(id).unwrap();
                    if code == "lock" {
                        s.locked = truthy(value);
                        applied = true;
                    } else if code == "unlock" {
                        s.locked = !truthy(value);
                        applied = true;
                    }
                }
                Role::Ecoflow => applied = true,
                _ => {}
            }
        }
        if applied {
            self.cache = None;
        }
        applied
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn value(rs: &[Reading], m: &str) -> f64 {
        rs.iter().find(|r| r.metric_name == m).unwrap_or_else(|| panic!("no {m}")).value
    }

    #[test]
    fn roles_follow_type_and_name() {
        assert_eq!(role_for("felicity_inverter", "x"), Some(Role::Plant));
        assert_eq!(role_for("tuya_plug", "Carregador 24 V"), Some(Role::Charger24));
        assert_eq!(role_for("tuya_plug", "24v charger"), Some(Role::Charger24));
        assert_eq!(role_for("tuya_switch", "Starlink"), Some(Role::Network));
        assert_eq!(role_for("tuya_sensor", "Water tank"), Some(Role::Tank));
        assert_eq!(role_for("tuya_switch", "Bomba"), Some(Role::Pump));
        assert_eq!(role_for("tuya_plug", "Fridge"), Some(Role::Plug));
        assert_eq!(role_for("virtual", "x"), None);
    }

    #[test]
    fn js_round_matches_javascript() {
        assert_eq!(js_round(2.5), 3.0);
        assert_eq!(js_round(-2.5), -2.0);
        assert_eq!(round(1.005 * 100.0, 0), 100.0);
        assert_eq!(round(25.2 + 81.0 * 0.012, 2), 26.17);
    }

    #[test]
    fn plant_numbers_are_coherent_and_move() {
        let mut h = DemoHome::new(0, false);
        assert!(h.attach("inv", "Inverter", "felicity_inverter", None));
        let a = h.readings_for("inv", 1_000);
        assert_eq!(value(&a, "battery_soc"), 74.0);
        let pv = value(&a, "pv_power");
        let load = value(&a, "ac_output_power");
        let bat = value(&a, "battery_power");
        assert!((pv - load - bat).abs() <= 2.0, "pv {pv} = load {load} + battery {bat}");
        assert!(a.iter().any(|r| r.metric_name == "inverter_temperature_2"));
        let b = h.readings_for("inv", 31_000);
        assert_ne!(value(&a, "pv_power"), value(&b, "pv_power"));
    }

    #[test]
    fn commands_switch_plugs_and_lock_the_car() {
        let mut h = DemoHome::new(0, false);
        h.attach("p", "Fridge", "tuya_plug", None);
        h.attach("car", "Car", "byd_car", None);
        assert_eq!(value(&h.readings_for("p", 1000), "switch_state"), 1.0);
        assert!(h.apply_command("p", &[("switch_1".into(), json!(false))]));
        assert_eq!(value(&h.readings_for("p", 2000), "switch_state"), 0.0);
        assert!(h.apply_command("car", &[("unlock".into(), json!(true))]));
        assert_eq!(value(&h.readings_for("car", 3000), "car_locked"), 0.0);
        assert!(!h.apply_command("missing", &[("switch".into(), json!(true))]));
    }

    #[test]
    fn detach_keeps_state_and_stops_readings() {
        let mut h = DemoHome::new(0, false);
        h.attach("p", "Pump", "tuya_switch", None);
        h.apply_command("p", &[("switch_1".into(), json!(true))]);
        h.detach("p");
        assert!(h.readings_for("p", 1000).is_empty());
        h.attach("p", "Pump", "tuya_switch", None);
        assert_eq!(value(&h.readings_for("p", 2000), "switch_state"), 1.0);
    }
}

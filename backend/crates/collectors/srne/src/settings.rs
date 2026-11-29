//! SRNE MPPT controller parameter block (0xE001…0xE020): decode, validation
//! and safe write planning.
//!
//! Voltages are stored as "volts per 12 V × 10" and multiplied by
//! systemVoltage/12, valid range 7–17 V per 12 V. E003 = [setting byte (0xFF =
//! auto, else 12/24/36/48)][detected byte]. Never write DF02 (factory reset)
//! or DF05 (clear history): they are not part of this whitelist on purpose.

use serde_json::{json, Map, Value};

pub const SETTINGS_START: u16 = 0xe001;
pub const SETTINGS_COUNT: u16 = 0x20;
pub const REG_SYSTEM_VOLTAGE: u16 = 0xe003;
pub const REG_OVER_DISCHARGE_DELAY: u16 = 0xe010;
pub const REG_EQUALIZE_INTERVAL: u16 = 0xe013;

/// Voltage thresholds from highest to lowest (the order the firmware requires).
pub const VOLTAGE_SETTINGS: [(&str, u16); 10] = [
    ("overVoltage", 0xe005),
    ("chargeLimit", 0xe006),
    ("equalize", 0xe007),
    ("boost", 0xe008),
    ("float", 0xe009),
    ("boostReturn", 0xe00a),
    ("overDischargeReturn", 0xe00b),
    ("underVoltageWarning", 0xe00c),
    ("overDischarge", 0xe00d),
    ("dischargeLimit", 0xe00e),
];

pub const RAW_VOLT_MIN: i64 = 70;
pub const RAW_VOLT_MAX: i64 = 170;
pub const DELAY_MAX_S: i64 = 120;

pub fn key_index(key: &str) -> Option<usize> {
    VOLTAGE_SETTINGS.iter().position(|(k, _)| *k == key)
}

#[derive(Clone, Copy, PartialEq)]
enum Op {
    Gt,
    Ge,
}

/// Pairs (upper, lower) that must hold, by index into VOLTAGE_SETTINGS.
const CHAIN: [(usize, usize, Op); 9] = [
    (0, 1, Op::Gt),
    (1, 2, Op::Gt),
    (2, 3, Op::Ge),
    (3, 4, Op::Gt),
    (4, 5, Op::Gt),
    (5, 6, Op::Gt),
    (6, 7, Op::Gt),
    (7, 8, Op::Gt),
    (8, 9, Op::Ge),
];

pub type Raw = [i64; 10];

#[derive(Debug, Clone, PartialEq)]
pub struct SrneSettings {
    /// None = "auto", else the fixed nominal system voltage.
    pub system_voltage_setting: Option<i64>,
    pub system_voltage_detected: i64,
    pub system_voltage_raw: i64,
    pub battery_type: i64,
    pub load_mode: i64,
    pub max_charge_current_a: f64,
    /// Raw values (volts per 12 V × 10), VOLTAGE_SETTINGS order.
    pub raw: Raw,
    /// Effective volts at the detected system voltage.
    pub volts: [f64; 10],
    pub over_discharge_delay_s: i64,
    pub equalize_interval_days: i64,
}

impl SrneSettings {
    pub fn volt(&self, key: &str) -> f64 {
        key_index(key).map_or(f64::NAN, |i| self.volts[i])
    }

    /// The original JSON shape (camelCase; `systemVoltageSetting` is "auto" or a number).
    pub fn to_json(&self) -> Value {
        let obj = |vals: Vec<Value>| -> Value {
            let mut m = Map::new();
            for ((k, _), v) in VOLTAGE_SETTINGS.iter().zip(vals) {
                m.insert(k.to_string(), v);
            }
            Value::Object(m)
        };
        json!({
            "systemVoltageSetting": self.system_voltage_setting.map_or(json!("auto"), |v| json!(v)),
            "systemVoltageDetected": self.system_voltage_detected,
            "systemVoltageRaw": self.system_voltage_raw,
            "batteryType": self.battery_type,
            "loadMode": self.load_mode,
            "maxChargeCurrentA": self.max_charge_current_a,
            "raw": obj(self.raw.iter().map(|v| json!(v)).collect()),
            "volts": obj(self.volts.iter().map(|v| json!(v)).collect()),
            "overDischargeDelayS": self.over_discharge_delay_s,
            "equalizeIntervalDays": self.equalize_interval_days,
        })
    }
}

#[derive(Debug, Clone, Default, PartialEq)]
pub struct SrneSettingsTarget {
    pub system_voltage: Option<i64>,
    /// (key index, volts at the target system voltage), as given.
    pub volts: Vec<(usize, f64)>,
    pub over_discharge_delay_s: Option<f64>,
    pub equalize_interval_days: Option<f64>,
}

impl SrneSettingsTarget {
    pub fn to_json(&self) -> Value {
        let mut v = json!({});
        if let Some(s) = self.system_voltage {
            v["systemVoltage"] = json!(s);
        }
        if !self.volts.is_empty() {
            let mut m = Map::new();
            for (i, x) in &self.volts {
                m.insert(VOLTAGE_SETTINGS[*i].0.to_string(), json!(x));
            }
            v["volts"] = Value::Object(m);
        }
        if let Some(d) = self.over_discharge_delay_s {
            v["overDischargeDelayS"] = json!(d);
        }
        if let Some(d) = self.equalize_interval_days {
            v["equalizeIntervalDays"] = json!(d);
        }
        v
    }
}

/// Recommended for an 8S LiFePO4 24 V bank: load off at 24.0 V, back on at
/// 25.8 V; cells top out at 3.55 V; equalize = boost.
pub fn recommended_lifepo4_24v() -> SrneSettingsTarget {
    let v = [30.0, 29.0, 28.4, 28.4, 27.2, 26.4, 25.8, 24.4, 24.0, 22.8];
    SrneSettingsTarget {
        system_voltage: Some(24),
        volts: v.iter().enumerate().map(|(i, x)| (i, *x)).collect(),
        over_discharge_delay_s: Some(30.0),
        equalize_interval_days: None,
    }
}

pub fn recommended_json() -> Value {
    let mut v = recommended_lifepo4_24v().to_json();
    v["overDischargeDelayS"] = json!(30);
    v
}

#[derive(Debug, Clone, PartialEq)]
pub struct SettingWrite {
    pub reg: u16,
    pub key: &'static str,
    pub value: i64,
    pub from: i64,
}

fn r1(v: f64) -> f64 {
    ((v * 10.0) + 0.5).floor() / 10.0
}

/// JavaScript number formatting for messages (14 → "14", 22.2 → "22.2").
fn num(v: f64) -> String {
    format!("{v}")
}

/// `words[0]` = E001.
pub fn decode_settings(words: &[u16]) -> anyhow::Result<SrneSettings> {
    if words.len() < 0x13 {
        anyhow::bail!("SRNE settings: need >= 19 words, got {}", words.len());
    }
    let w = |reg: u16| words[(reg - SETTINGS_START) as usize] as i64;
    let sv = w(REG_SYSTEM_VOLTAGE);
    let setting_byte = (sv >> 8) & 0xff;
    let detected_byte = sv & 0xff;
    let setting = if setting_byte == 0xff { None } else { Some(setting_byte) };
    let detected = setting.unwrap_or(detected_byte);
    let mult = (if detected == 0 { 12 } else { detected }) as f64 / 12.0;
    let mut raw = [0i64; 10];
    let mut volts = [0f64; 10];
    for (i, (_, reg)) in VOLTAGE_SETTINGS.iter().enumerate() {
        raw[i] = w(*reg);
        volts[i] = r1((raw[i] as f64 / 10.0) * mult);
    }
    Ok(SrneSettings {
        system_voltage_setting: setting,
        system_voltage_detected: detected,
        system_voltage_raw: sv,
        battery_type: w(0xe004),
        load_mode: if words.len() > (0xe01d - SETTINGS_START) as usize { w(0xe01d) } else { -1 },
        max_charge_current_a: w(0xe001) as f64 / 100.0,
        raw,
        volts,
        over_discharge_delay_s: w(REG_OVER_DISCHARGE_DELAY),
        equalize_interval_days: w(REG_EQUALIZE_INTERVAL),
    })
}

/// Volts → raw word at the given nominal system voltage.
pub fn volts_to_raw(volts: f64, system_voltage: i64) -> i64 {
    ((volts / (system_voltage as f64 / 12.0)) * 10.0 + 0.5).floor() as i64
}

fn pair_ok(raw: &Raw, (hi, lo, op): (usize, usize, Op)) -> bool {
    match op {
        Op::Gt => raw[hi] > raw[lo],
        Op::Ge => raw[hi] >= raw[lo],
    }
}

/// Chain/range problems as English sentences (empty = valid).
pub fn validate_raw(raw: &Raw, system_voltage: i64) -> Vec<String> {
    let mult = system_voltage as f64 / 12.0;
    let v = |i: usize| r1((raw[i] as f64 / 10.0) * mult);
    let mut out = vec![];
    for (i, (key, _)) in VOLTAGE_SETTINGS.iter().enumerate() {
        if raw[i] < RAW_VOLT_MIN || raw[i] > RAW_VOLT_MAX {
            out.push(format!("{key} {} V is outside {}–{} V", num(v(i)), num(r1(7.0 * mult)), num(r1(17.0 * mult))));
        }
    }
    for p in CHAIN {
        if !pair_ok(raw, p) {
            let (hi, lo, op) = p;
            out.push(format!(
                "{} ({} V) must be {} {} ({} V)",
                VOLTAGE_SETTINGS[hi].0,
                num(v(hi)),
                if op == Op::Ge { "at least" } else { "above" },
                VOLTAGE_SETTINGS[lo].0,
                num(v(lo))
            ));
        }
    }
    out
}

/// The minimal ordered list of single-register writes from `current` to
/// `target` such that the threshold chain stays valid after every write.
/// Errors with a readable reason when the target is invalid.
pub fn plan_writes(current: &SrneSettings, target: &SrneSettingsTarget) -> anyhow::Result<Vec<SettingWrite>> {
    let mut writes = vec![];
    let sys = target.system_voltage.unwrap_or(current.system_voltage_setting.unwrap_or(current.system_voltage_detected));
    if ![12, 24, 36, 48].contains(&sys) {
        anyhow::bail!("Unsupported system voltage {sys} V");
    }
    if let Some(t) = target.system_voltage {
        if current.system_voltage_setting != Some(t) {
            writes.push(SettingWrite {
                reg: REG_SYSTEM_VOLTAGE,
                key: "systemVoltage",
                value: ((t & 0xff) << 8) | (current.system_voltage_raw & 0xff),
                from: current.system_voltage_raw,
            });
        }
    }
    let mut want = current.raw;
    for (i, volts) in &target.volts {
        if !volts.is_finite() {
            anyhow::bail!("{}: not a number", VOLTAGE_SETTINGS[*i].0);
        }
        want[*i] = volts_to_raw(*volts, sys);
        // Stored per 12 V × 10: a 24 V system only has 0.2 V steps; never round silently.
        if ((want[*i] as f64 / 10.0) * (sys as f64 / 12.0) - volts).abs() > 0.001 {
            anyhow::bail!("Invalid settings: {} {} V is not a {} V step", VOLTAGE_SETTINGS[*i].0, num(*volts), num(r1(sys as f64 / 120.0)));
        }
    }
    let errs = validate_raw(&want, sys);
    if !errs.is_empty() {
        anyhow::bail!("Invalid settings: {}", errs.join("; "));
    }

    // Greedy: apply any pending write whose neighbours stay valid; repeat.
    let mut state = current.raw;
    let mut pending: Vec<usize> = (0..10).filter(|i| state[*i] != want[*i]).collect();
    while !pending.is_empty() {
        let next = pending.iter().copied().find(|&k| {
            let mut trial = state;
            trial[k] = want[k];
            CHAIN.iter().filter(|(hi, lo, _)| *hi == k || *lo == k).all(|&p| {
                pair_ok(&trial, p) || (!pair_ok(&state, p) && trial[p.0] - trial[p.1] >= state[p.0] - state[p.1])
            })
        });
        let Some(k) = next else {
            anyhow::bail!("Cannot order the writes so the thresholds stay valid; change fewer values at once");
        };
        writes.push(SettingWrite { reg: VOLTAGE_SETTINGS[k].1, key: VOLTAGE_SETTINGS[k].0, value: want[k], from: state[k] });
        state[k] = want[k];
        pending.retain(|p| *p != k);
    }

    if let Some(t) = target.over_discharge_delay_s {
        if t != current.over_discharge_delay_s as f64 {
            let d = (t + 0.5).floor() as i64;
            if !(0..=DELAY_MAX_S).contains(&d) {
                anyhow::bail!("Over-discharge delay must be 0–{DELAY_MAX_S} s");
            }
            writes.push(SettingWrite { reg: REG_OVER_DISCHARGE_DELAY, key: "overDischargeDelayS", value: d, from: current.over_discharge_delay_s });
        }
    }
    if let Some(t) = target.equalize_interval_days {
        if t != current.equalize_interval_days as f64 {
            let d = (t + 0.5).floor() as i64;
            if !(0..=255).contains(&d) {
                anyhow::bail!("Equalize interval must be 0–255 days");
            }
            writes.push(SettingWrite { reg: REG_EQUALIZE_INTERVAL, key: "equalizeIntervalDays", value: d, from: current.equalize_interval_days });
        }
    }
    Ok(writes)
}

/// Writes whose value did not read back; empty = all took.
pub fn diff_writes(after: &SrneSettings, writes: &[SettingWrite]) -> Vec<SettingWrite> {
    writes
        .iter()
        .filter(|w| match w.key {
            "systemVoltage" => after.system_voltage_setting != Some((w.value >> 8) & 0xff),
            "overDischargeDelayS" => after.over_discharge_delay_s != w.value,
            "equalizeIntervalDays" => after.equalize_interval_days != w.value,
            k => key_index(k).map_or(true, |i| after.raw[i] != w.value),
        })
        .cloned()
        .collect()
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::registers::{build_write_frame, parse_hex_words};

    /// Real E001 blocks (2026-11-16): after a BMS cut-off the controller
    /// auto-detected 12 V (ff0c); an older snapshot shows 24 V (ff18).
    pub const E001_12V: &str = "ff0340177000c8ff0c000000a4009b00920090008a0084007e0078006f006a641e000500780078001e0003004100a3004b00a30000000000000000000f000c00060004fe09";
    pub const E001_24V: &str = "ff0340177000c8ff18000000a4009b00920090008a0084007e0078006f006a641e000500780078001e0003004100a3004b00a30000000000000000000f000c000500044e19";

    pub fn decode(hex: &str) -> SrneSettings {
        decode_settings(&parse_hex_words(hex).unwrap()).unwrap()
    }

    fn target_volts(pairs: &[(&str, f64)]) -> SrneSettingsTarget {
        SrneSettingsTarget { volts: pairs.iter().map(|(k, v)| (key_index(k).unwrap(), *v)).collect(), ..Default::default() }
    }

    #[test]
    fn decodes_the_12v_misdetection() {
        let s = decode(E001_12V);
        assert_eq!(s.system_voltage_setting, None);
        assert_eq!(s.system_voltage_detected, 12);
        assert_eq!(s.battery_type, 0);
        assert_eq!(s.load_mode, 0x0f);
        assert_eq!(s.max_charge_current_a, 60.0);
        assert_eq!(s.volt("overDischarge"), 11.1);
        assert_eq!(s.over_discharge_delay_s, 5);
        assert_eq!(s.equalize_interval_days, 30);
        assert_eq!(s.to_json()["systemVoltageSetting"], "auto");
    }

    #[test]
    fn decodes_the_24v_block() {
        let s = decode(E001_24V);
        assert_eq!(s.system_voltage_detected, 24);
        assert_eq!(s.volts, [32.8, 31.0, 29.2, 28.8, 27.6, 26.4, 25.2, 24.0, 22.2, 21.2]);
    }

    #[test]
    fn locks_24v_first_keeps_chain_valid_ends_with_delay() {
        let cur = decode(E001_12V);
        let writes = plan_writes(&cur, &recommended_lifepo4_24v()).unwrap();
        assert_eq!((writes[0].key, writes[0].value), ("systemVoltage", 0x180c));
        let last = writes.last().unwrap();
        assert_eq!((last.key, last.value), ("overDischargeDelayS", 30));
        assert!(!writes.iter().any(|w| w.key == "boostReturn"));
        let mut state = cur.raw;
        for w in &writes {
            if let Some(i) = key_index(w.key) {
                state[i] = w.value;
                assert!(validate_raw(&state, 12).is_empty(), "{:?}", validate_raw(&state, 12));
            }
        }
        assert_eq!(state, [150, 145, 142, 142, 136, 132, 129, 122, 120, 114]);
    }

    #[test]
    fn encodes_volts_per_target_system_voltage() {
        assert_eq!(volts_to_raw(24.0, 24), 0x78);
        assert_eq!(&hex::encode(build_write_frame(0xff, 0xe00d, 0x78))[..12], "ff06e00d0078");
    }

    #[test]
    fn rejects_load_off_at_or_above_back_on() {
        let e = plan_writes(&decode(E001_24V), &target_volts(&[("overDischarge", 25.8), ("overDischargeReturn", 25.8)])).unwrap_err().to_string();
        assert!(
            e.contains("overDischargeReturn (25.8 V) must be above underVoltageWarning") || e.contains("underVoltageWarning (24 V) must be above overDischarge"),
            "{e}"
        );
    }

    #[test]
    fn rejects_values_outside_range() {
        let e = plan_writes(&decode(E001_24V), &target_volts(&[("overVoltage", 35.0)])).unwrap_err().to_string();
        assert!(e.contains("outside 14–34 V"), "{e}");
    }

    #[test]
    fn rejects_non_steps() {
        let e = plan_writes(&decode(E001_24V), &target_volts(&[("overDischarge", 23.5)])).unwrap_err().to_string();
        assert!(e.contains("not a 0.2 V step"), "{e}");
    }

    #[test]
    fn writes_nothing_when_at_target() {
        let cur = decode(E001_24V);
        let t = SrneSettingsTarget { volts: cur.volts.iter().enumerate().map(|(i, v)| (i, *v)).collect(), ..Default::default() };
        assert!(plan_writes(&cur, &t).unwrap().is_empty());
    }

    #[test]
    fn never_touches_registers_outside_the_whitelist() {
        let mut t = recommended_lifepo4_24v();
        t.equalize_interval_days = Some(0.0);
        let regs: Vec<u16> = plan_writes(&decode(E001_12V), &t).unwrap().iter().map(|w| w.reg).collect();
        let mut allowed = vec![0xe003, 0xe010, 0xe013];
        allowed.extend(VOLTAGE_SETTINGS.iter().map(|(_, r)| *r));
        assert!(regs.iter().all(|r| allowed.contains(r)));
        assert!(!regs.contains(&0xdf02) && !regs.contains(&0xdf05));
    }

    #[test]
    fn diff_reports_what_did_not_read_back() {
        let cur = decode(E001_12V);
        let writes = plan_writes(&cur, &recommended_lifepo4_24v()).unwrap();
        assert_eq!(diff_writes(&cur, &writes).len(), writes.len());
    }
}

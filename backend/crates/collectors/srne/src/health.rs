//! SRNE controller health from its latest readings: fault bits and the
//! failure states that stop charging.
//!
//! `fault_bits` = (reg 0x0121 << 16) | reg 0x0122 (bit meanings from the
//! official SRNE app's realtime page).

use serde_json::{json, Value};

pub fn fault_bit(bit: u32) -> Option<(&'static str, &'static str)> {
    Some(match bit {
        0 => ("battery_over_discharge", "warning"),
        1 => ("battery_overvoltage", "warning"),
        2 => ("under_voltage_warning", "warning"),
        3 => ("load_short_circuit", "error"),
        4 => ("load_overcurrent", "error"),
        6 => ("over_temperature", "error"),
        7 => ("pv_over_power", "warning"),
        8 => ("pv_short_circuit", "error"),
        9 => ("pv_overvoltage", "error"),
        10 => ("pv_countercurrent", "error"),
        11 => ("pv_working_point_overvoltage", "error"),
        12 => ("pv_reverse", "error"),
        23 => ("battery_not_detected", "error"),
        26 => ("bms_overcharge_protection", "error"),
        27 => ("battery_low_temperature", "warning"),
        28 => ("battery_reverse", "error"),
        31 => ("load_open_circuit", "warning"),
        _ => return None,
    })
}

/// The latched "BMS overcharge protection" flag that stops charging.
pub const STUCK_BIT: u32 = 26;
/// Below this the "battery" reading is the controller's floating input.
pub const NO_BATTERY_V: f64 = 10.0;
/// Above this a BMS-overcharge stop is plausibly real.
pub const FULL_V: f64 = 26.0;

#[derive(Debug, Clone, PartialEq)]
pub struct Fault {
    pub bit: u32,
    pub key: String,
    pub severity: &'static str,
}

pub fn decode_faults(bits: Option<f64>) -> Vec<Fault> {
    let Some(b) = bits.filter(|b| *b != 0.0 && b.is_finite()) else { return vec![] };
    let b = b as i64 as u32;
    (0..32)
        .filter(|bit| (b >> bit) & 1 == 1)
        .map(|bit| match fault_bit(bit) {
            Some((k, s)) => Fault { bit, key: k.to_string(), severity: s },
            None => Fault { bit, key: format!("bit_{bit}"), severity: "warning" },
        })
        .collect()
}

#[derive(Debug, Clone, Default, PartialEq)]
pub struct Snapshot {
    pub fault_bits: Option<f64>,
    pub battery_voltage: Option<f64>,
    pub pv_voltage: Option<f64>,
    pub pv_power: Option<f64>,
    pub charging_state: Option<f64>,
    pub system_voltage_detected: Option<f64>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Health {
    /// ok | warning | fault | stuck | battery_disconnected | wrong_system_voltage
    pub state: &'static str,
    pub faults: Vec<Fault>,
    pub can_restart: bool,
}

impl Health {
    pub fn to_json(&self) -> Value {
        json!({
            "state": self.state,
            "faults": self.faults.iter().map(|f| json!({"bit": f.bit, "key": f.key, "severity": f.severity})).collect::<Vec<_>>(),
            "canRestart": self.can_restart,
        })
    }
}

pub fn classify(s: &Snapshot) -> Health {
    let faults = decode_faults(s.fault_bits);
    let h = |state, faults, can_restart| Health { state, faults, can_restart };
    let bv = s.battery_voltage;
    if bv.map_or(false, |v| v < NO_BATTERY_V) {
        return h("battery_disconnected", faults, false);
    }
    if let (Some(sys), Some(v)) = (s.system_voltage_detected, bv) {
        if sys > 0.0 && v > sys * 1.5 {
            return h("wrong_system_voltage", faults, false);
        }
    }
    let below_full = bv.map_or(true, |v| v < FULL_V);
    let latched = faults.iter().any(|f| f.bit == STUCK_BIT);
    let pv_idle = matches!((s.pv_voltage, bv), (Some(pv), Some(v)) if pv > v + 5.0) && s.pv_power.unwrap_or(0.0) == 0.0;
    if below_full && (latched || (pv_idle && s.charging_state == Some(0.0) && faults.is_empty())) {
        return h("stuck", faults, !latched);
    }
    if faults.iter().any(|f| f.severity == "error") {
        return h("fault", faults, true);
    }
    if !faults.is_empty() {
        return h("warning", faults, false);
    }
    h("ok", faults, false)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn snap(fb: f64, bv: f64) -> Snapshot {
        Snapshot { fault_bits: Some(fb), battery_voltage: Some(bv), ..Default::default() }
    }

    #[test]
    fn classifies_the_production_failures() {
        assert_eq!(classify(&snap(0.0, 2.1)).state, "battery_disconnected");
        let latched = classify(&snap((1u32 << 26) as f64, 24.0));
        assert_eq!((latched.state, latched.can_restart), ("stuck", false));
        let wrong = Snapshot { system_voltage_detected: Some(12.0), ..snap(0.0, 26.0) };
        assert_eq!(classify(&wrong).state, "wrong_system_voltage");
        let idle = Snapshot { pv_voltage: Some(40.0), pv_power: Some(0.0), charging_state: Some(0.0), ..snap(0.0, 24.0) };
        assert_eq!((classify(&idle).state, classify(&idle).can_restart), ("stuck", true));
        assert_eq!(classify(&snap(8.0, 26.5)).state, "fault");
        assert_eq!(classify(&snap(1.0, 26.5)).state, "warning");
        assert_eq!(classify(&snap(0.0, 26.5)).state, "ok");
    }

    #[test]
    fn decodes_signed_high_bits() {
        let bits = (0x8400_0000u32 as i32) as f64;
        let f = decode_faults(Some(bits));
        assert_eq!(f.iter().map(|f| f.bit).collect::<Vec<_>>(), vec![26, 31]);
        assert_eq!(f[1].key, "load_open_circuit");
        assert_eq!(decode_faults(Some(1.0 * (1 << 5) as f64))[0].key, "bit_5");
    }
}

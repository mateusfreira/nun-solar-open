//! One decoded battery sample → NunSolar readings (metric names and units as
//! the original JBD collector stores them).

use std::collections::HashMap;

use nunsolar_core::Reading;

use crate::protocol::{round, JbdBasicInfo};

/// A slow reading and how far it must move to be news.
#[derive(Debug, Clone, PartialEq)]
pub struct SlowReading {
    pub reading: Reading,
    pub tolerance: f64,
}

#[derive(Debug, Clone, PartialEq)]
pub struct BmsReadings {
    /// Stored every round: what moves all the time.
    pub fast: Vec<Reading>,
    /// Stored on change or on a heartbeat: cells one by one, counters, flags.
    pub slow: Vec<SlowReading>,
}

fn rd(m: &str, v: f64, unit: Option<&str>) -> Reading {
    Reading::new(m, v, unit)
}

fn slow(m: &str, v: f64, unit: Option<&str>, tolerance: f64) -> SlowReading {
    SlowReading { reading: rd(m, v, unit), tolerance }
}

pub fn to_readings(info: &JbdBasicInfo, cells: &[f64]) -> BmsReadings {
    let mut fast = vec![
        rd("battery_voltage", info.voltage_v, Some("V")),
        rd("battery_current", info.current_a, Some("A")),
        rd("battery_power", round(info.voltage_v * info.current_a, 1), Some("W")),
        rd("battery_soc", info.soc_pct, Some("%")),
        rd("battery_remaining_ah", info.remaining_ah, Some("Ah")),
    ];
    if !info.temperatures_c.is_empty() {
        let max = info.temperatures_c.iter().cloned().fold(f64::NEG_INFINITY, f64::max);
        fast.push(rd("battery_temperature", max, Some("C")));
    }
    if !cells.is_empty() {
        let min = cells.iter().cloned().fold(f64::INFINITY, f64::min);
        let max = cells.iter().cloned().fold(f64::NEG_INFINITY, f64::max);
        fast.push(rd("cell_voltage_min", min, Some("V")));
        fast.push(rd("cell_voltage_max", max, Some("V")));
        fast.push(rd("cell_voltage_delta", ((max - min) * 1000.0).round(), Some("mV")));
    }

    // A cell wanders by a millivolt or two all the time: only a real move is worth a row.
    let mut s: Vec<SlowReading> = cells.iter().enumerate().map(|(i, v)| slow(&format!("cell_voltage_{}", i + 1), *v, Some("V"), 0.004)).collect();
    s.push(slow("battery_cycles", info.cycles as f64, None, 0.0));
    s.push(slow("battery_capacity_ah", info.nominal_ah, Some("Ah"), 0.0));
    s.push(slow("bms_protection_bits", info.protection_bits as f64, None, 0.0));
    s.push(slow("bms_charge_fet", if info.charge_fet { 1.0 } else { 0.0 }, None, 0.0));
    s.push(slow("bms_discharge_fet", if info.discharge_fet { 1.0 } else { 0.0 }, None, 0.0));
    s.push(slow("bms_balancing_bits", info.balance_bits as f64, None, 0.0));
    if let Some(full) = info.full_charge_ah {
        s.push(slow("battery_full_capacity_ah", full, Some("Ah"), 0.0));
    }
    if info.temperatures_c.len() > 1 {
        for (i, t) in info.temperatures_c.iter().enumerate() {
            s.push(slow(&format!("battery_temperature_{}", i + 1), *t, Some("C"), 0.4));
        }
    }
    BmsReadings { fast, slow: s }
}

/// Decides which slow readings are worth storing this round: the first time,
/// whenever the value has moved (by more than its tolerance), and otherwise
/// once per heartbeat so history never has long holes.
pub struct SlowReadingGate {
    last: HashMap<String, (f64, i64)>,
    heartbeat_ms: i64,
}

impl SlowReadingGate {
    pub fn new(heartbeat_ms: i64) -> Self {
        SlowReadingGate { last: HashMap::new(), heartbeat_ms }
    }

    pub fn filter(&mut self, slow: Vec<SlowReading>, now: i64) -> Vec<Reading> {
        let mut due = vec![];
        for SlowReading { reading, tolerance } in slow {
            let prev = self.last.get(&reading.metric_name).copied();
            let moved = prev.map_or(true, |(v, _)| (reading.value - v).abs() > tolerance);
            if moved || prev.map_or(false, |(_, at)| now - at >= self.heartbeat_ms) {
                self.last.insert(reading.metric_name.clone(), (reading.value, now));
                due.push(reading);
            }
        }
        due
    }

    pub fn reset(&mut self) {
        self.last.clear();
    }
}

impl Default for SlowReadingGate {
    fn default() -> Self {
        Self::new(5 * 60_000)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::protocol::decode_basic_info;
    use crate::protocol::fixtures::{basic_data, Basic};

    fn info(protection: Option<u16>, fets: Option<u8>) -> JbdBasicInfo {
        decode_basic_info(&basic_data(Basic {
            voltage: Some(13.2),
            current: Some(-10.0),
            soc: Some(80),
            ntc: Some(vec![25.0, 27.5]),
            protection,
            fets,
        }))
        .unwrap()
    }
    const CELLS: [f64; 4] = [3.301, 3.299, 3.305, 3.295];

    fn by_name(list: &[Reading]) -> HashMap<String, Reading> {
        list.iter().map(|r| (r.metric_name.clone(), r.clone())).collect()
    }

    #[test]
    fn fast_readings_carry_what_moves_with_units() {
        let fast = by_name(&to_readings(&info(None, None), &CELLS).fast);
        let v = |m: &str| (fast[m].value, fast[m].unit.clone());
        assert_eq!(v("battery_voltage"), (13.2, Some("V".into())));
        assert_eq!(v("battery_current"), (-10.0, Some("A".into())));
        assert_eq!(v("battery_power"), (-132.0, Some("W".into())));
        assert_eq!(v("battery_soc"), (80.0, Some("%".into())));
        assert_eq!(fast["battery_temperature"].value, 27.5, "the hottest sensor");
        assert_eq!(fast["cell_voltage_min"].value, 3.295);
        assert_eq!(fast["cell_voltage_max"].value, 3.305);
        assert_eq!(v("cell_voltage_delta"), (10.0, Some("mV".into())));
    }

    #[test]
    fn slow_readings_carry_cells_counters_and_flags() {
        let r = to_readings(&info(None, None), &CELLS);
        let slow: Vec<Reading> = r.slow.into_iter().map(|s| s.reading).collect();
        let slow = by_name(&slow);
        for k in [
            "cell_voltage_1",
            "cell_voltage_4",
            "battery_cycles",
            "battery_capacity_ah",
            "bms_protection_bits",
            "bms_charge_fet",
            "bms_discharge_fet",
            "bms_balancing_bits",
            "battery_temperature_1",
            "battery_temperature_2",
        ] {
            assert!(slow.contains_key(k), "{k}");
        }
        assert_eq!(slow["bms_charge_fet"].value, 1.0);
        assert_eq!(slow["battery_capacity_ah"].value, 100.0);
    }

    #[test]
    fn gate_stores_once_on_move_and_on_heartbeat() {
        let mut gate = SlowReadingGate::new(5 * 60_000);
        let mut names = |now: i64, i: &JbdBasicInfo, c: &[f64]| -> Vec<String> {
            gate.filter(to_readings(i, c).slow, now).into_iter().map(|r| r.metric_name).collect()
        };
        let base = info(None, None);
        assert_eq!(names(0, &base, &CELLS).len(), to_readings(&base, &CELLS).slow.len());
        assert!(names(60_000, &base, &CELLS).is_empty());
        assert!(names(120_000, &base, &[3.303, 3.299, 3.305, 3.295]).is_empty(), "2 mV is not news");
        assert_eq!(names(180_000, &base, &[3.311, 3.299, 3.305, 3.295]), vec!["cell_voltage_1"]);
        let tripped = info(Some(2), Some(1));
        assert_eq!(names(240_000, &tripped, &[3.311, 3.299, 3.305, 3.295]), vec!["bms_protection_bits", "bms_discharge_fet"]);
        assert!(names(300_000, &tripped, &[3.311, 3.299, 3.305, 3.295]).contains(&"battery_cycles".to_string()));
    }
}

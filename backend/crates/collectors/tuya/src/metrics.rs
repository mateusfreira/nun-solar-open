//! DP → reading mapping (same metric names, units and scaling as the original).

use nunsolar_core::Reading;
use serde_json::Value;

use crate::DpStatus;

fn rd(m: &str, v: f64, unit: &str) -> Reading {
    Reading::new(m, v, Some(unit))
}

/// Water-quality DPs (5-in-1 / 7-in-1 / 8-in-1 testers, liquid-level sensors).
/// Scaling follows the pH-W218 mapping: pH /100, temperature /10, S.G. /1000.
pub fn map_water_quality(code: &str, raw: &Value) -> Option<Reading> {
    let v = raw.as_f64().filter(|x| x.is_finite())?;
    match code {
        "ph_current" => return Some(rd("water_ph", v / 100.0, "pH")),
        "temp_current" => return Some(rd("water_temperature", v / 10.0, "°C")),
        "tds_current" => return Some(rd("water_tds", v, "ppm")),
        "salinity_current" => return Some(rd("water_salinity", v, "ppm")),
        "pro_current" => return Some(rd("water_specific_gravity", v / 1000.0, "")),
        "ec_current" => return Some(rd("water_ec", v, "µS/cm")),
        "orp_current" => return Some(rd("water_orp", v, "mV")),
        _ => {}
    }
    let c = code.to_lowercase();
    if c.starts_with("switch") || c.starts_with("cur_") {
        return None;
    }
    match c.as_str() {
        "ph" | "ph_value" => Some(rd("water_ph", v / 100.0, "pH")),
        "water_temp" | "water_temperature" => Some(rd("water_temperature", v / 10.0, "°C")),
        "tds" => Some(rd("water_tds", v, "ppm")),
        "salt" | "salinity" => Some(rd("water_salinity", v, "ppm")),
        "sg" | "specific_gravity" => Some(rd("water_specific_gravity", v / 1000.0, "")),
        "ec" | "conductivity" => Some(rd("water_ec", v, "µS/cm")),
        "orp" => Some(rd("water_orp", v, "mV")),
        "liquid_level_percent" | "liquid_level" | "water_level" | "level_percent" => Some(rd("water_level", v, "%")),
        "liquid_depth" | "water_depth" | "liquid_depth_current" => Some(rd("water_depth", v, "cm")),
        _ => None,
    }
}

fn is_threshold(code: &str) -> bool {
    let c = code.to_lowercase();
    c.ends_with("_warn_max") || c.ends_with("_warn_min") || code == "sensor_list"
}

/// Readings for one status snapshot.
pub fn map_to_readings(status: &[DpStatus]) -> Vec<Reading> {
    let mut out = vec![];
    for dp in status {
        if let Some(r) = map_water_quality(&dp.code, &dp.value) {
            out.push(r);
            continue;
        }
        let num = dp.value.as_f64();
        match dp.code.as_str() {
            "switch" | "switch_1" => out.push(rd("switch_state", if dp.value == Value::Bool(true) { 1.0 } else { 0.0 }, "")),
            "cur_power" => {
                if let Some(v) = num {
                    out.push(rd("power_consumption", v / 10.0, "W"));
                }
            }
            "cur_voltage" => {
                if let Some(v) = num {
                    out.push(rd("grid_voltage", v / 10.0, "V"));
                }
            }
            "cur_current" => {
                if let Some(v) = num {
                    out.push(rd("current", v / 1000.0, "A"));
                }
            }
            code => {
                if is_threshold(code) {
                    continue;
                }
                if let Some(v) = num.filter(|_| dp.value.is_number()) {
                    out.push(rd(&format!("tuya_{code}"), v, ""));
                }
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn plug_dps() {
        let r = map_to_readings(&[
            DpStatus::new("switch_1", json!(true)),
            DpStatus::new("cur_power", json!(1500)),
            DpStatus::new("cur_voltage", json!(2201)),
            DpStatus::new("cur_current", json!(680)),
            DpStatus::new("countdown_1", json!(0)),
            DpStatus::new("relay_status", json!("power_on")),
        ]);
        let m: Vec<(&str, f64)> = r.iter().map(|x| (x.metric_name.as_str(), x.value)).collect();
        assert_eq!(
            m,
            vec![("switch_state", 1.0), ("power_consumption", 150.0), ("grid_voltage", 220.1), ("current", 0.68), ("tuya_countdown_1", 0.0)]
        );
        assert_eq!(r[1].unit.as_deref(), Some("W"));
    }

    #[test]
    fn water_aliases_and_thresholds() {
        let r = map_to_readings(&[
            DpStatus::new("ph", json!(721)),
            DpStatus::new("water_temp", json!(194)),
            DpStatus::new("sg", json!(999)),
            DpStatus::new("liquid_level_percent", json!(55)),
            DpStatus::new("tds_warn_max", json!(0)),
            DpStatus::new("sensor_list", json!("AwEC")),
        ]);
        let m: Vec<(&str, f64)> = r.iter().map(|x| (x.metric_name.as_str(), x.value)).collect();
        assert_eq!(m, vec![("water_ph", 7.21), ("water_temperature", 19.4), ("water_specific_gravity", 0.999), ("water_level", 55.0)]);
    }
}

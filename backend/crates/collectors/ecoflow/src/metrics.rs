//! EcoFlow MQTT/REST keys → NunSolar metrics (names and units the dashboard reads).

use nunsolar_core::Reading;
use serde_json::{Map, Value};

/// key, metric, unit, scale
pub const METRIC_MAP: &[(&str, &str, &str, Option<f64>)] = &[
    ("pd.soc", "battery_soc", "%", None),
    ("pd.wattsInSum", "input_power", "W", None),
    ("pd.wattsOutSum", "output_power", "W", None),
    ("bms_bmsStatus.vol", "battery_voltage", "V", Some(0.001)),
    ("bms_bmsStatus.temp", "battery_temperature", "C", None),
    ("bms_bmsStatus.amp", "battery_charge_current", "A", Some(0.001)),
    ("inv.acInVol", "grid_voltage", "V", Some(0.001)),
    ("inv.acInFreq", "grid_frequency", "Hz", None), // whole Hz (60), no scale
    ("inv.invOutVol", "ac_output_voltage", "V", Some(0.001)),
    ("inv.invOutFreq", "ac_output_frequency", "Hz", None), // whole Hz (60), no scale
    ("inv.invOutWatts", "ac_output_power", "W", None),
    ("mppt.inVol", "pv_voltage", "V", Some(0.1)),
    ("mppt.inAmp", "pv_current", "A", Some(0.01)),
    ("mppt.inWatts", "pv_power", "W", None),
];

/// Numeric leaves of a (possibly nested) object, keyed by dotted path.
pub fn flatten_numeric(obj: &Map<String, Value>, prefix: &str, out: &mut Vec<(String, f64)>) {
    for (k, v) in obj {
        let key = if prefix.is_empty() { k.clone() } else { format!("{prefix}.{k}") };
        match v {
            Value::Number(n) => {
                if let Some(f) = n.as_f64() {
                    out.push((key, f));
                }
            }
            Value::Object(m) => flatten_numeric(m, &key, out),
            _ => {}
        }
    }
}

/// Mapped readings for the known keys.
pub fn map_readings(flat: &[(String, f64)]) -> Vec<Reading> {
    flat.iter()
        .filter_map(|(k, v)| {
            METRIC_MAP.iter().find(|m| m.0 == k).map(|(_, metric, unit, scale)| Reading::new(metric, scale.map_or(*v, |s| v * s), Some(unit)))
        })
        .collect()
}

/// Readings in an MQTT quota message (`{"params": {...}}`).
pub fn readings_from_mqtt(payload: &[u8]) -> Vec<Reading> {
    let Ok(v) = serde_json::from_slice::<Value>(payload) else { return vec![] };
    let Some(params) = v.get("params").and_then(Value::as_object) else { return vec![] };
    let mut flat = vec![];
    flatten_numeric(params, "", &mut flat);
    map_readings(&flat)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn flat_and_nested_quota_keys_map_with_scale() {
        let v = json!({"pd.soc": 81, "pd": {"wattsOutSum": 120}, "bms_bmsStatus.vol": 51200, "inv.acInFreq": 60, "inv.invOutFreq": 60,
            "mppt.inAmp": 250, "pd.model": "x", "unknown": 3});
        let mut flat = vec![];
        flatten_numeric(v.as_object().unwrap(), "", &mut flat);
        let r = map_readings(&flat);
        let get = |m: &str| r.iter().find(|x| x.metric_name == m).map(|x| (x.value, x.unit.clone().unwrap()));
        assert_eq!(get("battery_soc"), Some((81.0, "%".into())));
        assert_eq!(get("output_power"), Some((120.0, "W".into())));
        assert!((get("battery_voltage").unwrap().0 - 51.2).abs() < 1e-9);
        assert!((get("grid_frequency").unwrap().0 - 60.0).abs() < 1e-9);
        assert!((get("pv_current").unwrap().0 - 2.5).abs() < 1e-9);
        assert!((get("ac_output_frequency").unwrap().0 - 60.0).abs() < 1e-9);
        assert_eq!(r.len(), 6);
    }

    #[test]
    fn mqtt_payload_reads_params_only() {
        let r = readings_from_mqtt(br#"{"id":1,"params":{"mppt.inWatts":340,"pd.soc":50}}"#);
        assert_eq!(r.len(), 2);
        assert!(readings_from_mqtt(b"not json").is_empty());
        assert!(readings_from_mqtt(br#"{"x":1}"#).is_empty());
    }
}

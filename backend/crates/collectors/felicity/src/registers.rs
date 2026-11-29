//! Felicity register map (standard Modbus) and the Voltronic/Axpert QPIGS
//! status line, with the metric names the dashboard reads.

use nunsolar_collector_common::{r, Reading};

pub struct RegisterDefinition {
    pub address: u16,
    pub length: u16,
    pub scale: f64,
    pub unit: &'static str,
    pub metric: &'static str,
}

const fn reg(address: u16, scale: f64, unit: &'static str, metric: &'static str) -> RegisterDefinition {
    RegisterDefinition { address, length: 1, scale, unit, metric }
}

pub const MODBUS_REGISTER_MAP: [RegisterDefinition; 14] = [
    reg(0, 0.1, "V", "grid_voltage"),
    reg(1, 0.1, "Hz", "grid_frequency"),
    reg(2, 0.1, "V", "ac_output_voltage"),
    reg(3, 0.1, "Hz", "ac_output_frequency"),
    reg(4, 1.0, "VA", "ac_output_apparent"),
    reg(5, 1.0, "W", "ac_output_power"),
    reg(6, 1.0, "%", "load_percent"),
    reg(7, 0.1, "V", "inverter_bus_voltage"),
    reg(8, 0.1, "V", "battery_voltage"),
    reg(9, 1.0, "A", "battery_charge_current"),
    reg(10, 1.0, "%", "battery_soc"),
    reg(11, 1.0, "C", "inverter_temperature"),
    reg(12, 0.1, "A", "pv_current"),
    reg(13, 0.1, "V", "pv_voltage"),
];

const PV_CURRENT: usize = 12;
const PV_VOLTAGE: usize = 13;

/// Number of input registers to read (from 0) to cover the map.
pub fn registers_to_read() -> u16 {
    MODBUS_REGISTER_MAP.iter().map(|r| r.address + r.length).max().unwrap_or(0)
}

/// Readings for one register block, plus pv_power = round(V × A).
pub fn modbus_readings(data: &[u16]) -> anyhow::Result<Vec<Reading>> {
    let need = registers_to_read() as usize;
    if data.len() < need {
        anyhow::bail!("expected {need} registers, got {}", data.len());
    }
    let mut out: Vec<Reading> =
        MODBUS_REGISTER_MAP.iter().map(|g| r(g.metric, data[g.address as usize] as f64 * g.scale, g.unit)).collect();
    let pv_v = data[PV_VOLTAGE] as f64 * MODBUS_REGISTER_MAP[PV_VOLTAGE].scale;
    let pv_a = data[PV_CURRENT] as f64 * MODBUS_REGISTER_MAP[PV_CURRENT].scale;
    out.push(r("pv_power", (pv_v * pv_a).round(), "W"));
    Ok(out)
}

#[derive(Clone, Copy)]
enum Parse {
    Float,
    Int,
}

/// QPIGS response fields in order (Voltronic/Axpert protocol).
const QPIGS_FIELDS: [(&str, &str, Parse); 17] = [
    ("grid_voltage", "V", Parse::Float),
    ("grid_frequency", "Hz", Parse::Float),
    ("ac_output_voltage", "V", Parse::Float),
    ("ac_output_frequency", "Hz", Parse::Float),
    ("ac_output_apparent", "VA", Parse::Int),
    ("ac_output_power", "W", Parse::Int),
    ("load_percent", "%", Parse::Int),
    ("inverter_bus_voltage", "V", Parse::Float),
    ("battery_voltage", "V", Parse::Float),
    ("battery_charge_current", "A", Parse::Int),
    ("battery_soc", "%", Parse::Int),
    ("inverter_temperature", "C", Parse::Int),
    ("pv_current", "A", Parse::Float),
    ("pv_voltage", "V", Parse::Float),
    ("battery_voltage_scc", "V", Parse::Float),
    ("battery_discharge_current", "A", Parse::Float),
    ("device_status_flags", "", Parse::Int),
];

/// JavaScript parseFloat: longest numeric prefix.
fn js_float(s: &str) -> Option<f64> {
    let mut end = 0;
    let b = s.as_bytes();
    let mut seen_dot = false;
    let mut seen_digit = false;
    while end < b.len() {
        let c = b[end];
        if c.is_ascii_digit() {
            seen_digit = true;
        } else if c == b'.' && !seen_dot {
            seen_dot = true;
        } else if (c == b'-' || c == b'+') && end == 0 {
        } else {
            break;
        }
        end += 1;
    }
    if !seen_digit {
        return None;
    }
    s[..end].trim_end_matches('.').parse().ok()
}

/// Readings of a QPIGS line such as `(230.0 50.0 230.0 50.0 0920 0850 018 380 52.10 ...`.
pub fn parse_qpigs(raw: &str) -> Vec<Reading> {
    // Like the original: drop the leading "(" and a trailing `\s+\d{2,3}\r?` (CRC bytes).
    let body = raw.strip_prefix('(').unwrap_or(raw);
    let t = body.strip_suffix('\r').unwrap_or(body);
    let cleaned = match t.rfind(char::is_whitespace) {
        Some(pos) if (2..=3).contains(&(t.len() - pos - 1)) && t[pos + 1..].chars().all(|c| c.is_ascii_digit()) => &t[..pos],
        _ => body,
    };
    let parts: Vec<&str> = cleaned.split_whitespace().collect();
    let mut out = vec![];
    for (i, (name, unit, kind)) in QPIGS_FIELDS.iter().enumerate() {
        if let Some(p) = parts.get(i) {
            let v = match kind {
                Parse::Float => js_float(p),
                Parse::Int => js_float(p).map(f64::trunc),
            };
            if let Some(v) = v {
                out.push(r(name, v, unit));
            }
        }
    }
    let get = |m: &str| out.iter().find(|x| x.metric_name == m).map_or(0.0, |x| x.value);
    let (v, a) = (get("pv_voltage"), get("pv_current"));
    if v > 0.0 || a > 0.0 {
        out.push(r("pv_power", (v * a).round(), "W"));
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn get(rs: &[Reading], m: &str) -> f64 {
        rs.iter().find(|r| r.metric_name == m).unwrap_or_else(|| panic!("{m}")).value
    }

    #[test]
    fn register_block_maps_to_metrics_with_pv_power() {
        let data = [2300, 500, 2200, 500, 1000, 800, 45, 3800, 520, 15, 85, 35, 50, 3200];
        let rs = modbus_readings(&data).unwrap();
        assert_eq!(registers_to_read(), 14);
        assert!((get(&rs, "grid_voltage") - 230.0).abs() < 1e-9);
        assert_eq!(get(&rs, "ac_output_power"), 800.0);
        assert!((get(&rs, "battery_voltage") - 52.0).abs() < 1e-9);
        assert_eq!(get(&rs, "battery_soc"), 85.0);
        assert_eq!(get(&rs, "pv_power"), 1600.0); // 320 V × 5 A
        assert_eq!(rs.iter().find(|r| r.metric_name == "inverter_temperature").unwrap().unit.as_deref(), Some("C"));
        assert!(modbus_readings(&data[..5]).is_err());
    }

    #[test]
    fn qpigs_line() {
        let rs = parse_qpigs("(000.0 00.0 230.0 50.0 0920 0850 018 380 52.10 010 085 0035 05.2 320.5 00.00 00000 00010110");
        assert_eq!(get(&rs, "ac_output_voltage"), 230.0);
        assert_eq!(get(&rs, "ac_output_power"), 850.0);
        assert_eq!(get(&rs, "battery_voltage"), 52.1);
        assert_eq!(get(&rs, "battery_soc"), 85.0);
        assert_eq!(get(&rs, "device_status_flags"), 10110.0);
        assert_eq!(get(&rs, "pv_power"), (320.5f64 * 5.2).round());
    }

    #[test]
    fn qpigs_trailing_crc_token_is_dropped() {
        let rs = parse_qpigs("(230.0 50.0 230.0 50.0 0100 0090 002 380 52.10 000 090 0030 00.0 000.0 00.00 00000 00010110 12\r");
        assert_eq!(get(&rs, "device_status_flags"), 10110.0);
        assert_eq!(rs.len(), 17);
    }

    #[test]
    fn qpigs_without_pv_has_no_pv_power() {
        let rs = parse_qpigs("(230.0 50.0 230.0 50.0 0100 0090 002 380 52.10 000 090 0030 00.0 000.0");
        assert!(rs.iter().all(|r| r.metric_name != "pv_power"));
        assert_eq!(rs.len(), 14);
    }
}

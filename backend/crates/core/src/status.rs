//! One status + short human summary per device type (same rules and wording
//! as the dashboard tiles).

use std::collections::BTreeMap;

/// Latest value per metric: (value, timestamp ms).
pub type Reads = BTreeMap<String, (f64, i64)>;

/// Cloud-polled Tuya devices report every 30 min, so "no data" means nothing for longer than that.
pub const STALE_MS: i64 = 45 * 60_000;
/// Below this a load counts as idle.
pub const ACTIVE_W: f64 = 5.0;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Status {
    On,
    Off,
    Idle,
    NoData,
}

/// JavaScript `Math.round`.
fn jr(v: f64) -> i64 {
    (v + 0.5).floor() as i64
}

pub fn format_watts(w: f64) -> String {
    if w.abs() >= 1000.0 {
        format!("{:.1} kW", w / 1000.0)
    } else {
        format!("{} W", jr(w))
    }
}

pub fn is_camera(kind: &str) -> bool {
    matches!(kind, "intelbras_camera" | "nest_camera" | "onvif_camera")
}

fn last_report(r: &Reads) -> i64 {
    r.values().map(|(_, t)| *t).max().unwrap_or(0).max(0)
}

pub fn device_power(r: &Reads) -> f64 {
    ["power_consumption", "ac_output_power", "output_power", "load_power", "current_power"]
        .iter()
        .find_map(|m| r.get(*m).map(|x| x.0))
        .unwrap_or(0.0)
}

fn join(parts: &[Option<String>], sep: &str) -> String {
    parts.iter().flatten().cloned().collect::<Vec<_>>().join(sep)
}

const MODE_NAME: [&str; 5] = ["Auto", "Cool", "Dry", "Fan", "Heat"];

pub fn device_status(kind: &str, r: &Reads, now: i64) -> (Status, String) {
    let v = |m: &str| r.get(m).map(|x| x.0);
    if kind == "label_printer" {
        return (Status::Idle, "Bluetooth — print from this browser".into());
    }
    let last = last_report(r);
    if last == 0 || now - last > STALE_MS {
        return (Status::NoData, "No data".into());
    }
    if kind == "server" {
        let power = match (v("charging"), v("on_ac")) {
            (Some(c), _) if c == 1.0 => Some("charging"),
            (_, Some(a)) if a == 1.0 => Some("on power"),
            (_, Some(a)) if a == 0.0 => Some("ON BATTERY"),
            _ => None,
        };
        let text = join(&[v("battery_level").map(|p| format!("Battery {}%", jr(p))), power.map(str::to_string)], " · ");
        return (if v("on_ac") == Some(0.0) { Status::Off } else { Status::On }, if text.is_empty() { "Server".into() } else { text });
    }
    if is_camera(kind) {
        if v("camera_online") == Some(0.0) {
            return (Status::Off, "Offline".into());
        }
        let eggs = v("egg_count").map(|e| format!(" · {e} eggs")).unwrap_or_default();
        return (Status::Idle, format!("Online{eggs}"));
    }
    if kind == "tcl_ac" {
        let room = v("ac_room_temp").map(|t| format!(" · room {}°C", jr(t))).unwrap_or_default();
        if v("ac_power") != Some(1.0) {
            return (Status::Off, format!("Off{room}"));
        }
        let mode = v("ac_mode").and_then(|m| MODE_NAME.get(m as usize)).copied().unwrap_or("On");
        let set = v("ac_set_temp").map(|s| format!(" {s}°C")).unwrap_or_default();
        return (Status::On, format!("{mode}{set}{room}"));
    }
    if kind == "felicity_inverter" {
        let out = v("ac_output_power");
        let text = join(
            &[out.map(format_watts), v("inverter_stage_temperature").map(|s| format!("stage {}°C", jr(s)))],
            " · ",
        );
        let st = if out.map_or(false, |o| o >= ACTIVE_W) { Status::On } else { Status::Idle };
        return (st, if text.is_empty() { "Inverter".into() } else { text });
    }
    if kind == "byd_car" {
        let text = join(&[v("car_soc").map(|s| format!("{}%", jr(s))), v("car_range").map(|k| format!("{} km", jr(k)))], " · ");
        return (Status::Idle, if text.is_empty() { "Car".into() } else { text });
    }
    if kind == "srne_controller" {
        let bv = v("battery_voltage");
        let faults = v("fault_bits").unwrap_or(0.0) as u32;
        if let Some(b) = bv.filter(|b| *b < 10.0) {
            return (Status::Off, format!("⚠ Battery disconnected ({b:.1} V)"));
        }
        if let (Some(sys), Some(b)) = (v("system_voltage_detected"), bv) {
            if sys > 0.0 && b > sys * 1.5 {
                return (Status::Off, format!("⚠ Running as {sys} V on a {b:.1} V bank (lock to 24 V)"));
            }
        }
        if (faults >> 26) & 1 == 1 && bv.map_or(true, |b| b < 26.0) {
            return (Status::Off, "⚠ Stuck — not charging (restart it)".into());
        }
        let on = v("load_state").map(|s| s != 0.0);
        let text = join(
            &[on.map(|o| format!("Load {}", if o { "on" } else { "off" })), v("pv_power").map(|p| format!("PV {}", format_watts(p)))],
            " · ",
        );
        let st = match on {
            Some(true) => Status::On,
            Some(false) => Status::Off,
            None => Status::Idle,
        };
        return (st, if text.is_empty() { "Charger".into() } else { text });
    }
    if kind == "jbd_bms" || kind == "battery_bank" || kind == "unipower_bms" {
        let pct = v("battery_soc").map(|s| format!("{}{}%", if kind == "battery_bank" { "≈" } else { "" }, jr(s)));
        if v("bms_protection_bits").unwrap_or(0.0) != 0.0 || v("bms_discharge_fet") == Some(0.0) {
            return (Status::Off, join(&[Some("⚠ BMS protection tripped".into()), pct], " · "));
        }
        let amps = v("battery_current");
        let moving = amps.map_or(false, |a| a.abs() >= 0.3);
        let flow = amps.filter(|_| moving).map(|a| if a > 0.0 { format!("charging {a:.1} A") } else { format!("{:.1} A out", a.abs()) });
        let text = join(&[pct, v("battery_voltage").map(|b| format!("{b:.2} V")), flow], " · ");
        return (if moving { Status::On } else { Status::Idle }, if text.is_empty() { "Battery".into() } else { text });
    }
    if kind == "ecoflow_delta" || kind == "lifepo4_battery" {
        let out = v("output_power").or(v("ac_output_power"));
        let active = out.filter(|o| *o >= ACTIVE_W);
        let text = join(&[v("battery_soc").map(|s| format!("{}%", jr(s))), active.map(format_watts)], " · ");
        return (if active.is_some() { Status::On } else { Status::Idle }, if text.is_empty() { "Battery".into() } else { text });
    }
    if kind == "virtual" {
        if let Some(t) = v("temperature") {
            let rain = v("rain_prob_next_6h").map(|p| format!(" · rain {}%", jr(p))).unwrap_or_default();
            return (Status::Idle, format!("{}°C{rain}", jr(t)));
        }
        if let Some(k) = v("expected_kwh_today") {
            return (Status::Idle, format!("{k:.1} kWh expected"));
        }
        return (Status::Idle, "Virtual".into());
    }
    if kind == "tuya_sensor" || (kind.starts_with("tuya_") && v("switch_state").is_none() && kind != "tuya_plug") {
        if let Some(l) = v("water_level") {
            return (Status::Idle, format!("Level {}%", jr(l)));
        }
        if let Some(ph) = v("water_ph") {
            let t = v("water_temperature").map(|t| format!(" · {t:.0}°C")).unwrap_or_default();
            return (Status::Idle, format!("pH {ph:.1}{t}"));
        }
        return (Status::Idle, "Sensor".into());
    }
    let p = device_power(r);
    if let Some(sw) = v("switch_state").map(|s| s == 1.0) {
        if !sw {
            return (Status::Off, "Off".into());
        }
        let watts = if p >= ACTIVE_W || p > 0.0 { format!(" · {}", format_watts(p)) } else { String::new() };
        return (Status::On, format!("On{watts}"));
    }
    if p >= ACTIVE_W {
        return (Status::On, format_watts(p));
    }
    (Status::Idle, "Idle".into())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn reads(pairs: &[(&str, f64)]) -> Reads {
        pairs.iter().map(|(k, v)| (k.to_string(), (*v, 1000))).collect()
    }

    #[test]
    fn watts_format_like_the_dashboard() {
        assert_eq!(format_watts(512.4), "512 W");
        assert_eq!(format_watts(1520.0), "1.5 kW");
        assert_eq!(format_watts(-2500.0), "-2.5 kW");
    }

    #[test]
    fn stale_or_empty_reads_are_no_data() {
        assert_eq!(device_status("tuya_plug", &Reads::new(), 5000).0, Status::NoData);
        assert_eq!(device_status("tuya_plug", &reads(&[("switch_state", 1.0)]), 1000 + STALE_MS + 1).0, Status::NoData);
    }

    #[test]
    fn plug_and_inverter_texts() {
        let (s, t) = device_status("tuya_plug", &reads(&[("switch_state", 1.0), ("power_consumption", 60.0)]), 2000);
        assert_eq!((s, t.as_str()), (Status::On, "On · 60 W"));
        let (_, t) = device_status("felicity_inverter", &reads(&[("ac_output_power", 1500.0), ("inverter_stage_temperature", 47.6)]), 2000);
        assert_eq!(t, "1.5 kW · stage 48°C");
        let (_, t) = device_status("tcl_ac", &reads(&[("ac_power", 1.0), ("ac_mode", 1.0), ("ac_set_temp", 23.0), ("ac_room_temp", 24.4)]), 2000);
        assert_eq!(t, "Cool 23°C · room 24°C");
    }

    #[test]
    fn a_unipower_bank_reads_like_a_battery_without_the_estimate_mark() {
        let (s, t) = device_status("unipower_bms", &reads(&[("battery_soc", 48.0), ("battery_voltage", 49.92), ("battery_current", 44.5)]), 2000);
        assert_eq!((s, t.as_str()), (Status::On, "48% · 49.92 V · charging 44.5 A"));
    }
}

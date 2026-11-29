//! What the simulated home contains: the devices each connector "finds" in
//! demo mode, and the device rows they turn into. Addresses are TEST-NET
//! (192.0.2.x), locally administered or obviously fake ids, so nothing here can
//! reach a real device.

use nunsolar_core::Device;
use serde_json::{json, Value};

#[derive(Debug, Clone, PartialEq)]
pub struct DemoFound {
    /// Stable id of the simulated thing, e.g. `tuya:starlink`. Stored as metadata.demoId.
    pub demo_id: String,
    pub name: String,
    /// Device type the row is created with.
    pub kind: String,
    pub model: Option<String>,
    pub detail: Option<String>,
    pub online: Option<bool>,
    pub mode: Option<&'static str>,
    pub connection_info: Value,
    pub metadata: Option<Value>,
}

fn found(demo_id: &str, name: &str, kind: &str, connection_info: Value) -> DemoFound {
    DemoFound {
        demo_id: demo_id.into(),
        name: name.into(),
        kind: kind.into(),
        model: None,
        detail: None,
        online: Some(true),
        mode: None,
        connection_info,
        metadata: None,
    }
}

fn storage(capacity_wh: f64, cutoff_pct: f64, cells_series: Option<u32>, description: &str) -> Value {
    let mut v = json!({"capacityWh": capacity_wh, "cutoffPct": cutoff_pct, "socSource": "device"});
    if let Some(c) = cells_series {
        v["cellsSeries"] = json!(c);
    }
    v["description"] = json!(description);
    v
}

pub fn felicity() -> DemoFound {
    DemoFound {
        model: Some("IVEM5048 × 2".into()),
        detail: Some("2 inverters · 10 kW".into()),
        ..found(
            "felicity:plant",
            "Casa Solar",
            "felicity_inverter",
            json!({"type":"fsolar_cloud","slaveId":1,"cloudUserName":"demo","cloudStationId":"DEMO-PLANT-1"}),
        )
    }
}

pub fn ecoflow() -> DemoFound {
    DemoFound {
        model: Some("DELTA 2".into()),
        detail: Some("Serial DEMO-R331-0001".into()),
        metadata: Some(json!({"storage": storage(1024.0, 5.0, None, "EcoFlow Delta 2")})),
        ..found("ecoflow:delta2", "EcoFlow Delta 2", "ecoflow_delta", json!({"type":"ecoflow_api","serialNumber":"DEMO-R331-0001"}))
    }
}

pub fn srne(client_id: &str) -> DemoFound {
    let mut st = storage(7680.0, 10.0, Some(8), "24 V LiFePO4 · 300 Ah");
    st["socSource"] = json!("bank");
    DemoFound {
        model: Some("Shiner 2460".into()),
        detail: Some(client_id.into()),
        metadata: Some(json!({ "storage": st })),
        ..found(
            "srne:shiner",
            "SRNE Shiner 2460",
            "srne_controller",
            json!({"type":"srne_cloud","username":"demo","password":"","clientId": client_id}),
        )
    }
}

fn bms(key: &str, n: u32, address: &str, reading: &str) -> DemoFound {
    DemoFound {
        model: Some("4 cells · 100 Ah".into()),
        detail: Some(format!("…{} · {reading}", &address[address.len() - 5..])),
        ..found(
            &format!("jbd:{key}"),
            &format!("Battery {n} (12 V)"),
            "jbd_bms",
            json!({"type":"jbd_ble","address": address, "name":"DP04S014L4S100A"}),
        )
    }
}

/// The two Bluetooth batteries a nearby search turns up: one string of the 24 V bank.
pub fn bms_list() -> Vec<DemoFound> {
    vec![
        bms("a", 1, "02:00:00:00:EE:01", "13.31 V · 82% · signal -52 dBm"),
        bms("b", 2, "02:00:00:00:EE:02", "13.36 V · 80% · signal -60 dBm"),
    ]
}

fn demo_battery_id(demo_id: &str) -> String {
    format!("demo-battery-{}", demo_id.split(':').nth(1).unwrap_or(demo_id))
}

/// The 24 V bank the batteries belong to: five batteries in three strings, two readable.
pub fn bank24() -> Device {
    let series: Vec<Value> = bms_list().iter().map(|b| json!({"ah": 100, "deviceId": demo_battery_id(&b.demo_id)})).collect();
    Device {
        id: "demo-bank-24v".into(),
        name: "24 V bank".into(),
        kind: "battery_bank".into(),
        enabled: true,
        last_seen: None,
        connection_info: json!({"type":"virtual"}),
        metadata: Some(json!({
            "demo": true,
            "demoId": "jbd:bank",
            "bank": {
                "nominalVoltage": 25.6,
                "branches": [
                    {"label": "String A", "series": series},
                    {"label": "String B", "series": [{"ah": 100}, {"ah": 100}]},
                    {"label": "Felicity 24 V", "series": [{"ah": 100}]}
                ]
            }
        })),
    }
}

fn tuya(id: &str, name: &str, kind: &str, local: bool, model: &str, ip: &str, extra: Value) -> DemoFound {
    DemoFound {
        model: Some(model.into()),
        mode: Some(if local { "local" } else { "cloud" }),
        detail: Some(if local { "On your network" } else { "Through the Tuya cloud" }.into()),
        metadata: Some(extra),
        ..found(
            &format!("tuya:{id}"),
            name,
            kind,
            if local {
                json!({"type":"tuya_local","deviceId": format!("demo-tuya-{id}"),"localKey":"demo-local-key","ip": ip,"protocolVersion":"3.4"})
            } else {
                json!({"type":"tuya_cloud","deviceId": format!("demo-tuya-{id}")})
            },
        )
    }
}

pub fn tuya_list() -> Vec<DemoFound> {
    vec![
        tuya("charger24", "24V charger", "tuya_plug", true, "Smart plug 16A", "192.0.2.21", json!({"demoWatts": 240})),
        tuya("starlink", "Starlink", "tuya_plug", true, "Smart plug 10A", "192.0.2.22", json!({"demoWatts": 55})),
        tuya("office", "Office network", "tuya_switch", true, "Smart switch", "192.0.2.23", json!({"demoWatts": 38})),
        tuya("pump", "Water pump", "tuya_plug", false, "Smart plug 16A", "", json!({"demoWatts": 380, "demoOn": false})),
        tuya("tank", "Water tank level", "tuya_sensor", false, "Liquid level sensor", "", json!({})),
    ]
}

fn tcl(id: &str, name: &str, on: bool) -> DemoFound {
    DemoFound {
        model: Some("TCL Elite 12000 BTU".into()),
        metadata: Some(json!({ "demoOn": on })),
        ..found(&format!("tcl:{id}"), name, "tcl_ac", json!({"type":"tcl_cloud","deviceId": format!("DEMO-TCL-{}", id.to_uppercase())}))
    }
}

pub fn tcl_list() -> Vec<DemoFound> {
    vec![tcl("living", "Living room AC", true), tcl("bedroom", "Bedroom AC", false)]
}

/// Cameras a network scan turns up.
pub const CAMERAS: [(&str, &str); 2] = [("192.168.1.40", "Backyard camera"), ("192.168.1.41", "Gate camera")];

fn digits_tail(host: &str, n: usize) -> String {
    let d: String = host.chars().filter(char::is_ascii_digit).collect();
    d[d.len().saturating_sub(n)..].to_string()
}

pub fn camera(host: &str, port: u16, username: &str) -> DemoFound {
    let name = CAMERAS.iter().find(|(h, _)| *h == host).map(|(_, n)| n.to_string()).unwrap_or_else(|| format!("Camera {host}"));
    DemoFound {
        model: Some("iM7 Full Color".into()),
        detail: Some(host.into()),
        ..found(
            &format!("intelbras:{host}"),
            &name,
            "intelbras_camera",
            json!({"type":"onvif","host": host,"port": port,"username": username,"profile":"sub",
                   "manufacturer":"Intelbras","model":"iM7 Full Color","serial": format!("DEMO{}", digits_tail(host, 6)),"firmware":"demo"}),
        )
    }
}

pub fn printer(host: &str, serial: &str) -> DemoFound {
    DemoFound {
        model: Some("P1S".into()),
        detail: Some(format!("{host} · {serial}")),
        ..found(
            &format!("bambu:{serial}"),
            "Bambu Lab P1S",
            "bambu_printer",
            json!({"type":"bambu_lan","host": host,"serial": serial,"accessCode":"demo"}),
        )
    }
}

pub fn car() -> DemoFound {
    DemoFound {
        model: Some("Song Plus DM-i".into()),
        ..found("byd:songplus", "BYD Song Plus", "byd_car", json!({"type":"byd_bridge","vehicleId":"Song Plus"}))
    }
}

pub fn label_printer(name: &str, model: &str) -> DemoFound {
    DemoFound {
        model: if model.is_empty() { None } else { Some(model.into()) },
        detail: Some(name.into()),
        online: None,
        ..found(
            &format!("label:{name}"),
            &if model.is_empty() { "Label printer".to_string() } else { format!("Label printer {model}") },
            "label_printer",
            json!({"type":"ble","name": name,"model": if model.is_empty() { "WP9525" } else { model }}),
        )
    }
}

/// The device row(s) a found item becomes. The Felicity plant brings its
/// battery bank along; a battery brings the 24 V bank.
pub fn build_devices(found: &DemoFound, name: &str, new_id: &mut dyn FnMut() -> String) -> (Device, Vec<Device>) {
    let is_battery = found.kind == "jbd_bms";
    let mut meta = found.metadata.clone().unwrap_or_else(|| json!({}));
    meta["demo"] = json!(true);
    meta["demoId"] = json!(found.demo_id);
    let device = Device {
        id: if is_battery { demo_battery_id(&found.demo_id) } else { new_id() },
        name: name.into(),
        kind: found.kind.clone(),
        enabled: true,
        last_seen: None,
        connection_info: found.connection_info.clone(),
        metadata: Some(meta),
    };
    let mut extras = vec![];
    if found.demo_id == "felicity:plant" {
        extras.push(Device {
            id: new_id(),
            name: "Main battery bank".into(),
            kind: "lifepo4_battery".into(),
            enabled: true,
            last_seen: None,
            connection_info: json!({"type":"virtual"}),
            metadata: Some(json!({
                "demo": true, "demoId": "felicity:bank", "role": "battery", "linkedInverterId": device.id,
                "storage": storage(19200.0, 10.0, Some(15), "15S 4×100Ah LiFePO4")
            })),
        });
    }
    if is_battery {
        extras.push(bank24());
    }
    (device, extras)
}

/// Everything a "full" demo seed pre-adds, by connector.
pub fn full_home() -> Vec<(&'static str, DemoFound)> {
    let mut v = vec![("felicity", felicity()), ("ecoflow", ecoflow()), ("srne", srne("WIFI-DEMO0001"))];
    v.extend(bms_list().into_iter().map(|f| ("jbd", f)));
    v.extend(tuya_list().into_iter().map(|f| ("tuya", f)));
    v.extend(tcl_list().into_iter().map(|f| ("tcl", f)));
    v.extend(CAMERAS.iter().map(|(h, _)| ("intelbras", camera(h, 80, "admin"))));
    v.push(("bambu", printer("192.168.1.60", "01P00A000000001")));
    v.push(("byd", car()));
    v
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn felicity_brings_its_bank_and_batteries_have_stable_ids() {
        let mut n = 0;
        let mut ids = || {
            n += 1;
            format!("id-{n}")
        };
        let (inv, extras) = build_devices(&felicity(), "Casa Solar", &mut ids);
        assert_eq!(inv.id, "id-1");
        assert_eq!(extras[0].metadata.as_ref().unwrap()["linkedInverterId"], json!("id-1"));
        let (bat, extras) = build_devices(&bms_list()[0], "Battery 1 (12 V)", &mut ids);
        assert_eq!(bat.id, "demo-battery-a");
        assert_eq!(extras[0].id, "demo-bank-24v");
    }

    #[test]
    fn camera_serial_uses_last_six_digits() {
        assert_eq!(camera("192.168.1.40", 80, "admin").connection_info["serial"], json!("DEMO168140"));
    }
}

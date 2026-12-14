//! Wiring of Unipower UPLFP48-100 battery banks: the master pack is read over
//! Modbus RTU through an RS485-to-TCP bridge (`connectionInfo`
//! `{"type":"unipower_rs485","host":…,"port":7020,"slaveId":1}`).

use std::sync::Arc;

use nunsolar_core::Device;
use nunsolar_unipower::{poll_interval_from_env, OnProblem, RtuBridge, UnipowerCollector, DEFAULT_PORT, DEFAULT_SLAVE_ID};
use serde_json::Value;

use super::util;
use crate::collectors::Collector;

/// A port or id given as a number or as text ("7020").
fn int_field(d: &Device, key: &str) -> Option<u64> {
    match d.connection_info.get(key)? {
        Value::Number(n) => n.as_u64(),
        Value::String(s) => s.trim().parse().ok(),
        _ => None,
    }
}

const NO_BRIDGE: &str = "The battery bank's RS485 bridge address is missing.";

/// The bridge a device is read through; None when the host is missing or the numbers are not valid.
pub fn bridge(d: &Device) -> Option<RtuBridge> {
    if d.connection_type() != "unipower_rs485" {
        return None;
    }
    let host = d.conn_str("host").map(str::trim).filter(|h| !h.is_empty())?;
    let absent = |k: &str| d.connection_info.get(k).map_or(true, Value::is_null);
    let port = if absent("port") { DEFAULT_PORT as u64 } else { int_field(d, "port")? };
    let slave_id = if absent("slaveId") { DEFAULT_SLAVE_ID as u64 } else { int_field(d, "slaveId")? };
    if !(1..=65535).contains(&port) || !(1..=247).contains(&slave_id) {
        return None;
    }
    Some(RtuBridge { host: host.to_string(), port: port as u16, slave_id: slave_id as u8 })
}

pub fn collector(d: &Device) -> Result<Box<dyn Collector>, String> {
    let bridge = bridge(d).ok_or_else(|| NO_BRIDGE.to_string())?;
    let id = d.id.clone();
    // Like the JBD batteries: problems are logged (the manager has no problem hook yet).
    let on_problem: OnProblem = Arc::new(move |p: Option<String>| {
        if let Some(reason) = p {
            tracing::warn!(device = %id, "Unipower bank problem: {reason}");
        }
    });
    let c = UnipowerCollector::new(&d.id, bridge, Some(on_problem));
    let interval = poll_interval_from_env();
    Ok(util::collector(move |sink| c.run(interval, sink)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn dev(ci: Value) -> Device {
        Device { id: "u".into(), name: "Bank".into(), kind: "unipower_bms".into(), connection_info: ci, enabled: true, last_seen: None, metadata: None }
    }

    #[test]
    fn reads_the_connection_info_with_defaults() {
        let b = bridge(&dev(json!({"type":"unipower_rs485","host":"100.108.160.34","port":7020,"slaveId":1}))).unwrap();
        assert_eq!(b, RtuBridge { host: "100.108.160.34".into(), port: 7020, slave_id: 1 });
        let b = bridge(&dev(json!({"type":"unipower_rs485","host":" 10.0.0.5 "}))).unwrap();
        assert_eq!((b.host.as_str(), b.port, b.slave_id), ("10.0.0.5", 7020, 1));
        let b = bridge(&dev(json!({"type":"unipower_rs485","host":"h","port":"8899","slaveId":"2"}))).unwrap();
        assert_eq!((b.port, b.slave_id), (8899, 2));
    }

    #[test]
    fn a_missing_or_invalid_bridge_is_refused() {
        for ci in [
            json!({"type":"unipower_rs485"}),
            json!({"type":"unipower_rs485","host":"h","port":0}),
            json!({"type":"unipower_rs485","host":"h","slaveId":300}),
            json!({"type":"jbd_ble","host":"h"}),
        ] {
            assert_eq!(bridge(&dev(ci.clone())), None, "{ci}");
        }
        assert_eq!(collector(&dev(json!({}))).err().as_deref(), Some(NO_BRIDGE));
    }
}

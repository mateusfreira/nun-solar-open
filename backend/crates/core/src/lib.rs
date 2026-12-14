//! Shared NunSolar types. Field names and JSON shapes match the public HTTP API
//! (camelCase), so any client written against the API keeps working.

pub mod status;

use serde::{Deserialize, Serialize};
use serde_json::Value;

pub mod device_type {
    pub const TUYA_SWITCH: &str = "tuya_switch";
    pub const TUYA_PLUG: &str = "tuya_plug";
    pub const TUYA_SENSOR: &str = "tuya_sensor";
    pub const FELICITY_INVERTER: &str = "felicity_inverter";
    pub const ECOFLOW_DELTA: &str = "ecoflow_delta";
    pub const NEST_CAMERA: &str = "nest_camera";
    pub const SRNE_CONTROLLER: &str = "srne_controller";
    pub const TCL_AC: &str = "tcl_ac";
    pub const BYD_CAR: &str = "byd_car";
    pub const INTELBRAS_CAMERA: &str = "intelbras_camera";
    pub const BAMBU_PRINTER: &str = "bambu_printer";
    pub const LABEL_PRINTER: &str = "label_printer";
    pub const SERVER: &str = "server";
    pub const JBD_BMS: &str = "jbd_bms";
    pub const BATTERY_BANK: &str = "battery_bank";
    pub const UNIPOWER_BMS: &str = "unipower_bms";
    pub const VIRTUAL: &str = "virtual";
}

/// A device. `connectionInfo` and `metadata` are kept as free-form JSON: each
/// connector reads the fields it owns (see the connector crates).
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct Device {
    pub id: String,
    pub name: String,
    #[serde(rename = "type")]
    pub kind: String,
    pub connection_info: Value,
    pub enabled: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_seen: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub metadata: Option<Value>,
}

impl Device {
    /// `connectionInfo.type`, e.g. "fsolar_cloud".
    pub fn connection_type(&self) -> &str {
        self.connection_info.get("type").and_then(Value::as_str).unwrap_or("")
    }
    pub fn conn_str(&self, field: &str) -> Option<&str> {
        self.connection_info.get(field).and_then(Value::as_str)
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct Reading {
    pub metric_name: String,
    pub value: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub unit: Option<String>,
}

impl Reading {
    pub fn new(metric: &str, value: f64, unit: Option<&str>) -> Self {
        Reading { metric_name: metric.to_string(), value, unit: unit.map(str::to_string) }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct ReadingBatch {
    pub device_id: String,
    pub timestamp: i64,
    pub readings: Vec<Reading>,
}

impl ReadingBatch {
    /// Same acceptance rule as the original `onReading`: a finite, positive
    /// timestamp and at least one finite reading.
    pub fn is_valid(&self) -> bool {
        self.timestamp > 0 && !self.readings.is_empty() && self.readings.iter().all(|r| r.value.is_finite())
    }
}

/// One stored sample, as returned by `/api/devices/:id/readings`.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct DeviceReading {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub id: Option<i64>,
    pub timestamp: i64,
    pub device_id: String,
    pub metric_name: String,
    pub value: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub unit: Option<String>,
}

pub mod event_type {
    pub const RULE_TRIGGERED: &str = "rule_triggered";
    pub const DEVICE_ONLINE: &str = "device_online";
    pub const DEVICE_OFFLINE: &str = "device_offline";
    pub const DEVICE_ERROR: &str = "device_error";
    pub const SYSTEM_START: &str = "system_start";
    pub const SYSTEM_ERROR: &str = "system_error";
    pub const ACTION_EXECUTED: &str = "action_executed";
    pub const ACTION_FAILED: &str = "action_failed";
    pub const ACTION_FALLBACK_EXECUTED: &str = "action_fallback_executed";
    pub const CAMERA_EVENT: &str = "camera_event";
    pub const PRINT_JOB: &str = "print_job";
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct EventLog {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub id: Option<i64>,
    pub timestamp: i64,
    #[serde(rename = "type")]
    pub kind: String,
    pub message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub metadata: Option<Value>,
}

impl EventLog {
    pub fn new(kind: &str, message: impl Into<String>, timestamp: i64) -> Self {
        EventLog { id: None, timestamp, kind: kind.to_string(), message: message.into(), metadata: None }
    }
}

/// A rule. `condition` and `actions` are stored as JSON and interpreted by the
/// rules crate, so the API returns exactly what the dashboard saved.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct Rule {
    pub id: String,
    pub name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    pub condition: Value,
    pub actions: Value,
    pub enabled: bool,
    pub cooldown_ms: i64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub last_triggered: Option<i64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub on_failure: Option<Value>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub on_failure_policy: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub retry_after_ms: Option<i64>,
}

pub fn now_ms() -> i64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_millis() as i64)
        .unwrap_or(0)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn device_round_trips_camel_case_json() {
        let v = json!({"id":"felicity-1","name":"Inverter","type":"felicity_inverter",
            "connectionInfo":{"type":"fsolar_cloud","slaveId":1},"enabled":true,"lastSeen":5});
        let d: Device = serde_json::from_value(v.clone()).unwrap();
        assert_eq!(d.kind, "felicity_inverter");
        assert_eq!(d.connection_type(), "fsolar_cloud");
        assert_eq!(serde_json::to_value(&d).unwrap(), v);
    }

    #[test]
    fn batch_validation_matches_on_reading_guard() {
        let ok = ReadingBatch { device_id: "a".into(), timestamp: 1, readings: vec![Reading::new("pv_power", 1.0, Some("W"))] };
        assert!(ok.is_valid());
        assert!(!ReadingBatch { timestamp: 0, ..ok.clone() }.is_valid());
        assert!(!ReadingBatch { readings: vec![], ..ok.clone() }.is_valid());
        assert!(!ReadingBatch { readings: vec![Reading::new("x", f64::NAN, None)], ..ok }.is_valid());
    }
}

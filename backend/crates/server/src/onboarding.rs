//! Device onboarding: connect (verify + list) → devices (add the chosen ones) →
//! status (are they reporting?). Clients only ever see a session id and opaque
//! device keys, so local keys and passwords never travel back out.

use std::collections::HashMap;
use std::sync::Mutex;

use futures_util::future::BoxFuture;
use nunsolar_core::status::{device_status, format_watts, Reads, Status};
use nunsolar_core::{Device, DeviceReading};
use nunsolar_demo::catalogue::DemoFound;
use rand::RngCore;
use serde_json::{json, Value};

use crate::collectors::CollectorStatus;

pub struct Field {
    pub key: &'static str,
    pub kind: &'static str,
    pub required: bool,
    pub default: Option<&'static str>,
    pub options: &'static [&'static str],
}

pub struct Descriptor {
    pub id: &'static str,
    pub brand: &'static str,
    pub fields: &'static [Field],
    pub device_types: &'static [&'static str],
    pub first_data_seconds: i64,
    pub can_scan: bool,
}

const fn f(key: &'static str, kind: &'static str, required: bool) -> Field {
    Field { key, kind, required, default: None, options: &[] }
}

pub const PROVIDER_IDS: [&str; 11] =
    ["felicity", "ecoflow", "srne", "jbd", "tuya", "tcl", "intelbras", "nest", "bambu", "byd", "label_printer"];

pub static CATALOGUE: &[Descriptor] = &[
    Descriptor {
        id: "felicity",
        brand: "Felicity Solar",
        fields: &[f("username", "email", true), f("password", "secret", true)],
        device_types: &["felicity_inverter"],
        first_data_seconds: 75,
        can_scan: false,
    },
    Descriptor {
        id: "ecoflow",
        brand: "EcoFlow",
        fields: &[
            f("accessKey", "text", true),
            f("secretKey", "secret", true),
            Field { key: "region", kind: "select", required: true, default: Some("global"), options: &["global", "eu", "us"] },
        ],
        device_types: &["ecoflow_delta"],
        first_data_seconds: 20,
        can_scan: false,
    },
    Descriptor {
        id: "srne",
        brand: "SRNE",
        fields: &[f("username", "email", true), f("password", "secret", true), f("clientId", "text", true)],
        device_types: &["srne_controller"],
        first_data_seconds: 45,
        can_scan: false,
    },
    Descriptor { id: "jbd", brand: "XiaoXiang", fields: &[], device_types: &["jbd_bms"], first_data_seconds: 20, can_scan: false },
    Descriptor {
        id: "tuya",
        brand: "Tuya",
        fields: &[
            f("accessKey", "text", true),
            f("secretKey", "secret", true),
            Field { key: "region", kind: "select", required: true, default: Some("us"), options: &["us", "us-e", "eu", "eu-w", "cn", "in"] },
        ],
        device_types: &["tuya_switch", "tuya_plug", "tuya_sensor"],
        first_data_seconds: 75,
        can_scan: false,
    },
    Descriptor {
        id: "tcl",
        brand: "TCL",
        fields: &[f("username", "email", true), f("password", "secret", true)],
        device_types: &["tcl_ac"],
        first_data_seconds: 75,
        can_scan: false,
    },
    Descriptor {
        id: "intelbras",
        brand: "Intelbras",
        fields: &[
            f("host", "host", true),
            Field { key: "username", kind: "text", required: true, default: Some("admin"), options: &[] },
            f("password", "secret", true),
            Field { key: "port", kind: "text", required: false, default: Some("80"), options: &[] },
        ],
        device_types: &["intelbras_camera"],
        first_data_seconds: 45,
        can_scan: true,
    },
    Descriptor { id: "nest", brand: "Google Nest", fields: &[], device_types: &["nest_camera"], first_data_seconds: 60, can_scan: false },
    Descriptor {
        id: "bambu",
        brand: "Bambu Lab",
        fields: &[f("host", "host", true), f("serial", "text", true), f("accessCode", "secret", true)],
        device_types: &["bambu_printer"],
        first_data_seconds: 20,
        can_scan: false,
    },
    Descriptor {
        id: "byd",
        brand: "BYD",
        fields: &[f("bridgeUrl", "text", true), f("bridgeToken", "secret", true)],
        device_types: &["byd_car"],
        first_data_seconds: 120,
        can_scan: false,
    },
    Descriptor {
        id: "label_printer",
        brand: "Label printer",
        fields: &[f("name", "text", true), Field { key: "model", kind: "text", required: false, default: Some("WP9525"), options: &[] }],
        device_types: &["label_printer"],
        first_data_seconds: 0,
        can_scan: false,
    },
];

pub fn descriptor(id: &str) -> Option<&'static Descriptor> {
    CATALOGUE.iter().find(|d| d.id == id)
}

/// Device types that never report readings: there is nothing to wait for.
pub const NO_COLLECTOR_TYPES: [&str; 4] = ["label_printer", "lifepo4_battery", "virtual", "battery_bank"];

pub fn expected_seconds_for(kind: &str) -> i64 {
    CATALOGUE.iter().find(|d| d.device_types.contains(&kind)).map_or(60, |d| d.first_data_seconds)
}

// ── Errors ───────────────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq)]
pub struct OnboardingError {
    pub code: &'static str,
    pub message: String,
    pub field: Option<String>,
}

impl OnboardingError {
    pub fn new(code: &'static str, message: impl Into<String>) -> Self {
        OnboardingError { code, message: message.into(), field: None }
    }
    pub fn field(mut self, f: &str) -> Self {
        self.field = Some(f.to_string());
        self
    }
    pub fn status(&self) -> u16 {
        match self.code {
            "invalid_input" => 400,
            "bad_credentials" => 401,
            "unknown_provider" => 404,
            "not_configured" | "not_available" => 409,
            "session_expired" => 410,
            "quota" => 429,
            "unreachable" => 502,
            "timeout" => 504,
            _ => 500,
        }
    }
    pub fn body(&self) -> Value {
        let mut b = json!({"error": self.message, "code": self.code});
        if let Some(f) = &self.field {
            b["field"] = json!(f);
        }
        b
    }
}

// ── Adapters ─────────────────────────────────────────────────────────────

#[derive(Debug, Clone)]
pub struct ProviderState {
    pub available: bool,
    pub unavailable_reason: Option<String>,
    pub connected: bool,
    pub account_label: Option<String>,
}

#[derive(Debug, Clone)]
pub struct FoundDevice {
    pub name: String,
    pub kind: String,
    pub model: Option<String>,
    pub detail: Option<String>,
    pub online: Option<bool>,
    pub mode: Option<String>,
    pub already_added: bool,
    pub existing_device_id: Option<String>,
    /// What the adapter needs to create the device (never sent to clients).
    pub payload: DemoFound,
}

pub struct AdapterResult {
    pub account_label: String,
    pub devices: Vec<FoundDevice>,
    pub warnings: Vec<Value>,
}

pub trait Adapter: Send + Sync {
    fn id(&self) -> &'static str;
    fn state(&self) -> ProviderState;
    fn connect<'a>(&'a self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>>;
    fn scan<'a>(&'a self, _devices: Vec<Device>) -> Option<BoxFuture<'a, Result<Vec<Value>, OnboardingError>>> {
        None
    }
    /// Device row + companion rows (e.g. the inverter's battery bank) per chosen item.
    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>>;
}

/// Connectors whose live integration is not wired on this server yet.
pub struct Unavailable(pub &'static str);

impl Adapter for Unavailable {
    fn id(&self) -> &'static str {
        self.0
    }
    fn state(&self) -> ProviderState {
        ProviderState {
            available: false,
            unavailable_reason: Some("This connector is not available on this server yet.".into()),
            connected: false,
            account_label: None,
        }
    }
    fn connect<'a>(&'a self, _: Option<HashMap<String, String>>, _: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async { Err(OnboardingError::new("not_available", "This connector is not available on this server yet.")) })
    }
    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>> {
        Box::pin(async move { items.iter().map(|_| Err(OnboardingError::new("not_available", "Not available."))).collect() })
    }
}

/// Strings only, trimmed (secrets as typed), defaults filled in, required checked.
pub fn clean_credentials(d: &Descriptor, raw: &Value) -> Result<HashMap<String, String>, OnboardingError> {
    let Some(obj) = raw.as_object() else {
        return Err(OnboardingError::new("invalid_input", "\"credentials\" must be an object of field name → value."));
    };
    let mut out = HashMap::new();
    for fd in d.fields {
        let v = obj.get(fd.key);
        if matches!(v, Some(Value::Object(_)) | Some(Value::Array(_))) {
            return Err(OnboardingError::new("invalid_input", format!("\"{}\" must be a text value.", fd.key)).field(fd.key));
        }
        let text = match v {
            None | Some(Value::Null) => String::new(),
            Some(Value::String(s)) => {
                if fd.kind == "secret" {
                    s.clone()
                } else {
                    s.trim().to_string()
                }
            }
            Some(other) => other.to_string(),
        };
        let val = if text.is_empty() { fd.default.unwrap_or("").to_string() } else { text };
        if fd.kind == "select" && !val.is_empty() && !fd.options.is_empty() && !fd.options.contains(&val.as_str()) {
            return Err(OnboardingError::new("invalid_input", format!("\"{}\" must be one of: {}.", fd.key, fd.options.join(", "))).field(fd.key));
        }
        out.insert(fd.key.to_string(), val);
    }
    let missing: Vec<&str> =
        d.fields.iter().filter(|fd| fd.required && out.get(fd.key).map_or(true, |v| v.trim().is_empty())).map(|fd| fd.key).collect();
    if let Some(first) = missing.first() {
        return Err(OnboardingError::new("invalid_input", format!("Missing: {}.", missing.join(", "))).field(first));
    }
    Ok(out)
}

// ── Sessions ─────────────────────────────────────────────────────────────

pub struct Session {
    pub provider: String,
    pub devices: Vec<(String, FoundDevice)>,
    pub expires_at: i64,
}

pub struct Sessions {
    inner: Mutex<HashMap<String, Session>>,
}

const SESSION_TTL_MS: i64 = 15 * 60_000;

fn token(bytes: usize) -> String {
    let mut b = vec![0u8; bytes];
    rand::thread_rng().fill_bytes(&mut b);
    b.iter().map(|x| format!("{x:02x}")).collect()
}

impl Sessions {
    pub fn new() -> Self {
        Sessions { inner: Mutex::new(HashMap::new()) }
    }

    pub fn create(&self, provider: &str, devices: Vec<FoundDevice>, now: i64) -> (String, Vec<(String, FoundDevice)>) {
        let mut m = self.inner.lock().unwrap();
        m.retain(|_, s| s.expires_at > now);
        while m.len() >= 200 {
            let oldest = m.iter().min_by_key(|(_, s)| s.expires_at).map(|(k, _)| k.clone());
            match oldest {
                Some(k) => m.remove(&k),
                None => break,
            };
        }
        let id = token(18);
        let keyed: Vec<(String, FoundDevice)> = devices.into_iter().map(|d| (token(9), d)).collect();
        m.insert(id.clone(), Session { provider: provider.into(), devices: keyed.clone(), expires_at: now + SESSION_TTL_MS });
        (id, keyed)
    }

    /// Runs `f` on the live session for this provider.
    pub fn with<R>(&self, id: &str, provider: &str, now: i64, f: impl FnOnce(&mut Session) -> R) -> Option<R> {
        let mut m = self.inner.lock().unwrap();
        let expired = m.get(id).map_or(false, |s| s.expires_at <= now);
        if expired {
            m.remove(id);
            return None;
        }
        m.get_mut(id).filter(|s| s.provider == provider).map(f)
    }

    pub fn clear(&self) {
        self.inner.lock().unwrap().clear();
    }
}

// ── Status ───────────────────────────────────────────────────────────────

fn to_reads(readings: &[DeviceReading]) -> Reads {
    readings.iter().map(|r| (r.metric_name.clone(), (r.value, r.timestamp))).collect()
}

/// One short line with real values, to show next to "Live".
pub fn summarize(kind: &str, readings: &[DeviceReading], now: i64) -> Option<String> {
    let r = to_reads(readings);
    let v = |m: &str| r.get(m).map(|x| x.0);
    let pct = |m: &str| v(m).map(|p| format!("battery {}%", (p + 0.5).floor() as i64));
    let join = |parts: Vec<Option<String>>| {
        let t: Vec<String> = parts.into_iter().flatten().collect();
        (!t.is_empty()).then(|| t.join(" · "))
    };
    match kind {
        "felicity_inverter" => join(vec![
            v("pv_power").map(|p| format!("{} solar", format_watts(p))),
            pct("battery_soc"),
            v("ac_output_power").map(|p| format!("{} in use", format_watts(p))),
        ]),
        "srne_controller" => join(vec![v("pv_power").map(|p| format!("{} solar", format_watts(p))), pct("battery_soc")]),
        "ecoflow_delta" => join(vec![pct("battery_soc"), v("output_power").map(|p| format!("{} out", format_watts(p)))]),
        _ => {
            let (s, t) = device_status(kind, &r, now);
            (s != Status::NoData).then_some(t)
        }
    }
}

pub fn device_status_json(device: &Device, collector: Option<CollectorStatus>, readings: &[DeviceReading], expected: i64, now: i64) -> Value {
    let mut base = json!({"id": device.id, "name": device.name, "type": device.kind, "expectedSeconds": expected});
    let mut set = |k: &str, v: Value| {
        if !v.is_null() {
            base[k] = v;
        }
    };
    if NO_COLLECTOR_TYPES.contains(&device.kind.as_str()) {
        set("expectedSeconds", json!(0));
        set("state", json!("ready"));
        set("summary", json!(summarize(&device.kind, readings, now)));
        return base;
    }
    if !device.enabled {
        set("state", json!("failed"));
        set("error", json!("This device is turned off (disabled), so nothing is reading it."));
        return base;
    }
    let Some(c) = collector else {
        set("state", json!("failed"));
        set("error", json!("Nothing is reading this device: its collector was never started on this server."));
        return base;
    };
    match c.state.as_str() {
        "starting" => set("state", json!("starting")),
        "retrying" => {
            set("state", json!("retrying"));
            set("error", json!(c.last_error));
        }
        "failed" | "disabled" => {
            set("state", json!("failed"));
            set("error", json!(c.last_error.unwrap_or_else(|| "The collector for this device is not running.".into())));
        }
        _ => {
            if let Some(p) = c.problem {
                set("state", json!("retrying"));
                set("error", json!(p));
            } else if let Some(first) = c.first_reading_at {
                set("state", json!("live"));
                set("firstReadingAt", json!(first));
                set("summary", json!(summarize(&device.kind, readings, now)));
            } else {
                set("state", json!("waiting"));
            }
        }
    }
    base
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn credentials_are_cleaned_and_checked() {
        let d = descriptor("ecoflow").unwrap();
        let c = clean_credentials(d, &json!({"accessKey":" ak ","secretKey":" s "})).unwrap();
        assert_eq!(c["accessKey"], "ak");
        assert_eq!(c["secretKey"], " s ", "secrets kept as typed");
        assert_eq!(c["region"], "global");
        let e = clean_credentials(d, &json!({"accessKey":"ak"})).unwrap_err();
        assert_eq!((e.code, e.message.as_str(), e.field.as_deref()), ("invalid_input", "Missing: secretKey.", Some("secretKey")));
        let e = clean_credentials(d, &json!({"accessKey":"a","secretKey":"b","region":"mars"})).unwrap_err();
        assert_eq!(e.message, "\"region\" must be one of: global, eu, us.");
    }

    #[test]
    fn summaries() {
        let r = |m: &str, v: f64| DeviceReading { id: None, timestamp: 1000, device_id: "x".into(), metric_name: m.into(), value: v, unit: None };
        assert_eq!(
            summarize("felicity_inverter", &[r("pv_power", 3200.0), r("battery_soc", 74.0), r("ac_output_power", 900.0)], 2000).unwrap(),
            "3.2 kW solar · battery 74% · 900 W in use"
        );
    }

    #[test]
    fn error_status_codes() {
        assert_eq!(OnboardingError::new("session_expired", "x").status(), 410);
        assert_eq!(OnboardingError::new("bad_credentials", "x").field("password").body()["field"], "password");
    }
}

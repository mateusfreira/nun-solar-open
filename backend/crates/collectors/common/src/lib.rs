//! What every connector crate shares: the [`Host`] a collector talks to
//! (settings, events, devices), the reading sink, onboarding errors, an HTTP
//! client, TLS helpers and a small MQTT 3.1.1 client.
//!
//! Connector crates never depend on the server: the server implements
//! [`Host`] over its store and live publisher, and wraps each connector's
//! `run` future into its collector manager.

pub mod modbus;
pub mod mqtt;
pub mod slow;
pub mod tls;

use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};
use std::time::Duration;

pub use nunsolar_core::{now_ms, Device, Reading, ReadingBatch};
use serde_json::Value;
use tokio::sync::mpsc::UnboundedSender;

/// Where a collector sends its readings.
pub type Sink = UnboundedSender<ReadingBatch>;

/// The server, as seen by a connector.
pub trait Host: Send + Sync {
    /// The whole settings table (same keys as the original NunSolar).
    fn settings(&self) -> BTreeMap<String, String>;
    /// Persists settings (e.g. a refreshed token, the Tuya daily call count).
    fn set_settings(&self, entries: BTreeMap<String, String>);
    /// Adds a row to the activity log and publishes it live.
    fn emit_event(&self, kind: &str, message: String, metadata: Option<Value>, timestamp: i64);
    fn devices(&self) -> Vec<Device>;
    fn device(&self, id: &str) -> Option<Device> {
        self.devices().into_iter().find(|d| d.id == id)
    }
    /// Stores a changed device row (e.g. a Tuya device found at a new address).
    fn update_device(&self, device: &Device);
    /// The configured IANA timezone.
    fn timezone(&self) -> String;
    /// The latest stored reading of each metric of a device: (metric, value, timestamp ms).
    /// A collector resumes from it after a restart (e.g. a smoke detector's event log).
    fn latest_readings(&self, _device_id: &str) -> Vec<(String, f64, i64)> {
        vec![]
    }
}

pub type HostRef = Arc<dyn Host>;

/// A non-empty setting value.
pub fn setting(host: &dyn Host, key: &str) -> Option<String> {
    host.settings().get(key).filter(|v| !v.is_empty()).cloned()
}

/// `parseInt(v) || default`, in seconds, as the original SETTINGS_MAP reads poll intervals.
pub fn poll_secs(settings: &BTreeMap<String, String>, key: &str, default_secs: u64) -> Duration {
    let n = settings.get(key).and_then(|v| parse_int_prefix(v)).filter(|n| *n > 0).map(|n| n as u64);
    Duration::from_secs(n.unwrap_or(default_secs))
}

/// JavaScript `parseInt`: leading integer of the trimmed text.
pub fn parse_int_prefix(v: &str) -> Option<i64> {
    let t = v.trim();
    let end = t.char_indices().find(|(i, c)| !(c.is_ascii_digit() || (*i == 0 && (*c == '-' || *c == '+')))).map_or(t.len(), |(i, _)| i);
    t[..end].parse().ok()
}

/// Sends one batch; fails when the server stopped listening (the collector should end).
pub fn send(sink: &Sink, device_id: &str, timestamp: i64, readings: Vec<Reading>) -> anyhow::Result<()> {
    if readings.is_empty() {
        return Ok(());
    }
    sink.send(ReadingBatch { device_id: device_id.to_string(), timestamp, readings })
        .map_err(|_| anyhow::anyhow!("reading sink closed"))
}

/// Shorthand for a reading.
pub fn r(metric: &str, value: f64, unit: &str) -> Reading {
    Reading::new(metric, value, if unit.is_empty() { None } else { Some(unit) })
}

// ── Onboarding errors ────────────────────────────────────────────────────

/// An onboarding failure with a contract code (same codes as the server's
/// `OnboardingError`: invalid_input, bad_credentials, not_configured,
/// not_available, quota, unreachable, timeout, failed).
#[derive(Debug, Clone, PartialEq)]
pub struct ConnError {
    pub code: &'static str,
    pub message: String,
    pub field: Option<String>,
}

impl ConnError {
    pub fn new(code: &'static str, message: impl Into<String>) -> Self {
        ConnError { code, message: message.into(), field: None }
    }
    pub fn field(mut self, f: &str) -> Self {
        self.field = Some(f.to_string());
        self
    }
}

impl std::fmt::Display for ConnError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for ConnError {}

fn cap(s: &str) -> String {
    let mut c = s.chars();
    match c.next() {
        Some(f) => f.to_uppercase().collect::<String>() + c.as_str(),
        None => String::new(),
    }
}

/// Removes secret values a vendor message might echo, and keeps it short.
pub fn scrub(text: &str, secrets: &[&str]) -> String {
    let mut out = text.to_string();
    for s in secrets {
        if s.len() >= 4 {
            out = out.replace(s, "•••");
        }
    }
    if out.chars().count() > 200 {
        out = out.chars().take(200).collect::<String>() + "…";
    }
    out
}

/// "p8…x3": enough to recognise a key, never enough to use it.
pub fn mask_key(key: &str) -> String {
    let chars: Vec<char> = key.chars().collect();
    if chars.len() <= 4 {
        "••••".into()
    } else {
        format!("{}{}…{}{}", chars[0], chars[1], chars[chars.len() - 2], chars[chars.len() - 1])
    }
}

/// The generic part of the original `mapProviderError`: timeouts, connection
/// failures and unexpected answers look the same for every vendor. Vendor
/// rules run before this, in each connector.
pub fn map_error(err: &anyhow::Error, who: &str, secrets: &[&str]) -> ConnError {
    if let Some(c) = err.downcast_ref::<ConnError>() {
        return c.clone();
    }
    let timed_out = err.chain().any(|e| {
        e.downcast_ref::<reqwest::Error>().map_or(false, |r| r.is_timeout())
            || e.downcast_ref::<tokio::time::error::Elapsed>().is_some()
            || e.downcast_ref::<std::io::Error>().map_or(false, |io| io.kind() == std::io::ErrorKind::TimedOut)
    });
    if timed_out {
        return ConnError::new("timeout", format!("{} did not answer in time. Check the connection and try again.", cap(who)));
    }
    let io_code = err.chain().find_map(|e| e.downcast_ref::<std::io::Error>().map(|io| io.kind()));
    let unreachable = err.chain().any(|e| e.downcast_ref::<reqwest::Error>().map_or(false, |r| r.is_connect()))
        || matches!(
            io_code,
            Some(std::io::ErrorKind::ConnectionRefused)
                | Some(std::io::ErrorKind::ConnectionReset)
                | Some(std::io::ErrorKind::ConnectionAborted)
                | Some(std::io::ErrorKind::NotConnected)
                | Some(std::io::ErrorKind::BrokenPipe)
                | Some(std::io::ErrorKind::AddrNotAvailable)
        );
    if unreachable {
        let code = io_code.map(|k| format!(" ({k:?})")).unwrap_or_default();
        return ConnError::new("unreachable", format!("Could not reach {who}{code}. Check the address and that this server can reach it."));
    }
    let decode = err.chain().any(|e| {
        e.downcast_ref::<serde_json::Error>().is_some() || e.downcast_ref::<reqwest::Error>().map_or(false, |r| r.is_decode())
    });
    if decode {
        return ConnError::new("unreachable", format!("{} answered with something unexpected. It may be down or blocking this server.", cap(who)));
    }
    ConnError::new("failed", format!("{} answered with an error: {}", cap(who), scrub(&format!("{err:#}"), secrets)))
}

/// Runs `fut` with a deadline; the timeout maps to the "timeout" onboarding code.
pub async fn with_timeout<T>(d: Duration, fut: impl std::future::Future<Output = anyhow::Result<T>>) -> anyhow::Result<T> {
    match tokio::time::timeout(d, fut).await {
        Ok(r) => r,
        Err(e) => Err(anyhow::Error::new(e)),
    }
}

/// The deadline of one vendor call during onboarding.
pub const ONBOARDING_TIMEOUT: Duration = Duration::from_secs(20);

/// An HTTP client (rustls, no OpenSSL) with a whole-request timeout.
pub fn http_client(timeout: Duration) -> reqwest::Client {
    reqwest::Client::builder().timeout(timeout).build().expect("http client")
}

// ── Test host ────────────────────────────────────────────────────────────

/// An in-memory [`Host`] for tests.
#[derive(Default)]
pub struct MemHost {
    pub settings: Mutex<BTreeMap<String, String>>,
    pub events: Mutex<Vec<(String, String, Option<Value>)>>,
    pub devices: Mutex<Vec<Device>>,
    pub tz: String,
}

impl MemHost {
    pub fn with_settings(pairs: &[(&str, &str)]) -> Arc<MemHost> {
        let h = MemHost { tz: "UTC".into(), ..Default::default() };
        {
            let mut s = h.settings.lock().unwrap();
            for (k, v) in pairs {
                s.insert(k.to_string(), v.to_string());
            }
        }
        Arc::new(h)
    }
}

impl Host for MemHost {
    fn settings(&self) -> BTreeMap<String, String> {
        self.settings.lock().unwrap().clone()
    }
    fn set_settings(&self, entries: BTreeMap<String, String>) {
        self.settings.lock().unwrap().extend(entries);
    }
    fn emit_event(&self, kind: &str, message: String, metadata: Option<Value>, _timestamp: i64) {
        self.events.lock().unwrap().push((kind.to_string(), message, metadata));
    }
    fn devices(&self) -> Vec<Device> {
        self.devices.lock().unwrap().clone()
    }
    fn update_device(&self, device: &Device) {
        let mut ds = self.devices.lock().unwrap();
        match ds.iter_mut().find(|d| d.id == device.id) {
            Some(d) => *d = device.clone(),
            None => ds.push(device.clone()),
        }
    }
    fn timezone(&self) -> String {
        if self.tz.is_empty() {
            "UTC".into()
        } else {
            self.tz.clone()
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn poll_interval_reads_like_parse_int() {
        let mut s = BTreeMap::new();
        s.insert("a".to_string(), "15".to_string());
        s.insert("b".to_string(), "abc".to_string());
        s.insert("c".to_string(), "0".to_string());
        s.insert("d".to_string(), " 7s".to_string());
        assert_eq!(poll_secs(&s, "a", 60), Duration::from_secs(15));
        assert_eq!(poll_secs(&s, "b", 60), Duration::from_secs(60));
        assert_eq!(poll_secs(&s, "c", 60), Duration::from_secs(60));
        assert_eq!(poll_secs(&s, "d", 60), Duration::from_secs(7));
        assert_eq!(poll_secs(&s, "missing", 5), Duration::from_secs(5));
    }

    #[test]
    fn scrub_and_mask() {
        assert_eq!(scrub("bad password hunter2!", &["hunter2"]), "bad password •••!");
        assert_eq!(mask_key("p8abcdx3"), "p8…x3");
        assert_eq!(mask_key("abc"), "••••");
    }

    #[test]
    fn error_mapping() {
        let e = anyhow::Error::new(std::io::Error::new(std::io::ErrorKind::ConnectionRefused, "refused"));
        assert_eq!(map_error(&e, "the camera", &[]).code, "unreachable");
        let e = anyhow::anyhow!("boom secret1");
        let m = map_error(&e, "felicity Solar", &["secret1"]);
        assert_eq!((m.code, m.message.as_str()), ("failed", "Felicity Solar answered with an error: boom •••"));
        let e = anyhow::Error::new(ConnError::new("bad_credentials", "no"));
        assert_eq!(map_error(&e, "x", &[]).code, "bad_credentials");
    }
}

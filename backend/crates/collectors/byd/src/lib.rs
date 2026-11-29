//! BYD car through the phone bridge: a small daemon next to a spare Android
//! phone that drives the real BYD app (BYD's cloud crypto is not reversible).
//!
//!   GET  /status[?force=1]  -> status      (60 s server-side cache)
//!   POST /lock | /unlock    -> action result
//!
//! Auth is a shared secret in the `X-Bridge-Token` header.

use std::time::Duration;

use nunsolar_collector_common::{now_ms, r, send, HostRef, Reading, Sink};
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// Vehicle status as returned by the bridge.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct BydStatus {
    #[serde(default)]
    pub soc: Option<f64>,
    #[serde(default)]
    pub range_km: Option<f64>,
    #[serde(default)]
    pub fuel: Option<f64>,
    #[serde(default)]
    pub locked: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub ts: Option<f64>,
}

/// Maps a vehicle status to readings (numeric only; unknown fields skipped).
pub fn status_to_readings(s: &BydStatus) -> Vec<Reading> {
    let mut out = vec![];
    if let Some(v) = s.soc {
        out.push(r("car_soc", v, "%"));
    }
    if let Some(v) = s.range_km {
        out.push(r("car_range", v, "km"));
    }
    if let Some(v) = s.fuel {
        out.push(r("car_fuel", v, "%"));
    }
    if let Some(l) = s.locked {
        out.push(r("car_locked", if l { 1.0 } else { 0.0 }, ""));
    }
    out
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BydAction {
    Lock,
    Unlock,
}

impl BydAction {
    pub fn as_str(self) -> &'static str {
        match self {
            BydAction::Lock => "lock",
            BydAction::Unlock => "unlock",
        }
    }
}

fn truthy(v: &Value) -> bool {
    match v {
        Value::Bool(b) => *b,
        _ => {
            let s = match v {
                Value::String(s) => s.to_lowercase(),
                other => other.to_string().to_lowercase(),
            };
            if ["1", "true", "on", "yes", "lock", "unlock"].contains(&s.as_str()) {
                s != "0" && s != "false"
            } else {
                s.trim().parse::<f64>().map_or(false, |n| n == 1.0)
            }
        }
    }
}

/// `{code:'lock', value:true}` → lock, `{code:'lock', value:false}` → unlock
/// (and vice versa). None when no lock/unlock command is present.
pub fn command_to_action(commands: &[(String, Value)]) -> Option<BydAction> {
    for (code, value) in commands {
        match code.to_lowercase().as_str() {
            "lock" => return Some(if truthy(value) { BydAction::Lock } else { BydAction::Unlock }),
            "unlock" => return Some(if truthy(value) { BydAction::Unlock } else { BydAction::Lock }),
            _ => {}
        }
    }
    None
}

/// Thin HTTP client for the bridge.
#[derive(Clone)]
pub struct BydBridgeClient {
    base_url: String,
    token: String,
    http: reqwest::Client,
}

impl BydBridgeClient {
    pub fn new(base_url: &str, token: &str, timeout: Duration) -> Self {
        BydBridgeClient {
            base_url: base_url.trim_end_matches('/').to_string(),
            token: token.to_string(),
            http: nunsolar_collector_common::http_client(timeout),
        }
    }

    async fn req(&self, path: &str, post: bool) -> anyhow::Result<Value> {
        let url = format!("{}{}", self.base_url, path);
        let b = if post { self.http.post(&url) } else { self.http.get(&url) };
        let res = b.header("X-Bridge-Token", &self.token).send().await?;
        if !res.status().is_success() {
            let st = res.status();
            anyhow::bail!("BYD bridge {} {} -> {} {}", if post { "POST" } else { "GET" }, path, st.as_u16(), st.canonical_reason().unwrap_or(""));
        }
        Ok(res.json().await?)
    }

    /// Battery / range / fuel / lock state (cached by the bridge unless `force`).
    pub async fn get_status(&self, force: bool) -> anyhow::Result<BydStatus> {
        let v = self.req(if force { "/status?force=1" } else { "/status" }, false).await?;
        Ok(serde_json::from_value(v)?)
    }

    pub async fn lock(&self) -> anyhow::Result<Value> {
        self.req("/lock", true).await
    }

    pub async fn unlock(&self) -> anyhow::Result<Value> {
        self.req("/unlock", true).await
    }
}

/// The bridge to use for a device: its own `connectionInfo.baseUrl`, else the
/// `byd_bridge_url` setting; the token is always `byd_bridge_token`.
pub fn client_for(device_base_url: Option<&str>, settings: &std::collections::BTreeMap<String, String>) -> Option<BydBridgeClient> {
    let token = settings.get("byd_bridge_token").cloned().unwrap_or_default();
    let timeout = Duration::from_secs(120);
    if let Some(u) = device_base_url.filter(|u| !u.is_empty()) {
        return Some(BydBridgeClient::new(u, &token, timeout));
    }
    let url = settings.get("byd_bridge_url").filter(|u| !u.is_empty())?;
    if token.is_empty() {
        return None;
    }
    Some(BydBridgeClient::new(url, &token, timeout))
}

/// Polls the car every `byd_poll_interval` seconds (default 120). Poll errors
/// are logged and retried at the next tick, like the original.
pub async fn run(device_id: String, client: BydBridgeClient, host: HostRef, sink: Sink) -> anyhow::Result<()> {
    let mut errors = 0u32;
    loop {
        match client.get_status(false).await {
            Ok(s) => {
                errors = 0;
                send(&sink, &device_id, now_ms(), status_to_readings(&s))?;
            }
            Err(e) => {
                errors += 1;
                if errors <= 2 {
                    tracing::warn!(device = %device_id, "BYD poll failed: {e:#}");
                } else {
                    tracing::error!(device = %device_id, "BYD poll failed: {e:#}");
                }
            }
        }
        let every = nunsolar_collector_common::poll_secs(&host.settings(), "byd_poll_interval", 120);
        tokio::time::sleep(every).await;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn st(soc: Option<f64>, range: Option<f64>, fuel: Option<f64>, locked: Option<bool>) -> BydStatus {
        BydStatus { soc, range_km: range, fuel, locked, ts: None }
    }

    #[test]
    fn maps_a_full_status_to_numeric_readings() {
        assert_eq!(
            status_to_readings(&st(Some(46.0), Some(233.0), Some(14.0), Some(false))),
            vec![r("car_soc", 46.0, "%"), r("car_range", 233.0, "km"), r("car_fuel", 14.0, "%"), r("car_locked", 0.0, "")]
        );
    }

    #[test]
    fn encodes_locked_true_as_1() {
        assert_eq!(status_to_readings(&st(None, None, None, Some(true))), vec![r("car_locked", 1.0, "")]);
    }

    #[test]
    fn skips_null_fields() {
        assert!(status_to_readings(&st(None, None, None, None)).is_empty());
        let s: BydStatus = serde_json::from_value(json!({"soc": null, "range_km": 10, "locked": null})).unwrap();
        assert_eq!(status_to_readings(&s), vec![r("car_range", 10.0, "km")]);
    }

    fn c(code: &str, v: Value) -> Vec<(String, Value)> {
        vec![(code.to_string(), v)]
    }

    #[test]
    fn command_to_action_maps_lock_and_unlock() {
        assert_eq!(command_to_action(&c("lock", json!(true))), Some(BydAction::Lock));
        assert_eq!(command_to_action(&c("unlock", json!(true))), Some(BydAction::Unlock));
        assert_eq!(command_to_action(&c("lock", json!(false))), Some(BydAction::Unlock));
        assert_eq!(command_to_action(&c("horn", json!(true))), None);
        assert_eq!(command_to_action(&c("LOCK", json!("on"))), Some(BydAction::Lock));
        assert_eq!(command_to_action(&c("lock", json!(1))), Some(BydAction::Lock));
    }

    #[test]
    fn client_selection() {
        let mut s = std::collections::BTreeMap::new();
        assert!(client_for(None, &s).is_none());
        s.insert("byd_bridge_url".into(), "http://bridge:8787/".into());
        assert!(client_for(None, &s).is_none(), "token required");
        s.insert("byd_bridge_token".into(), "t".into());
        assert_eq!(client_for(None, &s).unwrap().base_url, "http://bridge:8787");
        assert_eq!(client_for(Some("http://other"), &s).unwrap().base_url, "http://other");
    }
}

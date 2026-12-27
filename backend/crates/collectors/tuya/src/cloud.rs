//! Tuya cloud OpenAPI client: HMAC-SHA256 request signing, access token,
//! retries on transient network errors, and a hard daily call budget that is
//! persisted (settings) so restarts never reset it.

use std::sync::{Arc, Mutex};
use std::time::Duration;

use futures_util::future::BoxFuture;
use hmac::{Hmac, Mac};
use serde_json::{json, Value};
use sha2::{Digest, Sha256};

use crate::{DpStatus, ShadowProperty, TuyaClient};

/// Default daily cap. The IoT Core trial allows ~26,000 calls a month (~838 a
/// day); 500 a day leaves room for a bad day without losing the month.
pub const DEFAULT_TUYA_DAILY_BUDGET: u32 = 500;

/// Share of the daily budget kept for commands when no reserve is set.
const COMMAND_RESERVE_SHARE: f64 = 0.1;

/// What a request is for: readings stop before the budget is spent; commands
/// and safety reads (a smoke or gas detector's event log, its online flag) may
/// spend all of it, so a busy day never hides a fire or a leak.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CallKind {
    Read,
    Command,
    Safety,
}

/// One report from a device's log (v2.0 report-logs), with the time the device sent it.
#[derive(Debug, Clone, PartialEq)]
pub struct ReportLog {
    pub code: String,
    pub value: Value,
    pub event_time: i64,
}

const MAX_RETRIES: u32 = 3;
const QUOTA_PATTERNS: [&str; 5] = ["quota", "trial edition", "upgrade to the official", "rate limit", "too many request"];

/// The budget is spent or Tuya reported quota exhaustion: callers back off.
#[derive(Debug, Clone)]
pub struct TuyaQuotaError(pub String);

impl std::fmt::Display for TuyaQuotaError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}
impl std::error::Error for TuyaQuotaError {}

/// A network failure worth retrying (connection reset/refused, timeout, DNS).
#[derive(Debug, Clone)]
pub struct TransientError(pub String);

impl std::fmt::Display for TransientError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}
impl std::error::Error for TransientError {}

/// Where the day's request count lives between restarts (the settings table).
pub trait UsageStore: Send + Sync {
    fn load(&self) -> Option<(String, u32)>;
    fn save(&self, day: &str, count: u32);
}

/// Sends one (signed) request and returns the JSON answer `{success, result, msg}`.
pub trait Transport: Send + Sync {
    fn request<'a>(&'a self, method: &'a str, path: &'a str, body: Option<Value>) -> BoxFuture<'a, anyhow::Result<Value>>;
}

#[derive(Debug, Clone, PartialEq)]
pub struct TuyaCloudUsage {
    pub day: String,
    pub calls: u32,
    pub budget: u32,
    /// Calls of the budget kept for commands: readings stop at budget − command_reserve.
    pub command_reserve: u32,
    /// ms epoch until which every call is refused.
    pub paused_until: Option<i64>,
    /// ms epoch until which readings are refused (their share of the budget is
    /// spent; commands may still go through).
    pub reads_paused_until: Option<i64>,
}

fn utc_day(ms: i64) -> String {
    chrono::DateTime::from_timestamp_millis(ms).map(|d| d.format("%Y-%m-%d").to_string()).unwrap_or_default()
}

fn next_utc_midnight(ms: i64) -> i64 {
    let day = ms.div_euclid(86_400_000);
    (day + 1) * 86_400_000
}

struct Budget {
    day: String,
    calls: u32,
    warned: bool,
    reads_warned: bool,
    paused_until: i64,
}

pub struct TuyaCloudClient {
    transport: Arc<dyn Transport>,
    budget: u32,
    /// Readings are refused from this count on; the calls between it and the budget are for commands.
    read_limit: u32,
    state: Mutex<Budget>,
    store: Option<Arc<dyn UsageStore>>,
    retry_base: Duration,
}

impl TuyaCloudClient {
    pub fn new(transport: Arc<dyn Transport>, daily_budget: u32, store: Option<Arc<dyn UsageStore>>) -> Self {
        let today = utc_day(nunsolar_core::now_ms());
        let calls = store.as_ref().and_then(|s| s.load()).filter(|(d, _)| *d == today).map_or(0, |(_, c)| c);
        let budget = if daily_budget > 0 { daily_budget } else { DEFAULT_TUYA_DAILY_BUDGET };
        TuyaCloudClient {
            transport,
            budget,
            read_limit: budget,
            state: Mutex::new(Budget { day: today, calls, warned: false, reads_warned: false, paused_until: 0 }),
            store,
            retry_base: Duration::from_millis(500),
        }
        .with_command_reserve((budget as f64 * COMMAND_RESERVE_SHARE).round() as u32)
    }

    /// Calls of the daily budget that only commands may spend (default: a tenth
    /// of it). Readings stop at budget − reserve, so a switch still obeys on a
    /// day the readings used up their share. Never the whole budget.
    pub fn with_command_reserve(mut self, reserve: u32) -> Self {
        self.read_limit = self.budget - reserve.min(self.budget - 1);
        self
    }

    /// The real HTTP client for these keys.
    pub fn http(access_key: &str, secret_key: &str, base_url: &str, daily_budget: u32, store: Option<Arc<dyn UsageStore>>) -> Self {
        Self::new(Arc::new(HttpTransport::new(access_key, secret_key, base_url)), daily_budget, store)
    }

    #[cfg(test)]
    fn with_retry_base(mut self, d: Duration) -> Self {
        self.retry_base = d;
        self
    }

    fn roll_day(&self, b: &mut Budget) {
        let today = utc_day(nunsolar_core::now_ms());
        if today != b.day {
            b.day = today;
            b.calls = 0;
            b.warned = false;
            b.reads_warned = false;
            if let Some(s) = &self.store {
                s.save(&b.day, 0);
            }
        }
    }

    pub fn usage(&self) -> TuyaCloudUsage {
        let mut b = self.state.lock().unwrap();
        self.roll_day(&mut b);
        let now = nunsolar_core::now_ms();
        TuyaCloudUsage {
            day: b.day.clone(),
            calls: b.calls,
            budget: self.budget,
            command_reserve: self.budget - self.read_limit,
            paused_until: (b.paused_until > now).then_some(b.paused_until),
            reads_paused_until: (b.calls >= self.read_limit).then(|| next_utc_midnight(now)),
        }
    }

    pub fn is_quota_paused(&self) -> bool {
        self.state.lock().unwrap().paused_until > nunsolar_core::now_ms()
    }

    pub fn pause_for_quota(&self, ms: i64) {
        self.state.lock().unwrap().paused_until = nunsolar_core::now_ms() + ms;
        tracing::warn!(pause_ms = ms, "Tuya API paused due to quota exhaustion");
    }

    /// Counts one outgoing request (retries included). Past the budget the
    /// client pauses itself until midnight UTC. Readings stop earlier, at
    /// `read_limit`: the calls left are for commands, so a rule can still
    /// switch a plug off on a day the polling spent its share.
    fn spend(&self, label: &str, kind: CallKind) -> anyhow::Result<()> {
        let mut b = self.state.lock().unwrap();
        self.roll_day(&mut b);
        // Other clients (an onboarding candidate) share the persisted count.
        if let Some((day, count)) = self.store.as_ref().and_then(|s| s.load()) {
            if day == b.day && count > b.calls {
                b.calls = count;
            }
        }
        let now = nunsolar_core::now_ms();
        if kind == CallKind::Read && b.calls >= self.read_limit && b.calls < self.budget {
            if !b.reads_warned {
                b.reads_warned = true;
                tracing::warn!(calls = b.calls, budget = self.budget, kept_for_commands = self.budget - b.calls, "Tuya daily API budget for readings spent — only commands go through until midnight UTC");
            }
            return Err(TuyaQuotaError(format!(
                "Tuya daily API budget for readings spent ({}/{}, {} kept for commands) — {label} refused until midnight UTC",
                b.calls,
                self.budget,
                self.budget - b.calls
            ))
            .into());
        }
        if b.calls >= self.budget {
            if b.paused_until <= now {
                b.paused_until = next_utc_midnight(now);
                tracing::warn!(calls = b.calls, budget = self.budget, "Tuya daily API budget spent — refusing cloud calls until midnight UTC");
            }
            return Err(TuyaQuotaError(format!(
                "Tuya daily API budget spent ({}/{}) — {label} refused until midnight UTC",
                b.calls, self.budget
            ))
            .into());
        }
        b.calls += 1;
        if let Some(s) = &self.store {
            s.save(&b.day, b.calls);
        }
        if !b.warned && b.calls as f64 >= self.budget as f64 * 0.8 {
            b.warned = true;
            tracing::warn!(calls = b.calls, budget = self.budget, "Tuya daily API budget 80% spent");
        }
        Ok(())
    }

    fn check_pause(&self) -> anyhow::Result<()> {
        let until = self.state.lock().unwrap().paused_until;
        let now = nunsolar_core::now_ms();
        if until > now {
            let remaining = ((until - now) as f64 / 1000.0).ceil() as i64;
            return Err(TuyaQuotaError(format!("Tuya API paused — quota exceeded. Resuming in {remaining}s")).into());
        }
        Ok(())
    }

    /// Every request goes through here: it is where the daily budget is counted.
    #[allow(clippy::too_many_arguments)]
    async fn call(&self, label: &str, what: &str, method: &str, path: &str, body: Option<Value>, max_retries: u32, kind: CallKind) -> anyhow::Result<Value> {
        self.check_pause()?;
        let mut attempt = 0;
        loop {
            self.spend(label, kind)?;
            match self.transport.request(method, path, body.clone()).await {
                Ok(v) => return self.handle_result(v, what),
                Err(e) if e.downcast_ref::<TransientError>().is_some() && attempt < max_retries => {
                    let delay = self.retry_base * 2u32.pow(attempt);
                    tracing::warn!(err = %e, attempt = attempt + 1, "{label}: retrying after transient error");
                    tokio::time::sleep(delay).await;
                    attempt += 1;
                }
                Err(e) => return Err(e),
            }
        }
    }

    fn handle_result(&self, v: Value, what: &str) -> anyhow::Result<Value> {
        if v.get("success").and_then(Value::as_bool) == Some(true) {
            return Ok(v.get("result").cloned().unwrap_or(Value::Null));
        }
        let msg = v.get("msg").and_then(Value::as_str).unwrap_or("Unknown error").to_string();
        let lower = msg.to_lowercase();
        if QUOTA_PATTERNS.iter().any(|p| lower.contains(p)) {
            self.pause_for_quota(5 * 60 * 1000);
            return Err(TuyaQuotaError(format!("Tuya {what} error: {msg}")).into());
        }
        anyhow::bail!("Tuya {what} error: {msg}")
    }

    pub async fn device_status(&self, device_id: &str) -> anyhow::Result<Vec<DpStatus>> {
        let r = self.call("getDeviceStatus", "API", "GET", &format!("/v1.0/devices/{device_id}/status"), None, MAX_RETRIES, CallKind::Read).await?;
        Ok(parse_status(&r))
    }

    pub async fn shadow_properties(&self, device_id: &str) -> anyhow::Result<Vec<ShadowProperty>> {
        let r = self
            .call("getShadowProperties", "shadow properties", "GET", &format!("/v2.0/cloud/thing/{device_id}/shadow/properties"), None, MAX_RETRIES, CallKind::Read)
            .await?;
        Ok(r.get("properties")
            .and_then(Value::as_array)
            .map(|a| {
                a.iter()
                    .map(|p| ShadowProperty {
                        code: p.get("code").and_then(Value::as_str).filter(|c| !c.is_empty()).map(str::to_string),
                        dp_id: p.get("dp_id").and_then(Value::as_i64),
                        value: p.get("value").cloned().unwrap_or(Value::Null),
                    })
                    .collect()
            })
            .unwrap_or_default())
    }

    pub async fn set_state(&self, device_id: &str, commands: &[DpStatus]) -> anyhow::Result<()> {
        let cmds: Vec<Value> = commands.iter().map(|c| json!({"code": c.code, "value": c.value})).collect();
        self.call("setDeviceState", "command", "POST", &format!("/v1.0/devices/{device_id}/commands"), Some(json!({"commands": cmds})), MAX_RETRIES, CallKind::Command)
            .await?;
        Ok(())
    }

    /// Every report the device sent between two instants, oldest first, from the
    /// v2.0 report-logs API (one call per page of up to 100, at most `max_pages`).
    /// Unlike /status it keeps short events: an alarm that started and stopped
    /// between two polls is still in the log. A safety read.
    pub async fn report_logs(&self, device_id: &str, codes: &[&str], start_time: i64, end_time: i64, max_pages: u32) -> anyhow::Result<Vec<ReportLog>> {
        let mut logs = vec![];
        let mut last_row_key: Option<String> = None;
        for _ in 0..max_pages.max(1) {
            let mut path = format!("/v2.0/cloud/thing/{device_id}/report-logs?codes={}&start_time={start_time}&end_time={end_time}&size=100", codes.join(","));
            if let Some(k) = &last_row_key {
                path.push_str(&format!("&last_row_key={k}"));
            }
            let r = self.call("getReportLogs", "report logs", "GET", &path, None, MAX_RETRIES, CallKind::Safety).await?;
            logs.extend(parse_report_logs(&r));
            let next = r.get("last_row_key").and_then(Value::as_str).filter(|k| !k.is_empty());
            match (r.get("has_more").and_then(Value::as_bool), next) {
                (Some(true), Some(k)) => last_row_key = Some(k.to_string()),
                _ => break,
            }
        }
        logs.sort_by_key(|l| l.event_time);
        Ok(logs)
    }

    /// Whether the cloud sees the device online right now (a safety read: a gas
    /// detector going offline must be noticed on a busy day too).
    pub async fn device_online(&self, device_id: &str) -> anyhow::Result<bool> {
        let r = self.call("getOnline", "device info", "GET", &format!("/v1.0/devices/{device_id}"), None, MAX_RETRIES, CallKind::Safety).await?;
        Ok(r.get("online").and_then(Value::as_bool) == Some(true))
    }

    /// Devices linked to the cloud project. `retries: 0` = a single request.
    pub async fn list_devices(&self, retries: u32) -> anyhow::Result<Vec<Value>> {
        let r = self.call("listDevices", "list", "GET", "/v1.0/iot-01/associated-users/devices", None, retries, CallKind::Read).await?;
        Ok(r.get("devices").and_then(Value::as_array).cloned().unwrap_or_default())
    }
}

/// The `logs` of one report-logs page; entries without a code or a numeric time are skipped.
pub fn parse_report_logs(r: &Value) -> Vec<ReportLog> {
    r.get("logs")
        .and_then(Value::as_array)
        .map(|a| {
            a.iter()
                .filter_map(|l| {
                    Some(ReportLog {
                        code: l.get("code")?.as_str()?.to_string(),
                        value: l.get("value").cloned().unwrap_or(Value::Null),
                        event_time: l.get("event_time")?.as_i64()?,
                    })
                })
                .collect()
        })
        .unwrap_or_default()
}

pub fn parse_status(r: &Value) -> Vec<DpStatus> {
    r.as_array()
        .map(|a| {
            a.iter()
                .filter_map(|x| Some(DpStatus { code: x.get("code")?.as_str()?.to_string(), value: x.get("value").cloned().unwrap_or(Value::Null) }))
                .collect()
        })
        .unwrap_or_default()
}

impl TuyaClient for TuyaCloudClient {
    fn get_device_status<'a>(&'a self, device_id: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<DpStatus>>> {
        Box::pin(self.device_status(device_id))
    }
    fn set_device_state<'a>(&'a self, device_id: &'a str, commands: &'a [DpStatus]) -> BoxFuture<'a, anyhow::Result<()>> {
        Box::pin(self.set_state(device_id, commands))
    }
    fn supports_shadow(&self) -> bool {
        true
    }
    fn get_shadow_properties<'a>(&'a self, device_id: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<ShadowProperty>>> {
        Box::pin(self.shadow_properties(device_id))
    }
}

// ── Signed HTTP transport ────────────────────────────────────────────────

/// Tuya OpenAPI signing: `HMAC-SHA256(secret, clientId [+ accessToken] + t +
/// nonce + stringToSign)`, upper-case hex, where stringToSign is
/// `METHOD\nsha256(body)\n<signed headers>\n<path?sorted query>`.
pub fn sign(secret: &str, client_id: &str, access_token: &str, t: &str, nonce: &str, method: &str, body: &[u8], url: &str) -> String {
    let content_hash = hex::encode(Sha256::digest(body));
    let string_to_sign = format!("{method}\n{content_hash}\n\n{url}");
    let mut m = <Hmac<Sha256> as Mac>::new_from_slice(secret.as_bytes()).expect("hmac key");
    m.update(format!("{client_id}{access_token}{t}{nonce}{string_to_sign}").as_bytes());
    hex::encode_upper(m.finalize().into_bytes())
}

/// `/path?b=2&a=1` → `/path?a=1&b=2` (the signed URL has its query sorted).
pub fn sorted_url(path: &str) -> String {
    match path.split_once('?') {
        None => path.to_string(),
        Some((p, q)) => {
            let mut parts: Vec<&str> = q.split('&').filter(|s| !s.is_empty()).collect();
            parts.sort_by_key(|kv| kv.split('=').next().unwrap_or("").to_string());
            if parts.is_empty() {
                p.to_string()
            } else {
                format!("{p}?{}", parts.join("&"))
            }
        }
    }
}

pub struct HttpTransport {
    http: reqwest::Client,
    access_key: String,
    secret_key: String,
    base_url: String,
    token: tokio::sync::Mutex<Option<(String, i64)>>,
}

impl HttpTransport {
    pub fn new(access_key: &str, secret_key: &str, base_url: &str) -> Self {
        HttpTransport {
            http: nunsolar_collector_common::http_client(Duration::from_secs(20)),
            access_key: access_key.into(),
            secret_key: secret_key.into(),
            base_url: base_url.trim_end_matches('/').into(),
            token: tokio::sync::Mutex::new(None),
        }
    }

    fn transient(e: reqwest::Error) -> anyhow::Error {
        if e.is_connect() || e.is_timeout() || e.is_request() {
            anyhow::Error::new(TransientError(format!("{e}")))
        } else {
            anyhow::Error::new(e)
        }
    }

    async fn send(&self, method: &str, path: &str, body: Option<&Value>, token: &str) -> anyhow::Result<Value> {
        let t = nunsolar_core::now_ms().to_string();
        let url = sorted_url(path);
        let body_bytes = body.map(|b| serde_json::to_vec(b).unwrap_or_default()).unwrap_or_default();
        let sig = sign(&self.secret_key, &self.access_key, token, &t, "", method, &body_bytes, &url);
        let mut req = self
            .http
            .request(method.parse().unwrap_or(reqwest::Method::GET), format!("{}{}", self.base_url, url))
            .header("client_id", &self.access_key)
            .header("sign", sig)
            .header("t", &t)
            .header("sign_method", "HMAC-SHA256")
            .header("nonce", "")
            .header("Dev_lang", "Rust");
        if !token.is_empty() {
            req = req.header("access_token", token);
        }
        if body.is_some() {
            req = req.header("Content-Type", "application/json").body(body_bytes);
        }
        let res = req.send().await.map_err(Self::transient)?;
        Ok(res.json::<Value>().await?)
    }

    async fn access_token(&self, force: bool) -> anyhow::Result<String> {
        let mut tok = self.token.lock().await;
        if let (false, Some((t, exp))) = (force, tok.as_ref()) {
            if *exp > nunsolar_core::now_ms() + 60_000 {
                return Ok(t.clone());
            }
        }
        let v = self.send("GET", "/v1.0/token?grant_type=1", None, "").await?;
        if v.get("success").and_then(Value::as_bool) != Some(true) {
            let code = v.get("code").map(|c| c.to_string()).unwrap_or_default();
            let msg = v.get("msg").and_then(Value::as_str).unwrap_or("");
            anyhow::bail!("GET_TOKEN_FAILED {code}, {msg}");
        }
        let r = v.get("result").cloned().unwrap_or(Value::Null);
        let t = r.get("access_token").and_then(Value::as_str).unwrap_or("").to_string();
        let expire = r.get("expire_time").and_then(Value::as_i64).unwrap_or(3600);
        *tok = Some((t.clone(), nunsolar_core::now_ms() + expire * 1000));
        Ok(t)
    }
}

impl Transport for HttpTransport {
    fn request<'a>(&'a self, method: &'a str, path: &'a str, body: Option<Value>) -> BoxFuture<'a, anyhow::Result<Value>> {
        Box::pin(async move {
            let token = self.access_token(false).await?;
            let v = self.send(method, path, body.as_ref(), &token).await?;
            // 1010: token invalid / expired — fetch a new one once.
            if v.get("code").and_then(Value::as_i64) == Some(1010) {
                let token = self.access_token(true).await?;
                return self.send(method, path, body.as_ref(), &token).await;
            }
            Ok(v)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicU32, Ordering};

    struct Stub {
        calls: AtomicU32,
        fail_first: AtomicU32,
    }

    impl Transport for Stub {
        fn request<'a>(&'a self, _m: &'a str, _p: &'a str, _b: Option<Value>) -> BoxFuture<'a, anyhow::Result<Value>> {
            Box::pin(async move {
                self.calls.fetch_add(1, Ordering::SeqCst);
                if self.fail_first.load(Ordering::SeqCst) > 0 {
                    self.fail_first.fetch_sub(1, Ordering::SeqCst);
                    return Err(TransientError("socket hang up".into()).into());
                }
                Ok(json!({"success": true, "result": [{"code": "switch_1", "value": true}]}))
            })
        }
    }

    #[derive(Default)]
    struct Saves {
        saved: Option<(String, u32)>,
        log: Mutex<Vec<(String, u32)>>,
    }
    impl UsageStore for Saves {
        fn load(&self) -> Option<(String, u32)> {
            self.saved.clone()
        }
        fn save(&self, day: &str, count: u32) {
            self.log.lock().unwrap().push((day.to_string(), count));
        }
    }

    fn today() -> String {
        utc_day(nunsolar_core::now_ms())
    }

    fn make(budget: u32, saved: Option<(String, u32)>) -> (TuyaCloudClient, Arc<Stub>, Arc<Saves>) {
        let stub = Arc::new(Stub { calls: AtomicU32::new(0), fail_first: AtomicU32::new(0) });
        let saves = Arc::new(Saves { saved, ..Default::default() });
        let c = TuyaCloudClient::new(stub.clone(), budget, Some(saves.clone() as Arc<dyn UsageStore>)).with_retry_base(Duration::from_millis(5));
        (c, stub, saves)
    }

    #[tokio::test]
    async fn counts_every_request_and_persists_the_count() {
        let (c, stub, saves) = make(10, None);
        c.device_status("d1").await.unwrap();
        c.set_state("d1", &[DpStatus { code: "switch_1".into(), value: json!(true) }]).await.unwrap();
        assert_eq!(stub.calls.load(Ordering::SeqCst), 2);
        assert_eq!(c.usage(), TuyaCloudUsage { day: today(), calls: 2, budget: 10, command_reserve: 1, paused_until: None, reads_paused_until: None });
        assert_eq!(saves.log.lock().unwrap().last().unwrap(), &(today(), 2));
    }

    #[test]
    fn starts_from_the_persisted_count_of_the_same_day() {
        let (c, _, _) = make(10, Some((today(), 7)));
        assert_eq!(c.usage().calls, 7);
        let (fresh, _, _) = make(10, Some(("2000-01-01".into(), 7)));
        assert_eq!(fresh.usage().calls, 0);
    }

    #[tokio::test]
    async fn refuses_calls_past_the_budget_until_midnight_utc_without_touching_the_network() {
        let (c, stub, _) = make(3, None);
        for _ in 0..3 {
            c.device_status("d1").await.unwrap();
        }
        let err = c.device_status("d1").await.unwrap_err();
        assert!(err.downcast_ref::<TuyaQuotaError>().is_some());
        assert!(err.to_string().contains("daily API budget spent (3/3)"), "{err}");
        assert_eq!(stub.calls.load(Ordering::SeqCst), 3);
        assert!(c.is_quota_paused());
        let until = c.usage().paused_until.unwrap();
        let now = nunsolar_core::now_ms();
        assert!(until > now);
        assert!(until <= next_utc_midnight(now));
        let e = c.set_state("d1", &[DpStatus { code: "switch_1".into(), value: json!(false) }]).await.unwrap_err();
        assert!(e.downcast_ref::<TuyaQuotaError>().is_some());
        assert_eq!(stub.calls.load(Ordering::SeqCst), 3);
    }

    fn off() -> [DpStatus; 1] {
        [DpStatus { code: "switch_1".into(), value: json!(false) }]
    }

    #[tokio::test]
    async fn keeps_a_share_of_the_budget_for_commands_readings_stop_first() {
        let (c, stub, _) = make(10, None);
        let c = c.with_command_reserve(3);
        for _ in 0..7 {
            c.device_status("d1").await.unwrap();
        }
        // The 8th reading is refused without touching the network: the last 3 calls are for commands.
        let err = c.device_status("d1").await.unwrap_err();
        assert!(err.downcast_ref::<TuyaQuotaError>().is_some());
        assert!(err.to_string().contains("budget for readings spent (7/10, 3 kept for commands)"), "{err}");
        assert!(c.list_devices(0).await.unwrap_err().downcast_ref::<TuyaQuotaError>().is_some());
        assert!(c.shadow_properties("d1").await.unwrap_err().downcast_ref::<TuyaQuotaError>().is_some());
        assert_eq!(stub.calls.load(Ordering::SeqCst), 7);
        // Readings are paused, the client as a whole is not.
        assert!(!c.is_quota_paused());
        let u = c.usage();
        assert_eq!((u.calls, u.budget, u.command_reserve, u.paused_until), (7, 10, 3, None));
        assert!(u.reads_paused_until.unwrap() > nunsolar_core::now_ms());

        // Commands spend the calls that were kept…
        for _ in 0..3 {
            c.set_state("d1", &off()).await.unwrap();
        }
        assert_eq!(stub.calls.load(Ordering::SeqCst), 10);
        // …and never go past the budget itself.
        assert!(c.set_state("d1", &off()).await.unwrap_err().downcast_ref::<TuyaQuotaError>().is_some());
        assert_eq!(stub.calls.load(Ordering::SeqCst), 10);
        assert!(c.is_quota_paused());
        assert!(c.usage().paused_until.is_some());
    }

    #[tokio::test]
    async fn keeps_a_tenth_of_the_budget_for_commands_by_default() {
        let (c, _, _) = make(0, None);
        let u = c.usage();
        assert_eq!((u.budget, u.command_reserve, u.reads_paused_until), (DEFAULT_TUYA_DAILY_BUDGET, DEFAULT_TUYA_DAILY_BUDGET / 10, None));
        let (late, _, _) = make(0, Some((today(), DEFAULT_TUYA_DAILY_BUDGET - 50)));
        assert!(late.usage().reads_paused_until.is_some());
        assert_eq!(late.usage().paused_until, None);
        assert!(late.device_status("d1").await.unwrap_err().downcast_ref::<TuyaQuotaError>().is_some());
        late.set_state("d1", &off()).await.unwrap();
    }

    #[tokio::test]
    async fn a_reserve_can_never_swallow_the_whole_budget() {
        let (c, _, _) = make(4, None);
        let c = c.with_command_reserve(99);
        assert_eq!(c.usage().command_reserve, 3);
        c.device_status("d1").await.unwrap();
        assert!(c.device_status("d1").await.unwrap_err().downcast_ref::<TuyaQuotaError>().is_some());
    }

    #[tokio::test]
    async fn counts_retries_as_calls_too() {
        let (c, stub, _) = make(10, None);
        stub.fail_first.store(1, Ordering::SeqCst);
        c.device_status("d1").await.unwrap();
        assert_eq!(stub.calls.load(Ordering::SeqCst), 2);
        assert_eq!(c.usage().calls, 2);
    }

    #[test]
    fn defaults_to_a_budget_that_stays_well_under_the_trial_plan() {
        let (c, _, _) = make(0, None);
        assert_eq!(c.usage().budget, DEFAULT_TUYA_DAILY_BUDGET);
        assert!(DEFAULT_TUYA_DAILY_BUDGET * 31 < 26000);
    }

    #[test]
    fn quota_messages_pause_the_client() {
        let (c, _, _) = make(10, None);
        let e = c.handle_result(json!({"success": false, "msg": "Your Trial Edition quota is used up"}), "API").unwrap_err();
        assert!(e.downcast_ref::<TuyaQuotaError>().is_some());
        assert!(c.is_quota_paused());
        let e = c.handle_result(json!({"success": false, "msg": "permission deny"}), "list").unwrap_err();
        assert_eq!(e.to_string(), "Tuya list error: permission deny");
    }

    #[test]
    fn signature_follows_the_openapi_scheme() {
        let s = sign(
            "4a8c21b5b4fd453e8b0b6c3f1c9b5a3d",
            "1KAD46OrT9HafiKdsXeg",
            "",
            "1588925778000",
            "5138cc3a9033d69856923fd07b491173",
            "GET",
            b"",
            "/v1.0/token?grant_type=1",
        );
        assert_eq!(s.len(), 64);
        assert!(s.chars().all(|c| c.is_ascii_hexdigit() && !c.is_ascii_lowercase()));
        // Deterministic and sensitive to every input.
        assert_eq!(s, sign("4a8c21b5b4fd453e8b0b6c3f1c9b5a3d", "1KAD46OrT9HafiKdsXeg", "", "1588925778000", "5138cc3a9033d69856923fd07b491173", "GET", b"", "/v1.0/token?grant_type=1"));
        assert_ne!(s, sign("4a8c21b5b4fd453e8b0b6c3f1c9b5a3d", "1KAD46OrT9HafiKdsXeg", "tok", "1588925778000", "5138cc3a9033d69856923fd07b491173", "GET", b"", "/v1.0/token?grant_type=1"));
        // A business call (access token + JSON body), checked against an independent
        // implementation (Python hmac/hashlib).
        let body = br#"{"commands":[{"code":"switch_1","value":true}]}"#;
        assert_eq!(
            sign("4a8c21b5b4fd453e8b0b6c3f1c9b5a3d", "1KAD46OrT9HafiKdsXeg", "tok123", "1588925778000", "", "POST", body, "/v1.0/devices/eb1/commands"),
            "32CE1E83D08FE2044A38733AF8D3609E8613848DC8CC1EF04BC0380B2F7C3104"
        );
        // Body hash of an empty body is SHA-256("").
        assert_eq!(hex::encode(Sha256::digest(b"")), "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
    }

    /// Answers report-logs pages in turn and records the paths asked for.
    struct Pages {
        pages: Mutex<Vec<Value>>,
        paths: Mutex<Vec<String>>,
    }
    impl Transport for Pages {
        fn request<'a>(&'a self, _m: &'a str, p: &'a str, _b: Option<Value>) -> BoxFuture<'a, anyhow::Result<Value>> {
            Box::pin(async move {
                self.paths.lock().unwrap().push(p.to_string());
                let mut pages = self.pages.lock().unwrap();
                let page = if pages.is_empty() { json!({"logs": [], "has_more": false}) } else { pages.remove(0) };
                Ok(json!({"success": true, "result": page}))
            })
        }
    }

    #[tokio::test]
    async fn report_logs_follow_the_pages_oldest_first_and_may_spend_the_command_reserve() {
        let pages = Arc::new(Pages {
            pages: Mutex::new(vec![
                json!({"logs": [{"code": "smoke_sensor_status", "value": "alarm", "event_time": 300}, {"code": "bad"}], "has_more": true, "last_row_key": "K1"}),
                json!({"logs": [{"code": "battery_state", "value": "high", "event_time": 100}], "has_more": false}),
            ]),
            paths: Mutex::new(vec![]),
        });
        // Budget 10, 3 kept for commands, 7 already spent by readings: a reading would be refused.
        let c = TuyaCloudClient::new(pages.clone(), 10, Some(Arc::new(Saves { saved: Some((today(), 7)), ..Default::default() }) as Arc<dyn UsageStore>)).with_command_reserve(3);
        assert!(c.device_status("d").await.is_err());
        let logs = c.report_logs("dev1", &["smoke_sensor_status", "battery_state"], 1, 2, 5).await.unwrap();
        assert_eq!(logs.iter().map(|l| (l.code.as_str(), l.event_time)).collect::<Vec<_>>(), [("battery_state", 100), ("smoke_sensor_status", 300)]);
        let paths = pages.paths.lock().unwrap().clone();
        assert_eq!(paths[0], "/v2.0/cloud/thing/dev1/report-logs?codes=smoke_sensor_status,battery_state&start_time=1&end_time=2&size=100");
        assert!(paths[1].ends_with("&last_row_key=K1"), "{}", paths[1]);
        // The online check is a safety read too.
        pages.pages.lock().unwrap().push(json!({"online": true, "id": "dev1"}));
        assert!(c.device_online("dev1").await.unwrap());
        assert_eq!(c.usage().calls, 10);
    }

    #[test]
    fn signed_url_sorts_the_query() {
        assert_eq!(sorted_url("/v1.0/x?b=2&a=1"), "/v1.0/x?a=1&b=2");
        assert_eq!(sorted_url("/v1.0/x"), "/v1.0/x");
    }
}

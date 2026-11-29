//! Reverse-engineered SRNE cloud client (protocol from the SRNE Android app,
//! v9.2). Plain HTTP + a long-lived JWT: `POST app/accountlogin/` returns the
//! token; `GET mqtt/getclients/?clientid=…` returns the device row (data
//! server, online status, a cached snapshot); `<serverip>:3000/client/realtimedata`
//! returns fresh Modbus blocks (0x0100 telemetry, 0xE001 parameters). Writes
//! are Modbus frames published through `mqttmanager/publishamessage`, params
//! AES-encrypted.

use std::sync::{Arc, Mutex};
use std::time::Duration;

use futures_util::future::BoxFuture;
use md5::{Digest, Md5};
use nunsolar_collector_common::{now_ms, Reading};
use serde_json::{json, Value};

use crate::crypto::aes_encrypt;
use crate::registers::{build_charge_switch_frame, build_load_frame, build_write_frame, decode_telemetry, parse_hex_words};
use crate::settings::{decode_settings, diff_writes, plan_writes, SettingWrite, SrneSettings, SrneSettingsTarget};

pub const DEFAULT_BASE: &str = "http://www.srne.net:9006/api";
/// The cached getclients snapshot is only used when it is this fresh.
const CACHED_MAX_AGE_MS: i64 = 10 * 60_000;

#[derive(Debug, Clone)]
pub struct HttpReq {
    pub method: &'static str,
    pub url: String,
    pub headers: Vec<(String, String)>,
    pub body: Option<Value>,
}

/// One JSON request (any HTTP status; the body is what counts, like the original's `res.json()`).
pub type HttpFn = Arc<dyn Fn(HttpReq) -> BoxFuture<'static, anyhow::Result<Value>> + Send + Sync>;

pub fn reqwest_http(timeout: Duration) -> HttpFn {
    let client = nunsolar_collector_common::http_client(timeout);
    Arc::new(move |req: HttpReq| {
        let client = client.clone();
        Box::pin(async move {
            let mut b = if req.method == "POST" { client.post(&req.url) } else { client.get(&req.url) };
            for (k, v) in &req.headers {
                b = b.header(k.as_str(), v.as_str());
            }
            if let Some(body) = &req.body {
                b = b.json(body);
            }
            let res = b.send().await?;
            Ok(res.json::<Value>().await?)
        })
    })
}

#[derive(Debug, Clone, PartialEq)]
pub struct SrneConfig {
    pub username: String,
    pub password: String,
    /// WiFi/BT logger id shown in the SRNE app, e.g. "WIFI-874D4E14".
    pub client_id: String,
    pub base_url: Option<String>,
}

pub struct Telemetry {
    pub readings: Vec<Reading>,
    pub online: bool,
    pub data_time: Option<String>,
    pub settings: Option<SrneSettings>,
}

pub struct ApplyResult {
    pub writes: Vec<SettingWrite>,
    pub not_applied: Vec<SettingWrite>,
    pub settings: Option<SrneSettings>,
}

pub struct ApplyOpts {
    pub pause: Duration,
    pub verify_timeout: Duration,
    pub verify_every: Duration,
}

impl Default for ApplyOpts {
    fn default() -> Self {
        ApplyOpts { pause: Duration::from_secs(3), verify_timeout: Duration::from_secs(90), verify_every: Duration::from_secs(10) }
    }
}

/// deviceId = clientId without its transport prefix (WIFI-/BT-).
pub fn device_id_of(client_id: &str) -> String {
    let l = client_id.to_lowercase();
    if l.starts_with("wifi-") {
        client_id[5..].to_string()
    } else if l.starts_with("bt-") {
        client_id[3..].to_string()
    } else {
        client_id.to_string()
    }
}

fn md5_hex(s: &str) -> String {
    hex::encode(Md5::digest(s.as_bytes()))
}

fn code_of(v: &Value) -> i64 {
    v.get("code").and_then(|c| c.as_i64().or_else(|| c.as_str().and_then(|s| s.parse().ok()))).unwrap_or(-1)
}

fn msg_or_code(v: &Value) -> String {
    match v.get("msg").and_then(Value::as_str) {
        Some(m) => m.to_string(),
        None => code_of(v).to_string(),
    }
}

fn str_of(v: Option<&Value>) -> String {
    match v {
        Some(Value::String(s)) => s.clone(),
        Some(Value::Null) | None => String::new(),
        Some(other) => other.to_string(),
    }
}

/// SRNE cloud timestamps: epoch (s/ms) or "YYYY-MM-DD HH:mm:ss[ mmm]" in UTC+8.
/// Unknown → 0 (= too old).
pub fn parse_cloud_time(v: &Value) -> i64 {
    match v {
        Value::Number(n) => {
            let n = n.as_f64().unwrap_or(0.0);
            (if n < 1e12 { n * 1000.0 } else { n }) as i64
        }
        Value::String(s) if !s.is_empty() => {
            if s.bytes().all(|b| b.is_ascii_digit()) {
                return parse_cloud_time(&json!(s.parse::<f64>().unwrap_or(0.0)));
            }
            let t = s.trim();
            if t.len() < 19 {
                return 0;
            }
            let (date, rest) = t.split_at(10);
            let sep = rest.as_bytes()[0];
            if sep != b' ' && sep != b'T' {
                return 0;
            }
            let time = &rest[1..9.min(rest.len())];
            let ms_part = &rest[9.min(rest.len())..];
            let ms = if ms_part.is_empty() {
                0
            } else {
                let m = &ms_part[1..];
                if !(ms_part.starts_with(' ') || ms_part.starts_with('.')) || m.is_empty() || m.len() > 3 || !m.bytes().all(|b| b.is_ascii_digit()) {
                    return 0;
                }
                format!("{m:0<3}").parse::<i64>().unwrap_or(0)
            };
            match chrono::NaiveDateTime::parse_from_str(&format!("{date} {time}"), "%Y-%m-%d %H:%M:%S") {
                Ok(dt) => dt.and_utc().timestamp_millis() - 8 * 3_600_000 + ms,
                Err(_) => 0,
            }
        }
        _ => 0,
    }
}

fn extract_block(org: &Value, start: &str) -> Option<String> {
    for dev in org.get("data")?.as_array()? {
        for mb in dev.get("modbus").and_then(Value::as_array).into_iter().flatten() {
            let sa = mb.get("startaddress").and_then(Value::as_str).unwrap_or("").to_lowercase();
            let rd = mb.get("returndata").and_then(Value::as_str).unwrap_or("");
            if sa == start && !rd.is_empty() {
                return Some(rd.to_string());
            }
        }
    }
    None
}

fn decode_settings_block(hex: Option<String>) -> Option<SrneSettings> {
    decode_settings(&parse_hex_words(&hex?)?).ok()
}

pub struct SrneCloudClient {
    pub config: SrneConfig,
    base: String,
    http: HttpFn,
    token: Mutex<Option<String>>,
    serverip: Mutex<Option<String>>,
    /// Latest parameter block seen (no extra cloud call), with when.
    pub last_settings: Mutex<Option<(SrneSettings, i64)>>,
}

impl SrneCloudClient {
    pub fn new(config: SrneConfig) -> Self {
        Self::with_http(config, reqwest_http(Duration::from_secs(30)))
    }

    pub fn with_http(config: SrneConfig, http: HttpFn) -> Self {
        let base = config.base_url.clone().filter(|b| !b.is_empty()).unwrap_or_else(|| DEFAULT_BASE.to_string());
        SrneCloudClient { config, base, http, token: Mutex::new(None), serverip: Mutex::new(None), last_settings: Mutex::new(None) }
    }

    async fn login(&self) -> anyhow::Result<String> {
        let body = (self.http)(HttpReq {
            method: "POST",
            url: format!("{}/app/accountlogin/", self.base),
            headers: vec![("Content-Type".into(), "application/json".into())],
            body: Some(json!({"username": self.config.username, "password": self.config.password})),
        })
        .await?;
        let token = body.pointer("/data/token").and_then(Value::as_str).filter(|t| !t.is_empty());
        match (code_of(&body), token) {
            (2000, Some(t)) => {
                *self.token.lock().unwrap() = Some(t.to_string());
                tracing::info!(client_id = %self.config.client_id, "SRNE cloud logged in");
                Ok(t.to_string())
            }
            _ => anyhow::bail!("SRNE login failed: {}", msg_or_code(&body)),
        }
    }

    async fn token(&self) -> anyhow::Result<String> {
        let t = self.token.lock().unwrap().clone();
        match t {
            Some(t) => Ok(t),
            None => self.login().await,
        }
    }

    async fn authed(&self, method: &'static str, path: &str, payload: Option<Value>) -> anyhow::Result<Value> {
        for attempt in 0..2 {
            let token = self.token().await?;
            let mut headers = vec![("Authorization".to_string(), format!("JWT {token}"))];
            if payload.is_some() {
                headers.push(("Content-Type".into(), "application/json".into()));
            }
            let body = (self.http)(HttpReq { method, url: format!("{}/{}", self.base, path), headers, body: payload.clone() }).await?;
            let c = code_of(&body);
            // Token expired / invalid → re-login once.
            if (c == 4001 || c == 401) && attempt == 0 {
                *self.token.lock().unwrap() = None;
                continue;
            }
            return Ok(body);
        }
        unreachable!()
    }

    async fn fetch_client_row(&self) -> anyhow::Result<Value> {
        let q = format!("mqtt/getclients/?clientid={}", urlencode(&self.config.client_id));
        let body = self.authed("GET", &q, None).await?;
        let rows = body.pointer("/data/data").and_then(Value::as_array).cloned().unwrap_or_default();
        let row = rows
            .iter()
            .find(|r| r.get("clientid").and_then(Value::as_str) == Some(self.config.client_id.as_str()))
            .or_else(|| rows.first())
            .cloned()
            .ok_or_else(|| anyhow::anyhow!("SRNE device {} not found on the account", self.config.client_id))?;
        if let Some(ip) = row.get("serverip").and_then(Value::as_str) {
            *self.serverip.lock().unwrap() = Some(ip.to_string());
        }
        Ok(row)
    }

    /// Publishes a Modbus write to the device's command topic through the
    /// cloud's MQTT relay. `cmddesc` mirrors the app ("setrelay" for the load,
    /// "set" for parameters).
    async fn publish_modbus(&self, frame: &[u8], cmddesc: &str) -> anyhow::Result<()> {
        let row = self.fetch_client_row().await?;
        let serviceip = str_of(row.get("serverip"));
        if serviceip.is_empty() {
            anyhow::bail!("SRNE: device serverip unknown, cannot send command");
        }
        if str_of(row.get("connectstatus")) != "1" {
            anyhow::bail!("SRNE: controller is offline in the SRNE cloud");
        }
        let payload = json!({"cmd": "2", "cmddesc": cmddesc, "data": {"modbus": hex::encode(frame)}}).to_string();
        let params = aes_encrypt(
            &json!({"serviceip": serviceip, "topic": format!("{}-R", device_id_of(&self.config.client_id)), "payload": payload}).to_string(),
        );
        let body = self.authed("POST", "mqttmanager/publishamessage/", Some(json!({"paramters": params}))).await?;
        if code_of(&body) != 2000 {
            anyhow::bail!("SRNE publish failed: {}", msg_or_code(&body));
        }
        Ok(())
    }

    /// Load output on/off (FF 06 010A 000[01]).
    pub async fn set_load(&self, on: bool) -> anyhow::Result<()> {
        self.publish_modbus(&build_load_frame(0xff, on), "setrelay").await?;
        tracing::info!(client_id = %self.config.client_id, on, "SRNE load command sent");
        Ok(())
    }

    /// Restart charging: charge/discharge switch (DF00) off, wait, on. Callers
    /// should run it in its own task so the switch always comes back on.
    pub async fn restart(&self, pause: Duration) -> anyhow::Result<()> {
        tracing::warn!(client_id = %self.config.client_id, "SRNE restart: charge switch off");
        self.publish_modbus(&build_charge_switch_frame(0xff, false), "set").await?;
        tokio::time::sleep(pause).await;
        self.publish_modbus(&build_charge_switch_frame(0xff, true), "set").await?;
        tracing::warn!(client_id = %self.config.client_id, "SRNE restart: charge switch on");
        Ok(())
    }

    /// Verifies credentials and that the client id resolves to a device:
    /// (device name, online).
    pub async fn test_connection(&self) -> anyhow::Result<(Option<String>, bool)> {
        let row = self.fetch_client_row().await?;
        let name = row.get("devicename").and_then(Value::as_str).filter(|s| !s.is_empty()).map(str::to_string);
        Ok((name, str_of(row.get("connectstatus")) == "1"))
    }

    /// Fresh realtime data from the device's data server (port 3000).
    /// Static app-auth header: md5("srne|<ts>|srne1688").
    async fn fetch_fresh_org(&self, serverip: &str) -> anyhow::Result<(Value, Option<String>)> {
        let ts = now_ms().to_string();
        let body = (self.http)(HttpReq {
            method: "POST",
            url: format!("http://{serverip}:3000/client/realtimedata"),
            headers: vec![
                ("Content-Type".into(), "application/json".into()),
                ("username".into(), "srne".into()),
                ("password".into(), md5_hex(&format!("srne|{ts}|srne1688"))),
                ("time".into(), ts),
            ],
            body: Some(json!({"clientid": self.config.client_id, "deviceid": device_id_of(&self.config.client_id), "serviceip": serverip})),
        })
        .await?;
        let org = body.get("orgindata").filter(|o| !o.is_null()).cloned().ok_or_else(|| anyhow::anyhow!("SRNE realtimedata: no orgindata"))?;
        Ok((org, body.get("updatetime").and_then(Value::as_str).map(str::to_string)))
    }

    /// Fetch + decode the realtime telemetry (fresh, with a recent-cache fallback).
    pub async fn get_telemetry(&self) -> anyhow::Result<Telemetry> {
        let row = self.fetch_client_row().await?;
        let online = str_of(row.get("connectstatus")) == "1";
        let serverip = self.serverip.lock().unwrap().clone();
        let mut org: Option<Value> = None;
        let mut data_time = None;
        if let Some(ip) = serverip {
            match self.fetch_fresh_org(&ip).await {
                Ok((o, t)) if extract_block(&o, "0100").is_some() => {
                    org = Some(o);
                    data_time = t;
                }
                Ok(_) => {}
                Err(e) => tracing::warn!(client_id = %self.config.client_id, "SRNE fresh realtime fetch failed, falling back to cached: {e:#}"),
            }
        }
        // The cached snapshot can be days old (replaying it wrote ghost samples): only when recent.
        if org.is_none() {
            if let Some(cached) = row.get("clientNewData").and_then(Value::as_str) {
                let age = now_ms() - parse_cloud_time(row.get("clientNewDataTime").unwrap_or(&Value::Null));
                if age <= CACHED_MAX_AGE_MS {
                    if let Ok(o) = serde_json::from_str::<Value>(cached) {
                        org = Some(o);
                        data_time = row.get("clientNewDataTime").and_then(Value::as_str).map(str::to_string);
                    }
                }
            }
        }
        let org = org.ok_or_else(|| anyhow::anyhow!("SRNE: no fresh 0x0100 telemetry block"))?;
        let block = extract_block(&org, "0100").ok_or_else(|| anyhow::anyhow!("SRNE: no fresh 0x0100 telemetry block"))?;
        let regs = parse_hex_words(&block).ok_or_else(|| anyhow::anyhow!("SRNE: bad telemetry frame"))?;
        let settings = decode_settings_block(extract_block(&org, "e001"));
        if let Some(s) = &settings {
            *self.last_settings.lock().unwrap() = Some((s.clone(), now_ms()));
        }
        Ok(Telemetry { readings: decode_telemetry(&regs)?, online, data_time, settings })
    }

    /// Fresh read of the parameter block (E001…).
    pub async fn get_settings(&self) -> anyhow::Result<SrneSettings> {
        if self.serverip.lock().unwrap().is_none() {
            self.fetch_client_row().await?;
        }
        let ip = self.serverip.lock().unwrap().clone().ok_or_else(|| anyhow::anyhow!("SRNE: device serverip unknown"))?;
        let (org, _) = self.fetch_fresh_org(&ip).await?;
        let s = decode_settings_block(extract_block(&org, "e001")).ok_or_else(|| anyhow::anyhow!("SRNE: parameter block (E001) unavailable"))?;
        *self.last_settings.lock().unwrap() = Some((s.clone(), now_ms()));
        Ok(s)
    }

    /// Reads the current block, plans the minimal safe write order, publishes
    /// the writes one by one, then re-reads until every value took.
    pub async fn apply_settings(&self, target: &SrneSettingsTarget, opts: ApplyOpts) -> anyhow::Result<ApplyResult> {
        let current = self.get_settings().await?;
        let writes = plan_writes(&current, target)?;
        if writes.is_empty() {
            return Ok(ApplyResult { writes, not_applied: vec![], settings: Some(current) });
        }
        for (i, w) in writes.iter().enumerate() {
            if i > 0 {
                tokio::time::sleep(opts.pause).await;
            }
            tracing::warn!(client_id = %self.config.client_id, reg = format!("{:x}", w.reg), key = w.key, from = w.from, to = w.value, "SRNE setting write");
            self.publish_modbus(&build_write_frame(0xff, w.reg, w.value as u16), "set").await?;
        }
        let mut after = None;
        let mut not_applied = writes.clone();
        let deadline = tokio::time::Instant::now() + opts.verify_timeout;
        loop {
            let left = deadline.saturating_duration_since(tokio::time::Instant::now());
            tokio::time::sleep(opts.verify_every.min(left)).await;
            match self.get_settings().await {
                Ok(s) => {
                    not_applied = diff_writes(&s, &writes);
                    after = Some(s);
                }
                Err(e) => tracing::warn!("SRNE settings verify read failed: {e:#}"),
            }
            if not_applied.is_empty() || tokio::time::Instant::now() >= deadline {
                break;
            }
        }
        if !not_applied.is_empty() {
            tracing::error!(client_id = %self.config.client_id, "SRNE settings did not all apply");
        }
        Ok(ApplyResult { writes, not_applied, settings: after })
    }
}

fn urlencode(s: &str) -> String {
    s.bytes()
        .map(|b| match b {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'_' | b'.' | b'!' | b'~' | b'*' | b'\'' | b'(' | b')' => (b as char).to_string(),
            _ => format!("%{b:02X}"),
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::crypto::aes_decrypt;
    use crate::registers::crc16;
    use crate::settings::key_index;
    use crate::settings::tests::{E001_12V, E001_24V};

    const TELEMETRY: &str = "ff0346006400f700001b1900f70000000001c900000000000100a400a4000000000000000000000000000000000128003a001d00002ecd00001fd60004d1ef00033026800004000000c8c2";

    struct Cloud {
        connectstatus: &'static str,
        e001: Mutex<String>,
        fresh_fails: bool,
        published: Mutex<Vec<Value>>,
    }

    fn stub(cloud: Arc<Cloud>) -> HttpFn {
        Arc::new(move |req: HttpReq| {
            let c = cloud.clone();
            Box::pin(async move {
                if req.url.ends_with("/app/accountlogin/") {
                    return Ok(json!({"code": 2000, "data": {"token": "t"}}));
                }
                if req.url.contains("mqtt/getclients/") {
                    let cached = json!({"data": [{"modbus": [{"startaddress": "0100", "returndata": TELEMETRY}]}]}).to_string();
                    return Ok(json!({"code": 2000, "data": {"data": [{
                        "clientid": "WIFI-874D4E14", "serverip": "1.2.3.4", "connectstatus": c.connectstatus,
                        "clientNewDataTime": "2025-12-05 10:51:52 908", "clientNewData": cached,
                    }]}}));
                }
                if req.url.ends_with(":3000/client/realtimedata") {
                    if c.fresh_fails {
                        anyhow::bail!("connect timeout");
                    }
                    let e = c.e001.lock().unwrap().clone();
                    return Ok(json!({"updatetime": "x", "orgindata": {"data": [{"modbus": [
                        {"startaddress": "0100", "returndata": TELEMETRY},
                        {"startaddress": "e001", "returndata": e},
                    ]}]}}));
                }
                if req.url.ends_with("mqttmanager/publishamessage/") {
                    let p = req.body.unwrap()["paramters"].as_str().unwrap().to_string();
                    c.published.lock().unwrap().push(serde_json::from_str(&aes_decrypt(&p)?)?);
                    return Ok(json!({"code": 2000}));
                }
                anyhow::bail!("unexpected {}", req.url)
            })
        })
    }

    fn cloud(connectstatus: &'static str, e001: &str, fresh_fails: bool) -> Arc<Cloud> {
        Arc::new(Cloud { connectstatus, e001: Mutex::new(e001.into()), fresh_fails, published: Mutex::new(vec![]) })
    }

    fn client(c: &Arc<Cloud>) -> SrneCloudClient {
        SrneCloudClient::with_http(
            SrneConfig { username: "u".into(), password: "p".into(), client_id: "WIFI-874D4E14".into(), base_url: None },
            stub(c.clone()),
        )
    }

    fn modbus_of(p: &Value) -> (Value, String) {
        let payload: Value = serde_json::from_str(p["payload"].as_str().unwrap()).unwrap();
        let m = payload["data"]["modbus"].as_str().unwrap().to_string();
        (payload, m)
    }

    #[tokio::test]
    async fn restart_turns_the_charge_switch_off_then_on_with_the_set_envelope() {
        let c = cloud("1", E001_24V, false);
        client(&c).restart(Duration::from_millis(1)).await.unwrap();
        let published = c.published.lock().unwrap().clone();
        assert_eq!(published.len(), 2);
        let m: Vec<String> = published.iter().map(|p| modbus_of(p).1[..12].to_string()).collect();
        assert_eq!(m, vec!["ff06df000000", "ff06df000001"]);
        assert!(published.iter().all(|p| {
            let (pl, _) = modbus_of(p);
            pl["cmd"] == "2" && pl["cmddesc"] == "set"
        }));
        assert_eq!(published[0]["serviceip"], "1.2.3.4");
        assert_eq!(published[0]["topic"], "874D4E14-R");
    }

    #[tokio::test]
    async fn restart_refuses_when_offline_and_sends_nothing() {
        let c = cloud("0", E001_24V, false);
        let e = client(&c).restart(Duration::from_millis(1)).await.unwrap_err();
        assert!(e.to_string().contains("offline"));
        assert!(c.published.lock().unwrap().is_empty());
    }

    #[test]
    fn parses_the_cloud_time_format() {
        let t = parse_cloud_time(&json!("2025-12-05 10:51:52 908"));
        assert_eq!(chrono::DateTime::from_timestamp_millis(t).unwrap().to_rfc3339_opts(chrono::SecondsFormat::Millis, true), "2025-12-05T02:51:52.908Z");
        assert_eq!(parse_cloud_time(&Value::Null), 0);
        assert_eq!(parse_cloud_time(&json!(1_700_000_000)), 1_700_000_000_000);
    }

    #[tokio::test]
    async fn does_not_replay_a_stale_cached_snapshot() {
        let c = cloud("1", E001_12V, true);
        let e = client(&c).get_telemetry().await.err().unwrap();
        assert!(e.to_string().contains("no fresh"), "{e}");
    }

    #[tokio::test]
    async fn returns_decoded_settings_with_the_telemetry() {
        let c = cloud("1", E001_12V, false);
        let cl = client(&c);
        let t = cl.get_telemetry().await.unwrap();
        assert_eq!(t.settings.unwrap().system_voltage_detected, 12);
        assert_eq!(cl.last_settings.lock().unwrap().as_ref().unwrap().0.volt("overDischarge"), 11.1);
        assert!(t.readings.iter().any(|r| r.metric_name == "battery_voltage"));
    }

    fn with_words(frame: &str, changes: &[(u16, u16)]) -> String {
        let mut words = parse_hex_words(frame).unwrap();
        for (reg, v) in changes {
            words[(reg - 0xe001) as usize] = *v;
        }
        let mut body = vec![0xff, 0x03, (words.len() * 2) as u8];
        for w in &words {
            body.push((w >> 8) as u8);
            body.push(*w as u8);
        }
        let c = crc16(&body);
        body.push(c as u8);
        body.push((c >> 8) as u8);
        hex::encode(body)
    }

    #[tokio::test]
    async fn apply_settings_publishes_in_order_then_verifies() {
        let c = cloud("1", E001_24V, false);
        let target = SrneSettingsTarget {
            volts: vec![
                (key_index("overDischarge").unwrap(), 24.0),
                (key_index("overDischargeReturn").unwrap(), 25.8),
                (key_index("underVoltageWarning").unwrap(), 24.4),
            ],
            ..Default::default()
        };
        let opts = || ApplyOpts { pause: Duration::ZERO, verify_every: Duration::from_millis(1), verify_timeout: Duration::from_millis(200) };
        let res = client(&c).apply_settings(&target, opts()).await.unwrap();
        let m: Vec<String> = c.published.lock().unwrap().iter().map(|p| modbus_of(p).1[..12].to_string()).collect();
        assert_eq!(m, vec!["ff06e00b0081", "ff06e00c007a", "ff06e00d0078"]);
        assert_eq!(res.not_applied.iter().map(|w| w.key).collect::<Vec<_>>(), vec!["overDischargeReturn", "underVoltageWarning", "overDischarge"]);

        *c.e001.lock().unwrap() = with_words(E001_24V, &[(0xe00b, 0x81), (0xe00c, 0x7a), (0xe00d, 0x78)]);
        let ok = client(&c).apply_settings(&target, opts()).await.unwrap();
        assert!(ok.writes.is_empty());
        assert_eq!(ok.settings.unwrap().volt("overDischarge"), 24.0);
    }
}

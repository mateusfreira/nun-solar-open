//! TCL Home cloud client: account login → cloud URLs → SaaS + Cognito tokens →
//! temporary AWS credentials → the AC's AWS IoT device shadow over HTTPS
//! (SigV4-signed). Reverse-engineered, unofficial API (ported from community
//! work: nemesa/ha-tcl-home-unofficial-integration, DavidIlie/tcl-home-ac).

use std::collections::HashMap;
use std::sync::{Arc, LazyLock, Mutex};
use std::time::Duration;

use base64::Engine;
use md5::{Digest, Md5};
use rand::Rng;
use serde_json::{json, Map, Value};

use crate::sigv4::{self, Credentials};

const LOGIN_URL: &str = "https://pa.account.tcl.com/account/login?clientId=54148614";
const CLOUD_URL_GET: &str = "https://prod-center.aws.tcljd.com/v3/global/cloud_url_get";
const APP_ID: &str = "wx6e1af3fa84fbe523";

pub fn md5_hex(s: &str) -> String {
    hex::encode(Md5::digest(s.as_bytes()))
}

fn nonce(n: usize) -> String {
    let mut rng = rand::thread_rng();
    (0..n).map(|_| char::from(b"abcdefghijklmnopqrstuvwxyz0123456789"[rng.gen_range(0..36)])).collect()
}

/// The claims of a JWT (empty object when it does not decode).
pub fn jwt_payload(token: &str) -> Value {
    let engine = base64::engine::GeneralPurpose::new(
        &base64::alphabet::URL_SAFE,
        base64::engine::GeneralPurposeConfig::new().with_decode_padding_mode(base64::engine::DecodePaddingMode::Indifferent),
    );
    token
        .split('.')
        .nth(1)
        .and_then(|p| engine.decode(p.replace('+', "-").replace('/', "_")).ok())
        .and_then(|b| serde_json::from_slice(&b).ok())
        .unwrap_or_else(|| json!({}))
}

/// `…​.iot.<region>.amazonaws.com` → region.
pub fn region_from_endpoint(endpoint: &str) -> Option<String> {
    let lower = endpoint.to_lowercase();
    let i = lower.find(".iot.")?;
    let rest = &lower[i + 5..];
    let j = rest.find(".amazonaws.com")?;
    let region = &rest[..j];
    (!region.is_empty() && region.chars().all(|c| c.is_ascii_alphanumeric() || c == '-')).then(|| region.to_string())
}

/// The HTTPS data-plane host: the wss MQTT endpoint without scheme, port or path.
pub fn data_host(mqtt_endpoint: Option<&str>, region: &str) -> String {
    let e = mqtt_endpoint.filter(|e| !e.is_empty()).map(str::to_string).unwrap_or_else(|| format!("data-ats.iot.{region}.amazonaws.com"));
    let no_scheme = match e.find("://") {
        Some(i) if e[..i].chars().all(|c| c.is_ascii_alphabetic()) => e[i + 3..].to_string(),
        _ => e,
    };
    let no_path = no_scheme.split('/').next().unwrap_or("").to_string();
    match no_path.rsplit_once(':') {
        Some((h, p)) if !p.is_empty() && p.chars().all(|c| c.is_ascii_digit()) => h.to_string(),
        _ => no_path,
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct TclDevice {
    pub device_id: String,
    pub name: String,
    pub category: Option<String>,
    pub product_key: Option<String>,
    pub is_online: bool,
}

fn s(v: &Value, keys: &[&str]) -> Option<String> {
    keys.iter().find_map(|k| match v.get(*k) {
        Some(Value::String(x)) if !x.is_empty() => Some(x.clone()),
        Some(Value::Number(n)) => Some(n.to_string()),
        _ => None,
    })
}

/// How long one device list answers "is this AC online?" for every collector.
pub const ONLINE_TTL_MS: i64 = 5 * 60_000;
/// After a failed device list, how long until the next try.
pub const ONLINE_RETRY_MS: i64 = 60_000;

/// A `get_things` entry's online flag (1/0, "1"/"0", true/false); absent or unreadable = unknown.
pub fn online_flag(d: &Value) -> Option<bool> {
    match d.get("isOnline").filter(|v| !v.is_null()).or_else(|| d.get("is_online")) {
        Some(Value::Number(n)) => n.as_f64().map(|x| x == 1.0),
        Some(Value::String(x)) => x.trim().parse::<f64>().ok().map(|x| x == 1.0),
        Some(Value::Bool(b)) => Some(*b),
        _ => None,
    }
}

/// Which ACs the TCL cloud lists as connected, as of the last device list.
///
/// The shadow keeps the last values of a unit that dropped off (no power, no Wi-Fi),
/// so reading it cannot tell a live AC from a dead one: this can. One list answers for
/// every AC of the account for ONLINE_TTL_MS; when it fails the last known answer
/// stands and the next try waits ONLINE_RETRY_MS.
#[derive(Debug, Default)]
pub struct OnlineCache {
    known: HashMap<String, bool>,
    due_at: i64,
}

impl OnlineCache {
    pub fn is_due(&self, now: i64) -> bool {
        now >= self.due_at
    }

    pub fn loaded(&mut self, things: &[Value], now: i64) {
        self.known = things
            .iter()
            .filter_map(|d| Some((s(d, &["deviceId", "device_id"])?, online_flag(d)?)))
            .collect();
        self.due_at = now + ONLINE_TTL_MS;
    }

    pub fn failed(&mut self, now: i64) {
        self.due_at = now + ONLINE_RETRY_MS;
    }

    /// `None` = not known (no list yet, the AC is not in it, or it has no flag).
    pub fn get(&self, device_id: &str) -> Option<bool> {
        self.known.get(device_id).copied()
    }
}

/// One `get_things` entry → a device.
pub fn parse_device(d: &Value) -> Option<TclDevice> {
    let device_id = s(d, &["deviceId", "device_id"])?;
    let is_online = online_flag(d).unwrap_or(false);
    Some(TclDevice {
        name: s(d, &["nickName", "nick_name", "deviceName", "device_name"]).unwrap_or_else(|| device_id.clone()),
        category: s(d, &["category"]),
        product_key: s(d, &["productKey", "product_key"]),
        is_online,
        device_id,
    })
}

#[derive(Clone)]
struct Bundle {
    saas_token: String,
    host: String,
    region: String,
    creds: Credentials,
    refresh_at: i64,
}

#[derive(Default)]
struct Session {
    token: Option<String>,
    sso_user: Option<String>,
    cloud_url: Option<String>,
    device_url: Option<String>,
    bundle: Option<Bundle>,
}

pub struct TclClient {
    pub username: String,
    password: String,
    http: reqwest::Client,
    session: tokio::sync::Mutex<Session>,
    online: tokio::sync::Mutex<OnlineCache>,
}

async fn post_json(http: &reqwest::Client, url: &str, body: &Value, headers: &[(&str, &str)]) -> anyhow::Result<Value> {
    let mut req = http.post(url).header("user-agent", "Android").header("content-type", "application/json; charset=UTF-8");
    for (k, v) in headers {
        req = req.header(*k, *v);
    }
    let res = req.body(body.to_string()).send().await?;
    let status = res.status().as_u16();
    let text = res.text().await?;
    Ok(serde_json::from_str(&text).unwrap_or_else(|_| json!({"_status": status, "_raw": text.chars().take(300).collect::<String>()})))
}

fn short(v: &Value) -> String {
    v.to_string().chars().take(160).collect()
}

fn msg_or(v: &Value, keys: &[&str]) -> String {
    keys.iter().find_map(|k| v.get(*k).and_then(Value::as_str).filter(|m| !m.is_empty()).map(str::to_string)).unwrap_or_else(|| short(v))
}

impl TclClient {
    pub fn new(username: &str, password: &str) -> Self {
        TclClient {
            username: username.into(),
            password: password.into(),
            http: nunsolar_collector_common::http_client(Duration::from_secs(20)),
            session: tokio::sync::Mutex::new(Session::default()),
            online: tokio::sync::Mutex::new(OnlineCache::default()),
        }
    }

    async fn login(&self, s: &mut Session) -> anyhow::Result<()> {
        let body = json!({
            "equipment": 2, "password": md5_hex(&self.password), "osType": 1, "username": self.username,
            "clientVersion": "4.8.1", "osVersion": "6.0", "deviceModel": "AndroidAndroid SDK built for x86",
            "captchaRule": 2, "channel": "app",
        });
        let j = post_json(&self.http, LOGIN_URL, &body, &[("th_platform", "android"), ("th_version", "4.8.1"), ("th_appbulid", "830")]).await?;
        let ok = j.get("status").and_then(Value::as_f64) == Some(1.0);
        let token = j.get("token").and_then(Value::as_str).filter(|t| !t.is_empty());
        let (true, Some(token)) = (ok, token) else {
            anyhow::bail!("TCL login failed: {}", msg_or(&j, &["msg", "message"]));
        };
        s.token = Some(token.to_string());
        // The numeric TCL id, not the email.
        s.sso_user = j.get("user").and_then(|u| s_field(u, "username"));
        if s.sso_user.is_none() {
            anyhow::bail!("TCL login: missing user id");
        }
        Ok(())
    }

    async fn load_cloud_urls(&self, s: &mut Session) -> anyhow::Result<()> {
        let j = post_json(&self.http, CLOUD_URL_GET, &json!({"ssoId": s.sso_user, "ssoToken": s.token}), &[]).await?;
        let d = j.get("data").cloned().unwrap_or(Value::Null);
        let (Some(cloud), Some(device)) = (d.get("cloud_url").and_then(Value::as_str), d.get("device_url").and_then(Value::as_str)) else {
            anyhow::bail!("TCL cloud_url_get failed: {}", msg_or(&j, &["message"]));
        };
        s.cloud_url = Some(cloud.trim_end_matches('/').to_string());
        s.device_url = Some(device.trim_end_matches('/').to_string());
        Ok(())
    }

    async fn refresh_bundle(&self, s: &mut Session) -> anyhow::Result<()> {
        let rt = post_json(
            &self.http,
            &format!("{}/v3/auth/refresh_tokens", s.cloud_url.as_deref().unwrap_or("")),
            &json!({"userId": s.sso_user, "ssoToken": s.token, "appId": APP_ID}),
            &[("accept-encoding", "gzip, deflate, br")],
        )
        .await?;
        let d = rt.get("data").cloned().unwrap_or(json!({}));
        let saas = s_field2(&d, "saasToken", "saas_token");
        let cognito = s_field2(&d, "cognitoToken", "cognito_token");
        let mqtt_endpoint = s_field2(&d, "mqttEndpoint", "mqtt_endpoint");
        let (Some(saas), Some(cognito)) = (saas, cognito) else {
            anyhow::bail!("TCL refresh_tokens failed: {}", msg_or(&rt, &["message"]));
        };
        let region = mqtt_endpoint.as_deref().and_then(region_from_endpoint).unwrap_or_else(|| "us-east-1".into());

        // AWS temporary credentials via Cognito Identity (unsigned call).
        let identity = jwt_payload(&cognito).get("sub").cloned().unwrap_or(Value::Null);
        let cog = post_json(
            &self.http,
            &format!("https://cognito-identity.{region}.amazonaws.com/"),
            &json!({"IdentityId": identity, "Logins": {"cognito-identity.amazonaws.com": cognito}}),
            &[
                ("x-amz-target", "AWSCognitoIdentityService.GetCredentialsForIdentity"),
                ("content-type", "application/x-amz-json-1.1"),
                ("user-agent", "aws-sdk-android/2.22.6"),
            ],
        )
        .await?;
        let cred = cog.get("Credentials").cloned().unwrap_or(Value::Null);
        let Some(key_id) = cred.get("AccessKeyId").and_then(Value::as_str).filter(|k| !k.is_empty()) else {
            anyhow::bail!("TCL cognito credentials failed: {}", short(&cog));
        };
        let creds = Credentials {
            access_key_id: key_id.to_string(),
            secret_access_key: cred.get("SecretKey").and_then(Value::as_str).unwrap_or("").to_string(),
            session_token: cred.get("SessionToken").and_then(Value::as_str).map(str::to_string),
        };
        // Refresh a minute before the sooner of the SaaS / AWS-credential expiry.
        let num = |v: Option<&Value>| v.and_then(|x| x.as_f64().or_else(|| x.as_str().and_then(|s| s.parse().ok()))).unwrap_or(0.0);
        let saas_exp = (num(jwt_payload(&saas).get("expiredDate")) * 1000.0) as i64;
        let cred_exp = (num(cred.get("Expiration")) * 1000.0) as i64;
        let soonest = [saas_exp, cred_exp].into_iter().filter(|x| *x > 0).min();
        let refresh_at = soonest.unwrap_or_else(|| nunsolar_core::now_ms() + 20 * 60_000) - 60_000;
        s.bundle = Some(Bundle { saas_token: saas, host: data_host(mqtt_endpoint.as_deref(), &region), region, creds, refresh_at });
        Ok(())
    }

    async fn ensure_session(&self, force: bool) -> anyhow::Result<(Bundle, String)> {
        let mut s = self.session.lock().await;
        if s.token.is_none() || force {
            self.login(&mut s).await?;
        }
        if s.cloud_url.is_none() {
            self.load_cloud_urls(&mut s).await?;
        }
        let stale = s.bundle.as_ref().map_or(true, |b| nunsolar_core::now_ms() >= b.refresh_at);
        if force || stale {
            if let Err(e) = self.refresh_bundle(&mut s).await {
                // Token likely expired: log in again once and retry.
                tracing::warn!("TCL session refresh failed, re-logging in: {e:#}");
                self.login(&mut s).await?;
                self.load_cloud_urls(&mut s).await?;
                self.refresh_bundle(&mut s).await?;
            }
        }
        Ok((s.bundle.clone().expect("bundle"), s.device_url.clone().unwrap_or_default()))
    }

    pub async fn list_devices(&self) -> anyhow::Result<Vec<TclDevice>> {
        Ok(self.things().await?.iter().filter_map(parse_device).collect())
    }

    /// Whether the AC is connected to the TCL cloud (`None` = not known). Never fails:
    /// see [`OnlineCache`]. Collectors polling at the same moment share one request.
    pub async fn is_online(&self, device_id: &str) -> Option<bool> {
        let mut cache = self.online.lock().await;
        let now = nunsolar_core::now_ms();
        if cache.is_due(now) {
            match self.things().await {
                Ok(things) => cache.loaded(&things, now),
                Err(e) => {
                    cache.failed(now);
                    tracing::warn!("TCL device list failed, keeping the last known online state: {e:#}");
                }
            }
        }
        cache.get(device_id)
    }

    /// The raw `get_things` entries.
    async fn things(&self) -> anyhow::Result<Vec<Value>> {
        let (b, device_url) = self.ensure_session(false).await?;
        let ts = nunsolar_core::now_ms().to_string();
        let n = nonce(16);
        let sign = md5_hex(&format!("{ts}{n}{}", b.saas_token));
        let j = post_json(
            &self.http,
            &format!("{device_url}/v3/user/get_things"),
            &json!({}),
            &[
                ("platform", "android"),
                ("appversion", "5.4.1"),
                ("thomeversion", "4.8.1"),
                ("accesstoken", &b.saas_token),
                ("accept-language", "en"),
                ("timestamp", &ts),
                ("nonce", &n),
                ("sign", &sign),
                ("accept-encoding", "gzip, deflate, br"),
            ],
        )
        .await?;
        Ok(j.get("data").and_then(Value::as_array).cloned().unwrap_or_default())
    }

    async fn iot(&self, b: &Bundle, method: &str, path: &str, query: &[(String, String)], payload: Vec<u8>) -> anyhow::Result<Vec<u8>> {
        let amz_date = chrono::Utc::now().format("%Y%m%dT%H%M%SZ").to_string();
        let mut headers = vec![("host".to_string(), b.host.clone()), ("x-amz-date".to_string(), amz_date.clone())];
        if let Some(t) = &b.creds.session_token {
            headers.push(("x-amz-security-token".to_string(), t.clone()));
        }
        let signed = sigv4::sign(&sigv4::Request { method, path, query, headers: &headers, payload: &payload }, &b.region, "iotdata", &b.creds, &amz_date);
        let qs = if query.is_empty() { String::new() } else { format!("?{}", sigv4::canonical_query(query)) };
        let url = format!("https://{}{path}{qs}", b.host);
        let mut req = self.http.request(method.parse()?, url).header("authorization", signed.authorization);
        for (k, v) in headers.iter().filter(|(k, _)| k != "host") {
            req = req.header(k.as_str(), v.as_str());
        }
        if method == "POST" {
            req = req.header("content-type", "application/octet-stream").body(payload);
        }
        let res = req.send().await?;
        let status = res.status();
        let body = res.bytes().await?.to_vec();
        if !status.is_success() {
            anyhow::bail!("AWS IoT {method} {path}: {} {}", status.as_u16(), String::from_utf8_lossy(&body).chars().take(200).collect::<String>());
        }
        Ok(body)
    }

    async fn get_shadow(&self, b: &Bundle, device_id: &str) -> anyhow::Result<Map<String, Value>> {
        let path = format!("/things/{}/shadow", sigv4::uri_encode(device_id));
        let body = self.iot(b, "GET", &path, &[], vec![]).await?;
        let shadow: Value = serde_json::from_slice(&body)?;
        Ok(reported_of(&shadow))
    }

    /// The device's reported shadow state (refreshes the session once on failure).
    pub async fn get_state(&self, device_id: &str) -> anyhow::Result<Map<String, Value>> {
        let (b, _) = self.ensure_session(false).await?;
        match self.get_shadow(&b, device_id).await {
            Ok(s) => Ok(s),
            Err(e) => {
                tracing::warn!(device = device_id, "TCL getState failed, refreshing session: {e:#}");
                let (b, _) = self.ensure_session(true).await?;
                self.get_shadow(&b, device_id).await
            }
        }
    }

    /// Publishes a desired-state patch to `$aws/things/<id>/shadow/update`
    /// (TCL's IoT policy allows Publish there but not UpdateThingShadow).
    pub async fn set_state(&self, device_id: &str, desired: &Map<String, Value>) -> anyhow::Result<()> {
        let topic = format!("$aws/things/{device_id}/shadow/update");
        let path = format!("/topics/{}", sigv4::uri_encode(&topic));
        let payload = json!({"state": {"desired": desired}, "clientToken": format!("nunsolar_{}", nunsolar_core::now_ms())}).to_string().into_bytes();
        let query = vec![("qos".to_string(), "1".to_string())];
        let (b, _) = self.ensure_session(false).await?;
        if let Err(e) = self.iot(&b, "POST", &path, &query, payload.clone()).await {
            tracing::warn!(device = device_id, "TCL setState failed, refreshing session: {e:#}");
            let (b, _) = self.ensure_session(true).await?;
            self.iot(&b, "POST", &path, &query, payload).await?;
        }
        Ok(())
    }
}

fn s_field(v: &Value, k: &str) -> Option<String> {
    s(v, &[k])
}

fn s_field2(v: &Value, a: &str, b: &str) -> Option<String> {
    s(v, &[a, b])
}

/// `shadow.state.reported ?? shadow.state ?? shadow`.
pub fn reported_of(shadow: &Value) -> Map<String, Value> {
    let st = shadow.get("state").filter(|v| !v.is_null());
    st.and_then(|s| s.get("reported").filter(|v| !v.is_null())).or(st).unwrap_or(shadow).as_object().cloned().unwrap_or_default()
}

static CLIENTS: LazyLock<Mutex<HashMap<String, Arc<TclClient>>>> = LazyLock::new(|| Mutex::new(HashMap::new()));

/// The one client of an account, shared by all its air conditioners (and commands).
pub fn shared_client(username: &str, password: &str) -> Arc<TclClient> {
    let mut m = CLIENTS.lock().unwrap_or_else(|p| p.into_inner());
    match m.get(username) {
        Some(c) if c.password == password => c.clone(),
        _ => {
            let c = Arc::new(TclClient::new(username, password));
            m.insert(username.to_string(), c.clone());
            c
        }
    }
}

/// The saved sign-in (settings tcl_username / tcl_password).
pub fn saved_account(settings: &std::collections::BTreeMap<String, String>) -> Option<(String, String)> {
    let u = settings.get("tcl_username").filter(|v| !v.is_empty())?;
    let p = settings.get("tcl_password").filter(|v| !v.is_empty())?;
    Some((u.clone(), p.clone()))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn md5_of_password() {
        assert_eq!(md5_hex("password"), "5f4dcc3b5aa765d61d8327deb882cf99");
    }

    #[test]
    fn jwt_claims_decode_without_padding() {
        let claims = base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(br#"{"sub":"us-east-1:abc","expiredDate":1700000000}"#);
        let t = format!("h.{claims}.sig");
        assert_eq!(jwt_payload(&t)["sub"], "us-east-1:abc");
        assert_eq!(jwt_payload("garbage"), json!({}));
    }

    #[test]
    fn region_and_data_host_from_the_mqtt_endpoint() {
        let e = "wss://a2qjkbbsk6qn2u-ats.iot.eu-central-1.amazonaws.com:443/mqtt";
        assert_eq!(region_from_endpoint(e).as_deref(), Some("eu-central-1"));
        assert_eq!(data_host(Some(e), "eu-central-1"), "a2qjkbbsk6qn2u-ats.iot.eu-central-1.amazonaws.com");
        assert_eq!(data_host(None, "us-east-1"), "data-ats.iot.us-east-1.amazonaws.com");
        assert_eq!(region_from_endpoint("example.com"), None);
    }

    #[test]
    fn device_list_entries() {
        let d = parse_device(&json!({"device_id":"Dd8e","nick_name":"Bedroom","category":"AC","product_key":"pk","is_online":"1"})).unwrap();
        assert_eq!(d, TclDevice { device_id: "Dd8e".into(), name: "Bedroom".into(), category: Some("AC".into()), product_key: Some("pk".into()), is_online: true });
        let d = parse_device(&json!({"deviceId":"X","isOnline":0})).unwrap();
        assert_eq!((d.name.as_str(), d.is_online), ("X", false));
        assert!(parse_device(&json!({"name":"no id"})).is_none());
    }

    #[test]
    fn the_online_flag_is_unknown_never_offline_when_the_cloud_did_not_say() {
        for yes in [json!({"isOnline":1}), json!({"is_online":"1"}), json!({"isOnline":true}), json!({"isOnline":null,"is_online":1})] {
            assert_eq!(online_flag(&yes), Some(true), "{yes}");
        }
        for no in [json!({"isOnline":0}), json!({"is_online":"0"}), json!({"isOnline":false})] {
            assert_eq!(online_flag(&no), Some(false), "{no}");
        }
        for nothing in [json!({}), json!({"isOnline":null}), json!({"isOnline":""}), json!({"isOnline":"abc"}), json!({"isOnline":{}})] {
            assert_eq!(online_flag(&nothing), None, "{nothing}");
        }
    }

    #[test]
    fn one_device_list_answers_for_every_ac_for_five_minutes() {
        let t0 = 1_800_000_000_000;
        let mut c = OnlineCache::default();
        assert!(c.is_due(t0));
        assert_eq!(c.get("bedroom"), None);
        c.loaded(&[json!({"deviceId":"bedroom","isOnline":0}), json!({"device_id":"office","is_online":"1"}), json!({"deviceId":"garage"})], t0);
        assert_eq!((c.get("bedroom"), c.get("office")), (Some(false), Some(true)));
        // no flag, or not in the list at all: not known
        assert_eq!((c.get("garage"), c.get("attic")), (None, None));
        assert!(!c.is_due(t0 + ONLINE_TTL_MS - 1));
        assert!(c.is_due(t0 + ONLINE_TTL_MS));
        // the AC comes back
        c.loaded(&[json!({"deviceId":"bedroom","isOnline":1})], t0 + ONLINE_TTL_MS);
        assert_eq!(c.get("bedroom"), Some(true));
    }

    #[test]
    fn a_failed_list_keeps_the_last_answer_and_is_retried_a_minute_later() {
        let t0 = 1_800_000_000_000;
        let mut c = OnlineCache::default();
        c.loaded(&[json!({"deviceId":"bedroom","isOnline":0})], t0);
        let failed_at = t0 + ONLINE_TTL_MS;
        c.failed(failed_at);
        assert_eq!(c.get("bedroom"), Some(false));
        assert!(!c.is_due(failed_at + ONLINE_RETRY_MS - 1));
        assert!(c.is_due(failed_at + ONLINE_RETRY_MS));
        // before any list succeeded there is nothing to keep
        let mut never = OnlineCache::default();
        never.failed(t0);
        assert_eq!(never.get("bedroom"), None);
    }

    #[test]
    fn reported_state_fallbacks() {
        assert_eq!(reported_of(&json!({"state":{"reported":{"a":1}}})), json!({"a":1}).as_object().unwrap().clone());
        assert_eq!(reported_of(&json!({"state":{"b":2}})), json!({"b":2}).as_object().unwrap().clone());
        assert_eq!(reported_of(&json!({"c":3})), json!({"c":3}).as_object().unwrap().clone());
    }

    #[test]
    fn one_client_per_account() {
        let a = shared_client("u@x", "p1");
        assert!(Arc::ptr_eq(&a, &shared_client("u@x", "p1")));
        assert!(!Arc::ptr_eq(&a, &shared_client("u@x", "p2")));
    }
}

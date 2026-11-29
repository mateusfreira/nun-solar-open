//! Smart Device Management REST client with lazy OAuth refresh. A rotated
//! refresh token is handed to `persist` (the server stores it in the
//! `nest_refresh_token` setting).

use std::sync::{Arc, Mutex};
use std::time::Duration;

use futures_util::future::BoxFuture;
use serde_json::{json, Value};

use crate::oauth::{self, OAuthTokens};

pub const SDM_BASE: &str = "https://smartdevicemanagement.googleapis.com/v1";
const REFRESH_MARGIN_MS: i64 = 5 * 60 * 1000;

#[derive(Debug, Clone, PartialEq)]
pub struct NestSdmConfig {
    pub client_id: String,
    pub client_secret: String,
    pub device_access_project_id: String,
    pub refresh_token: String,
}

pub type PersistToken = Arc<dyn Fn(String) + Send + Sync>;

pub struct NestSdmClient {
    cfg: Mutex<NestSdmConfig>,
    tokens: Mutex<Option<OAuthTokens>>,
    refresh_lock: tokio::sync::Mutex<()>,
    persist: Option<PersistToken>,
    http: reqwest::Client,
    pub token_url: String,
    pub sdm_base: String,
}

impl NestSdmClient {
    pub fn new(cfg: NestSdmConfig, persist: Option<PersistToken>) -> Self {
        Self::with_endpoints(cfg, persist, oauth::TOKEN_URL, SDM_BASE)
    }

    pub fn with_endpoints(cfg: NestSdmConfig, persist: Option<PersistToken>, token_url: &str, sdm_base: &str) -> Self {
        NestSdmClient {
            cfg: Mutex::new(cfg),
            tokens: Mutex::new(None),
            refresh_lock: tokio::sync::Mutex::new(()),
            persist,
            http: reqwest::Client::builder().timeout(Duration::from_secs(90)).build().expect("http client"),
            token_url: token_url.into(),
            sdm_base: sdm_base.trim_end_matches('/').into(),
        }
    }

    pub fn config(&self) -> NestSdmConfig {
        self.cfg.lock().unwrap().clone()
    }

    /// A new refresh token from Settings (the account was connected again).
    pub fn set_refresh_token(&self, token: &str) {
        let mut c = self.cfg.lock().unwrap();
        if c.refresh_token != token {
            c.refresh_token = token.to_string();
            *self.tokens.lock().unwrap() = None;
        }
    }

    fn cached(&self) -> Option<String> {
        self.tokens.lock().unwrap().as_ref().filter(|t| nunsolar_core::now_ms() < t.expires_at - REFRESH_MARGIN_MS).map(|t| t.access_token.clone())
    }

    /// Refreshes when the cached token is within 5 min of expiry (one refresh at a time).
    pub async fn access_token(&self) -> anyhow::Result<String> {
        if let Some(t) = self.cached() {
            return Ok(t);
        }
        let _g = self.refresh_lock.lock().await;
        if let Some(t) = self.cached() {
            return Ok(t);
        }
        let c = self.config();
        let t = oauth::refresh(&self.http, &self.token_url, &c.client_id, &c.client_secret, &c.refresh_token).await?;
        if let Some(rt) = t.refresh_token.clone().filter(|rt| *rt != c.refresh_token) {
            self.cfg.lock().unwrap().refresh_token = rt.clone();
            if let Some(p) = &self.persist {
                p(rt);
            }
        }
        let access = t.access_token.clone();
        *self.tokens.lock().unwrap() = Some(t);
        Ok(access)
    }

    /// Authenticated request usable for non-SDM Google APIs too (Pub/Sub).
    pub async fn authed(&self, method: reqwest::Method, url: &str, body: Option<Value>) -> anyhow::Result<reqwest::Response> {
        let token = self.access_token().await?;
        let mut r = self.http.request(method, url).bearer_auth(token).header("content-type", "application/json");
        if let Some(b) = body {
            r = r.body(b.to_string());
        }
        Ok(r.send().await?)
    }

    async fn request(&self, method: reqwest::Method, url: &str, body: Option<Value>) -> anyhow::Result<Value> {
        let res = self.authed(method, url, body).await?;
        let status = res.status();
        let body: Value = res.json().await.unwrap_or_else(|_| json!({}));
        if !status.is_success() {
            let msg = body
                .get("error")
                .and_then(|e| e.get("message"))
                .and_then(Value::as_str)
                .map(str::to_string)
                .unwrap_or_else(|| status.canonical_reason().unwrap_or("").to_string());
            anyhow::bail!("SDM request failed ({}): {msg}", status.as_u16());
        }
        Ok(body)
    }

    pub async fn list_devices(&self) -> anyhow::Result<Vec<Value>> {
        let project = self.config().device_access_project_id;
        let b = self.request(reqwest::Method::GET, &format!("{}/enterprises/{project}/devices", self.sdm_base), None).await?;
        Ok(b.get("devices").and_then(Value::as_array).cloned().unwrap_or_default())
    }

    pub async fn get_device(&self, sdm_device_name: &str) -> anyhow::Result<Value> {
        self.request(reqwest::Method::GET, &format!("{}/{sdm_device_name}", self.sdm_base), None).await
    }

    pub async fn execute_command(&self, sdm_device_name: &str, command: &str, params: Value) -> anyhow::Result<Value> {
        let b = self
            .request(reqwest::Method::POST, &format!("{}/{sdm_device_name}:executeCommand", self.sdm_base), Some(json!({"command": command, "params": params})))
            .await?;
        Ok(b.get("results").cloned().unwrap_or_else(|| json!({})))
    }

    /// CameraEventImage download: url from GenerateImage, token as Basic auth.
    pub async fn download_event_image(&self, url: &str, token: &str) -> anyhow::Result<Vec<u8>> {
        let res = self.http.get(url).header("authorization", format!("Basic {token}")).send().await?;
        if !res.status().is_success() {
            anyhow::bail!("Event image download failed ({})", res.status().as_u16());
        }
        Ok(res.bytes().await?.to_vec())
    }

    /// CameraClipPreview download: previewUrl from the event, Bearer auth.
    pub async fn download_clip_preview(&self, preview_url: &str) -> anyhow::Result<Vec<u8>> {
        let res = self.authed(reqwest::Method::GET, preview_url, None).await?;
        if !res.status().is_success() {
            anyhow::bail!("Clip preview download failed ({})", res.status().as_u16());
        }
        Ok(res.bytes().await?.to_vec())
    }
}

/// What the collector needs from the SDM client (tests use a fake).
pub trait DeviceGetter: Send + Sync {
    fn get_device<'a>(&'a self, name: &'a str) -> BoxFuture<'a, anyhow::Result<Value>>;
}

impl DeviceGetter for NestSdmClient {
    fn get_device<'a>(&'a self, name: &'a str) -> BoxFuture<'a, anyhow::Result<Value>> {
        Box::pin(NestSdmClient::get_device(self, name))
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use std::sync::Mutex as StdMutex;
    use tokio::io::{AsyncReadExt, AsyncWriteExt};

    /// A tiny HTTP server answering each request with the next canned (status, json); records request heads.
    pub async fn canned_server(responses: Vec<(u16, String)>) -> (String, Arc<StdMutex<Vec<String>>>) {
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let base = format!("http://{}", listener.local_addr().unwrap());
        let seen: Arc<StdMutex<Vec<String>>> = Arc::default();
        let s2 = seen.clone();
        tokio::spawn(async move {
            for (status, body) in responses {
                let Ok((mut s, _)) = listener.accept().await else { return };
                let mut buf = vec![0u8; 16384];
                let n = s.read(&mut buf).await.unwrap_or(0);
                s2.lock().unwrap().push(String::from_utf8_lossy(&buf[..n]).to_string());
                let resp = format!(
                    "HTTP/1.1 {status} X\r\ncontent-type: application/json\r\ncontent-length: {}\r\nconnection: close\r\n\r\n{body}",
                    body.len()
                );
                let _ = s.write_all(resp.as_bytes()).await;
            }
        });
        (base, seen)
    }

    fn cfg() -> NestSdmConfig {
        NestSdmConfig { client_id: "cid".into(), client_secret: "sec".into(), device_access_project_id: "p".into(), refresh_token: "rt-1".into() }
    }

    #[tokio::test]
    async fn refreshes_once_persists_a_rotated_token_and_reports_sdm_errors() {
        let (base, seen) = canned_server(vec![
            (200, r#"{"access_token":"at-1","expires_in":3600,"refresh_token":"rt-2"}"#.into()),
            (200, r#"{"devices":[{"name":"enterprises/p/devices/d1","type":"sdm.devices.types.CAMERA","traits":{}}]}"#.into()),
            (403, r#"{"error":{"message":"The caller does not have permission"}}"#.into()),
        ])
        .await;
        let persisted: Arc<StdMutex<Vec<String>>> = Arc::default();
        let p2 = persisted.clone();
        let c = NestSdmClient::with_endpoints(cfg(), Some(Arc::new(move |t| p2.lock().unwrap().push(t))), &format!("{base}/token"), &base);
        let devices = c.list_devices().await.unwrap();
        assert_eq!(devices.len(), 1);
        assert_eq!(*persisted.lock().unwrap(), vec!["rt-2".to_string()]);
        assert_eq!(c.config().refresh_token, "rt-2");
        let err = c.get_device("enterprises/p/devices/d1").await.unwrap_err();
        assert_eq!(err.to_string(), "SDM request failed (403): The caller does not have permission");
        let reqs = seen.lock().unwrap();
        assert!(reqs[0].starts_with("POST /token"));
        assert!(reqs[0].contains("grant_type=refresh_token") && reqs[0].contains("refresh_token=rt-1"));
        assert!(reqs[1].starts_with("GET /enterprises/p/devices"));
        assert!(reqs[1].to_lowercase().contains("authorization: bearer at-1"));
        assert!(reqs[2].to_lowercase().contains("authorization: bearer at-1"), "cached token reused");
    }

    #[tokio::test]
    async fn token_errors_carry_google_reason() {
        let (base, _) = canned_server(vec![(400, r#"{"error":"invalid_grant","error_description":"Token has been expired or revoked."}"#.into())]).await;
        let c = NestSdmClient::with_endpoints(cfg(), None, &format!("{base}/token"), &base);
        let e = c.access_token().await.unwrap_err();
        assert_eq!(e.to_string(), "OAuth token request failed (400): invalid_grant Token has been expired or revoked.");
    }
}

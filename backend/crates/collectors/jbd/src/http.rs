//! Reaches the batteries through the Bluetooth helper (`jbd-bridge`), a small
//! process next to the server that is the only thing allowed near Bluetooth.

use std::time::Duration;

use futures_util::future::BoxFuture;
use serde_json::{json, Value};

use crate::protocol::{from_hex, is_read_register};
use crate::transport::{BmsCode, BmsError, BmsFrames, BmsHealth, BmsTransport, NearbyBms};

pub const DEFAULT_BRIDGE_URL: &str = "http://127.0.0.1:8477";
const NOT_RUNNING: &str = "The Bluetooth helper is not running on this server.";

/// The helper's address: `JBD_BRIDGE_URL`, default loopback :8477 (as the original config).
pub fn bridge_url_from_env() -> String {
    std::env::var("JBD_BRIDGE_URL").unwrap_or_else(|_| DEFAULT_BRIDGE_URL.to_string())
}

/// `JBD_POLL_INTERVAL` in milliseconds, default 60 000 (as the original config).
pub fn poll_interval_from_env() -> Duration {
    let ms = std::env::var("JBD_POLL_INTERVAL")
        .ok()
        .and_then(|v| nunsolar_collector_common::parse_int_prefix(&v))
        .filter(|n| *n > 0)
        .unwrap_or(60_000);
    Duration::from_millis(ms as u64)
}

pub struct HttpBmsTransport {
    base_url: String,
    http: reqwest::Client,
}

impl HttpBmsTransport {
    pub fn new(base_url: &str) -> Self {
        let base = if base_url.is_empty() { DEFAULT_BRIDGE_URL } else { base_url };
        HttpBmsTransport {
            base_url: base.trim_end_matches('/').to_string(),
            http: reqwest::Client::builder().no_proxy().build().expect("http client"),
        }
    }

    async fn request(&self, path: &str, body: Option<Value>, timeout: Duration) -> Result<Value, BmsError> {
        let url = format!("{}{}", self.base_url, path);
        let req = match &body {
            None => self.http.get(&url),
            Some(b) => self.http.post(&url).json(b),
        };
        let res = req.timeout(timeout).send().await.map_err(|e| {
            if e.is_timeout() {
                BmsError::new(BmsCode::Timeout, "The Bluetooth helper did not answer in time.")
            } else {
                BmsError::new(BmsCode::Unavailable, NOT_RUNNING)
            }
        })?;
        let status = res.status();
        let text = res.text().await.map_err(|e| {
            if e.is_timeout() {
                BmsError::new(BmsCode::Timeout, "The Bluetooth helper did not answer in time.")
            } else {
                BmsError::new(BmsCode::Unavailable, NOT_RUNNING)
            }
        })?;
        let payload: Value = serde_json::from_str(&text).map_err(|_| {
            BmsError::new(BmsCode::Failed, format!("The Bluetooth helper sent an answer that is not JSON (HTTP {}).", status.as_u16()))
        })?;
        if !status.is_success() || payload.get("ok") == Some(&Value::Bool(false)) {
            let code = payload.get("code").and_then(Value::as_str).and_then(BmsCode::parse).unwrap_or(BmsCode::Failed);
            let msg = payload
                .get("error")
                .and_then(Value::as_str)
                .filter(|s| !s.is_empty())
                .map(str::to_string)
                .unwrap_or_else(|| format!("The Bluetooth helper answered HTTP {}.", status.as_u16()));
            return Err(BmsError::new(code, msg));
        }
        Ok(payload)
    }
}

/// The frames of a `/read` answer: only read registers, only valid hex.
pub fn frames_of(payload: &Value) -> BmsFrames {
    let mut frames = BmsFrames::new();
    if let Some(obj) = payload.get("frames").and_then(Value::as_object) {
        for (k, v) in obj {
            let Ok(reg) = k.parse::<u8>() else { continue };
            if !is_read_register(reg) {
                continue;
            }
            if let Some(bytes) = v.as_str().and_then(from_hex) {
                frames.insert(reg, bytes);
            }
        }
    }
    frames
}

impl BmsTransport for HttpBmsTransport {
    fn health(&self) -> BoxFuture<'_, BmsHealth> {
        Box::pin(async move {
            match self.request("/health", None, Duration::from_secs(4)).await {
                Ok(h) => BmsHealth { ok: true, adapter: h.get("adapter").and_then(Value::as_str).map(str::to_string), reason: None },
                Err(e) => BmsHealth { ok: false, adapter: None, reason: Some(e.message) },
            }
        })
    }

    fn scan(&self, seconds: Option<u32>) -> BoxFuture<'_, Result<Vec<NearbyBms>, BmsError>> {
        Box::pin(async move {
            let s = seconds.unwrap_or(8);
            let r = self.request("/scan", Some(json!({"seconds": s})), Duration::from_secs(s as u64 + 20)).await?;
            Ok(r.get("devices").cloned().and_then(|d| serde_json::from_value(d).ok()).unwrap_or_default())
        })
    }

    fn read<'a>(&'a self, address: &'a str, registers: &'a [u8]) -> BoxFuture<'a, Result<BmsFrames, BmsError>> {
        Box::pin(async move {
            let r = self.request("/read", Some(json!({"address": address, "registers": registers})), Duration::from_secs(75)).await?;
            Ok(frames_of(&r))
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn says_the_helper_is_not_running_when_nothing_listens() {
        // A port nothing listens on.
        let l = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let port = l.local_addr().unwrap().port();
        drop(l);
        let c = HttpBmsTransport::new(&format!("http://127.0.0.1:{port}"));
        let e = c.read("AA:BB:CC:DD:EE:01", &[3]).await.unwrap_err();
        assert_eq!((e.code, e.message.as_str()), (BmsCode::Unavailable, NOT_RUNNING));
        assert_eq!(c.health().await, BmsHealth { ok: false, adapter: None, reason: Some(NOT_RUNNING.into()) });
    }

    #[test]
    fn ignores_frames_it_did_not_ask_for_and_junk() {
        let f = frames_of(&json!({"ok": true, "frames": {"3": "dd03", "225": "ffff", "4": "zz", "5": 12}}));
        assert_eq!(f.keys().copied().collect::<Vec<_>>(), vec![3]);
    }

    async fn one_shot_server(status: u16, body: &'static str, delay: Duration) -> String {
        use tokio::io::{AsyncReadExt, AsyncWriteExt};
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = l.local_addr().unwrap();
        tokio::spawn(async move {
            let (mut s, _) = l.accept().await.unwrap();
            let mut buf = [0u8; 4096];
            let _ = s.read(&mut buf).await;
            tokio::time::sleep(delay).await;
            let resp = format!("HTTP/1.1 {status} X\r\ncontent-length: {}\r\nconnection: close\r\n\r\n{body}", body.len());
            let _ = s.write_all(resp.as_bytes()).await;
        });
        format!("http://{addr}")
    }

    #[tokio::test]
    async fn a_non_json_answer_is_a_failure() {
        let base = one_shot_server(502, "<html>", Duration::ZERO).await;
        let e = HttpBmsTransport::new(&base).read("AA:BB:CC:DD:EE:01", &[3]).await.unwrap_err();
        assert_eq!(e.code, BmsCode::Failed);
    }

    #[tokio::test]
    async fn a_helper_that_does_not_answer_in_time_is_a_timeout() {
        let base = one_shot_server(200, "{}", Duration::from_secs(10)).await;
        let c = HttpBmsTransport::new(&base);
        let e = c.request("/scan", Some(json!({})), Duration::from_millis(200)).await.unwrap_err();
        assert_eq!(e.code, BmsCode::Timeout);
    }

    #[test]
    fn env_defaults() {
        assert_eq!(HttpBmsTransport::new("").base_url, DEFAULT_BRIDGE_URL);
        assert_eq!(HttpBmsTransport::new("http://x:1/").base_url, "http://x:1");
    }
}

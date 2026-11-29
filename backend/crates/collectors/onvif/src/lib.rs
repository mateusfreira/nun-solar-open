//! ONVIF (Intelbras Mibo and any ONVIF camera) connector: SOAP client with
//! WS-Security, pull-point events, WS-Discovery, Digest-auth snapshots and an
//! event-driven collector (`camera_online`, `camera_motion`, `camera_person`).

pub mod client;
pub mod collector;
pub mod digest;
pub mod discovery;
pub mod event_map;
pub mod rtsp;
pub mod xml;

use std::time::Duration;

use serde_json::Value;

pub use client::{DeviceInformation, OnvifClient, OnvifConn};
pub use collector::{run, CameraEvent, CameraEventSink, Config, DeviceFactory, LiveCamera, OnvifDevice, ONVIF_EVENT_TYPE};
pub use discovery::{discover, DiscoveredCamera};
pub use rtsp::{build_rtsp_url, redact_url, DEFAULT_ONVIF_PORT, DEFAULT_RTSP_PORT};

/// The camera fields of a device's `connectionInfo` (`type: "onvif"`).
pub fn conn_of(connection_info: &Value) -> Option<OnvifConn> {
    let s = |k: &str| connection_info.get(k).and_then(Value::as_str).unwrap_or("").to_string();
    if s("type") != "onvif" {
        return None;
    }
    let port = connection_info
        .get("port")
        .and_then(|p| p.as_u64().or_else(|| p.as_str().and_then(|x| x.parse().ok())))
        .map(|p| p as u16)
        .unwrap_or(DEFAULT_ONVIF_PORT);
    Some(OnvifConn { host: s("host"), port, username: s("username"), password: s("password") })
}

#[derive(Debug, Clone, PartialEq)]
pub struct CameraInfo {
    pub manufacturer: String,
    pub model: String,
    pub serial: String,
    pub firmware: String,
    /// RTSP URI with the credentials redacted.
    pub stream_uri: String,
    pub snapshot_uri: Option<String>,
}

async fn step<T>(timeout: Duration, what: &str, fut: impl std::future::Future<Output = anyhow::Result<T>>) -> anyhow::Result<T> {
    tokio::time::timeout(timeout, fut).await.map_err(|_| anyhow::anyhow!("{what} timed out after {} ms", timeout.as_millis()))?
}

/// Connect + GetDeviceInformation + GetStreamUri (+ snapshot URI). Never
/// returns the password: URIs come back redacted.
pub async fn probe(conn: &OnvifConn, timeout: Duration) -> anyhow::Result<CameraInfo> {
    let c = OnvifClient::new(conn.clone());
    step(timeout, &format!("ONVIF connect to {}", conn.host), c.connect()).await?;
    let info = step(timeout, "GetDeviceInformation", c.device_information()).await?;
    let stream = step(timeout, "GetStreamUri", c.stream_uri(true)).await?;
    let snap = tokio::time::timeout(timeout, c.snapshot_uri()).await.ok().flatten();
    Ok(CameraInfo {
        manufacturer: info.manufacturer,
        model: info.model,
        serial: info.serial_number,
        firmware: info.firmware_version,
        stream_uri: redact_url(&stream),
        snapshot_uri: snap.map(|s| redact_url(&s)),
    })
}

/// Dahua/Intelbras native JPEG endpoint (what GetSnapshotUri returns on these cameras).
pub fn camera_snapshot_url(conn: &OnvifConn) -> String {
    if conn.port != 0 && conn.port != 80 {
        format!("http://{}:{}/cgi-bin/snapshot.cgi?channel=1", conn.host, conn.port)
    } else {
        format!("http://{}/cgi-bin/snapshot.cgi?channel=1", conn.host)
    }
}

/// JPEG of what the camera sees now, from its own endpoint (Digest auth):
/// (bytes, media type). The go2rtc fallback of the original lives with the cameras feature.
pub async fn snapshot(conn: &OnvifConn, timeout: Duration) -> anyhow::Result<(Vec<u8>, String)> {
    let http = reqwest::Client::builder().timeout(timeout).build()?;
    let user = if conn.username.is_empty() { "admin" } else { conn.username.as_str() };
    let res = digest::fetch_with_digest(&http, &camera_snapshot_url(conn), user, &conn.password, timeout).await?;
    let ctype = res.headers().get("content-type").and_then(|v| v.to_str().ok()).unwrap_or("").to_string();
    let status = res.status();
    if status.is_success() && ctype.starts_with("image/") {
        let media = ctype.split(';').next().unwrap_or("image/jpeg").trim().to_string();
        return Ok((res.bytes().await?.to_vec(), media));
    }
    anyhow::bail!("camera HTTP {} {ctype}", status.as_u16())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn reads_connection_info_and_snapshot_url() {
        let c = conn_of(&json!({"type":"onvif","host":"192.168.86.47","username":"admin","password":"pw","port":8080})).unwrap();
        assert_eq!(c.port, 8080);
        assert_eq!(camera_snapshot_url(&c), "http://192.168.86.47:8080/cgi-bin/snapshot.cgi?channel=1");
        let c = conn_of(&json!({"type":"onvif","host":"cam"})).unwrap();
        assert_eq!(camera_snapshot_url(&c), "http://cam/cgi-bin/snapshot.cgi?channel=1");
        assert!(conn_of(&json!({"type":"rtsp"})).is_none());
    }
}

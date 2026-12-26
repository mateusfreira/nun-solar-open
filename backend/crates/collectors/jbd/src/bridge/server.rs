//! The Bluetooth helper's API (loopback only; the NunSolar server is its one client):
//!
//! ```text
//! GET  /health                           is there a usable adapter (+ activity: when a battery was last tried / heard)
//! POST /scan  { seconds? }               batteries advertising nearby
//! POST /read  { address, registers }     raw reply frames (hex) for the read registers 3, 4, 5
//! ```
//!
//! It decodes nothing and remembers nothing.

use std::sync::Arc;
use std::time::Instant;

use axum::body::Bytes;
use axum::http::{header, HeaderMap, Method, StatusCode, Uri};
use axum::response::{IntoResponse, Response};
use axum::Router;
use serde_json::{json, Map, Value};

use crate::protocol::{read_register_of, to_hex};
use crate::transport::{normalize_address, BmsCode, BmsError, BmsTransport};

const MAX_BODY: usize = 2048;
const LOOPBACK: [&str; 3] = ["127.0.0.1", "::1", "localhost"];

fn send(status: u16, body: Value) -> Response {
    (
        StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR),
        [(header::CONTENT_TYPE, "application/json"), (header::CACHE_CONTROL, "no-store")],
        body.to_string(),
    )
        .into_response()
}

fn fail(e: &BmsError) -> Response {
    send(e.code.http_status(), json!({"ok": false, "code": e.code.as_str(), "error": e.message}))
}

fn invalid(m: &str) -> BmsError {
    BmsError::new(BmsCode::Invalid, m)
}

/// JSON only: a web page cannot send this content type across origins without
/// a preflight, and the helper answers none.
fn json_body(headers: &HeaderMap, body: &Bytes) -> Result<Map<String, Value>, BmsError> {
    let ct = headers.get(header::CONTENT_TYPE).and_then(|v| v.to_str().ok()).unwrap_or("").to_ascii_lowercase();
    let is_json = ct.strip_prefix("application/json").map_or(false, |rest| rest.is_empty() || !rest.starts_with(|c: char| c.is_alphanumeric() || c == '_'));
    if !is_json {
        return Err(invalid("Send JSON (content-type: application/json)."));
    }
    if body.len() > MAX_BODY {
        return Err(invalid("The request is too large."));
    }
    if body.is_empty() {
        return Ok(Map::new());
    }
    match serde_json::from_slice::<Value>(body) {
        Ok(Value::Object(m)) => Ok(m),
        _ => Err(invalid("The request is not a JSON object.")),
    }
}

async fn handle(transport: Arc<dyn BmsTransport>, method: Method, uri: Uri, headers: HeaderMap, body: Bytes) -> Response {
    let route = format!("{} {}", method.as_str(), uri.path());
    let res: Result<Response, BmsError> = async {
        match route.as_str() {
            "GET /health" => {
                let h = transport.health().await;
                let mut body = if h.ok {
                    json!({"ok": true, "adapter": h.adapter})
                } else {
                    json!({"ok": false, "code": "unavailable", "error": h.reason.unwrap_or_else(|| "Bluetooth is not available.".into())})
                };
                // For the host's radio watchdog (scripts/ble-heal): on both answers, because a hung
                // radio can also look like a missing adapter.
                if let Some(a) = transport.activity() {
                    body["activity"] = json!(a);
                }
                Ok(send(if h.ok { 200 } else { 503 }, body))
            }
            "POST /scan" => {
                let b = json_body(&headers, &body)?;
                let seconds = b.get("seconds").and_then(Value::as_f64).filter(|s| *s > 0.0 && s.is_finite()).map(|s| s as u32);
                let devices = transport.scan(seconds.filter(|s| *s > 0)).await?;
                Ok(send(200, json!({"ok": true, "devices": devices})))
            }
            "POST /read" => {
                let b = json_body(&headers, &body)?;
                let address = b
                    .get("address")
                    .and_then(Value::as_str)
                    .and_then(normalize_address)
                    .ok_or_else(|| invalid("address must be a Bluetooth address like A5:C2:37:18:8F:36."))?;
                let regs: Option<Vec<u8>> = b
                    .get("registers")
                    .and_then(Value::as_array)
                    .filter(|a| !a.is_empty() && a.len() <= 3)
                    .and_then(|a| a.iter().map(read_register_of).collect());
                let regs = regs.ok_or_else(|| invalid("registers must be a list out of 3, 4 and 5: the helper only reads."))?;
                let started = Instant::now();
                let frames = transport.read(&address, &regs).await?;
                let frames: Map<String, Value> = frames.iter().map(|(r, f)| (r.to_string(), json!(to_hex(f)))).collect();
                Ok(send(200, json!({"ok": true, "frames": frames, "tookMs": started.elapsed().as_millis() as u64})))
            }
            _ => Ok(send(404, json!({"ok": false, "code": "invalid", "error": "No such route."}))),
        }
    }
    .await;
    match res {
        Ok(r) => r,
        Err(e) => {
            if e.code == BmsCode::Failed {
                tracing::warn!(route = %route, "Bluetooth helper request failed: {}", e.message);
            }
            fail(&e)
        }
    }
}

pub fn router(transport: Arc<dyn BmsTransport>) -> Router {
    Router::new().fallback(move |method: Method, uri: Uri, headers: HeaderMap, body: Bytes| {
        let t = transport.clone();
        async move { handle(t, method, uri, headers, body).await }
    })
}

/// `BLE_BRIDGE_LISTEN`: loopback host and port, default 127.0.0.1:8477.
pub fn parse_listen(value: Option<&str>) -> Result<(String, u16), String> {
    let text = value.map(str::trim).filter(|t| !t.is_empty()).unwrap_or("127.0.0.1:8477");
    let at = text.rfind(':');
    let host = match at {
        Some(i) if i > 0 => text[..i].trim_start_matches('[').trim_end_matches(']').to_string(),
        _ => "127.0.0.1".to_string(),
    };
    let port_text = match at {
        Some(i) => &text[i + 1..],
        None => text,
    };
    let port: u32 = port_text.parse().map_err(|_| format!("BLE_BRIDGE_LISTEN: \"{text}\" has no valid port"))?;
    if !(1..=65535).contains(&port) {
        return Err(format!("BLE_BRIDGE_LISTEN: \"{text}\" has no valid port"));
    }
    if !LOOPBACK.contains(&host.as_str()) {
        return Err(format!("BLE_BRIDGE_LISTEN: the Bluetooth helper only listens on loopback, not on \"{host}\""));
    }
    Ok((host, port as u16))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::http::HttpBmsTransport;
    use crate::protocol::fixtures::*;
    use crate::transport::{BmsActivity, BmsFrames, BmsHealth, NearbyBms};
    use futures_util::future::BoxFuture;
    use std::sync::Mutex;

    const ADDRESS: &str = "AA:BB:CC:DD:EE:01";

    #[derive(Default)]
    struct Fake {
        health: Option<BmsHealth>,
        read_err: Option<BmsError>,
        scan_err: Option<BmsError>,
        reads: Mutex<Vec<(String, Vec<u8>)>>,
        scans: Mutex<Vec<Option<u32>>>,
        activity: Option<BmsActivity>,
    }

    impl BmsTransport for Fake {
        fn health(&self) -> BoxFuture<'_, BmsHealth> {
            let h = self.health.clone().unwrap_or(BmsHealth { ok: true, adapter: Some("00:11:22:33:44:55".into()), reason: None });
            Box::pin(async move { h })
        }
        fn scan(&self, s: Option<u32>) -> BoxFuture<'_, Result<Vec<NearbyBms>, BmsError>> {
            self.scans.lock().unwrap().push(s);
            let r = match &self.scan_err {
                Some(e) => Err(e.clone()),
                None => Ok(vec![NearbyBms { address: ADDRESS.into(), name: Some("DP04S014L4S100A".into()), rssi: Some(-55) }]),
            };
            Box::pin(async move { r })
        }
        fn read<'a>(&'a self, address: &'a str, registers: &'a [u8]) -> BoxFuture<'a, Result<BmsFrames, BmsError>> {
            self.reads.lock().unwrap().push((address.into(), registers.to_vec()));
            let r = match &self.read_err {
                Some(e) => Err(e.clone()),
                None => Ok(BmsFrames::from([(3, frame_of(&A_BASIC)), (4, frame_of(&A_CELLS))])),
            };
            Box::pin(async move { r })
        }
        fn activity(&self) -> Option<BmsActivity> {
            self.activity
        }
    }

    async fn start(t: Arc<Fake>) -> String {
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = l.local_addr().unwrap();
        tokio::spawn(async move { axum::serve(l, router(t)).await.unwrap() });
        format!("http://{addr}")
    }

    async fn post(url: &str, body: &str, ct: &str) -> (u16, Value) {
        let r = reqwest::Client::new().post(url).header("content-type", ct).body(body.to_string()).send().await.unwrap();
        let s = r.status().as_u16();
        (s, r.json().await.unwrap_or(Value::Null))
    }

    #[tokio::test]
    async fn reads_through_the_helper_byte_for_byte() {
        let t = Arc::new(Fake::default());
        let c = HttpBmsTransport::new(&format!("{}/", start(t.clone()).await));
        let frames = c.read(&ADDRESS.to_lowercase(), &[3, 4]).await.unwrap();
        assert_eq!(t.reads.lock().unwrap()[0], (ADDRESS.to_string(), vec![3, 4]));
        assert_eq!(frames[&3], frame_of(&A_BASIC));
        assert_eq!(frames[&4], frame_of(&A_CELLS));
    }

    #[tokio::test]
    async fn health_and_scan_pass_through() {
        let t = Arc::new(Fake::default());
        let c = HttpBmsTransport::new(&start(t.clone()).await);
        assert_eq!(c.health().await, BmsHealth { ok: true, adapter: Some("00:11:22:33:44:55".into()), reason: None });
        assert_eq!(c.scan(Some(5)).await.unwrap(), vec![NearbyBms { address: ADDRESS.into(), name: Some("DP04S014L4S100A".into()), rssi: Some(-55) }]);
        assert_eq!(*t.scans.lock().unwrap(), vec![Some(5)]);
    }

    #[tokio::test]
    async fn health_says_why_bluetooth_is_not_usable() {
        let t = Arc::new(Fake { health: Some(BmsHealth { ok: false, adapter: None, reason: Some("Bluetooth is turned off on this server.".into()) }), ..Default::default() });
        let base = start(t).await;
        let r = reqwest::get(format!("{base}/health")).await.unwrap();
        assert_eq!(r.status().as_u16(), 503);
        assert_eq!(r.json::<Value>().await.unwrap(), json!({"ok": false, "code": "unavailable", "error": "Bluetooth is turned off on this server."}));
        assert_eq!(
            HttpBmsTransport::new(&base).health().await,
            BmsHealth { ok: false, adapter: None, reason: Some("Bluetooth is turned off on this server.".into()) }
        );
    }

    #[tokio::test]
    async fn health_carries_the_activity_on_200_and_503() {
        let activity = BmsActivity { started_at: 1000, tried_at: Some(5000), heard_at: Some(4000) };
        let ok = Arc::new(Fake { activity: Some(activity), ..Default::default() });
        let r = reqwest::get(format!("{}/health", start(ok).await)).await.unwrap();
        assert_eq!(r.json::<Value>().await.unwrap(), json!({"ok": true, "adapter": "00:11:22:33:44:55", "activity": {"startedAt": 1000, "triedAt": 5000, "heardAt": 4000}}));
        let off = Arc::new(Fake { activity: Some(activity), health: Some(BmsHealth { ok: false, adapter: None, reason: Some("This server has no Bluetooth adapter.".into()) }), ..Default::default() });
        let r = reqwest::get(format!("{}/health", start(off).await)).await.unwrap();
        assert_eq!(r.status().as_u16(), 503);
        assert_eq!(r.json::<Value>().await.unwrap()["activity"]["triedAt"], json!(5000));
    }

    #[tokio::test]
    async fn refuses_anything_but_the_read_registers() {
        let t = Arc::new(Fake::default());
        let base = start(t.clone()).await;
        for regs in ["[225]", "[3, 90]", "[]", "[3,4,5,3]", "\"all\"", "null", "[null]", "[\"3\"]"] {
            let (s, b) = post(&format!("{base}/read"), &format!("{{\"address\":\"{ADDRESS}\",\"registers\":{regs}}}"), "application/json").await;
            assert_eq!((s, b["code"].as_str()), (400, Some("invalid")), "{regs}");
        }
        assert!(t.reads.lock().unwrap().is_empty());
    }

    #[tokio::test]
    async fn refuses_bad_address_non_json_oversized_and_unknown_routes() {
        let t = Arc::new(Fake::default());
        let base = start(t.clone()).await;
        let j = "application/json";
        assert_eq!(post(&format!("{base}/read"), r#"{"address":"/org/bluez/hci0","registers":[3]}"#, j).await.0, 400);
        assert_eq!(post(&format!("{base}/read"), &format!(r#"{{"address":"{ADDRESS}","registers":[3]}}"#), "text/plain").await.0, 400);
        assert_eq!(post(&format!("{base}/read"), "[1,2,3]", j).await.0, 400);
        assert_eq!(post(&format!("{base}/read"), "not json", j).await.0, 400);
        assert_eq!(post(&format!("{base}/scan"), &format!(r#"{{"pad":"{}"}}"#, "x".repeat(5000)), j).await.0, 400);
        assert_eq!(reqwest::get(format!("{base}/read")).await.unwrap().status().as_u16(), 404);
        assert_eq!(post(&format!("{base}/write"), &format!(r#"{{"address":"{ADDRESS}"}}"#), j).await.0, 404);
        assert!(t.reads.lock().unwrap().is_empty());
        assert!(t.scans.lock().unwrap().is_empty());
    }

    #[tokio::test]
    async fn bluetooth_errors_become_http_statuses_and_the_same_error_on_the_client() {
        for (code, status) in [(BmsCode::NotFound, 404), (BmsCode::Timeout, 504), (BmsCode::Unavailable, 503), (BmsCode::Failed, 502)] {
            let msg = format!("because {}", code.as_str());
            let t = Arc::new(Fake { read_err: Some(BmsError::new(code, msg.clone())), ..Default::default() });
            let base = start(t).await;
            assert_eq!(post(&format!("{base}/read"), &format!(r#"{{"address":"{ADDRESS}","registers":[3]}}"#), "application/json").await.0, status);
            let e = HttpBmsTransport::new(&base).read(ADDRESS, &[3]).await.unwrap_err();
            assert_eq!((e.code, e.message), (code, msg));
        }
    }

    #[tokio::test]
    async fn an_unexpected_error_is_a_failed_not_a_crash() {
        let t = Arc::new(Fake { scan_err: Some(BmsError::new(BmsCode::Failed, "boom")), ..Default::default() });
        let base = start(t).await;
        let e = HttpBmsTransport::new(&base).scan(None).await.unwrap_err();
        assert_eq!((e.code, e.message.as_str()), (BmsCode::Failed, "boom"));
        assert_eq!(reqwest::get(format!("{base}/health")).await.unwrap().status().as_u16(), 200);
    }

    #[test]
    fn listens_on_loopback_only() {
        assert_eq!(parse_listen(None), Ok(("127.0.0.1".into(), 8477)));
        assert_eq!(parse_listen(Some("127.0.0.1:9000")), Ok(("127.0.0.1".into(), 9000)));
        assert_eq!(parse_listen(Some("[::1]:9000")), Ok(("::1".into(), 9000)));
        assert_eq!(parse_listen(Some("localhost:9000")), Ok(("localhost".into(), 9000)));
        assert!(parse_listen(Some("0.0.0.0:8477")).unwrap_err().contains("only listens on loopback"));
        assert!(parse_listen(Some("192.168.1.128:8477")).unwrap_err().contains("only listens on loopback"));
        assert!(parse_listen(Some("127.0.0.1:99999")).unwrap_err().contains("no valid port"));
        assert!(parse_listen(Some("127.0.0.1:abc")).unwrap_err().contains("no valid port"));
    }
}

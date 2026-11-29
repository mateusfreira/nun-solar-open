//! One bounded check of a printer over its local MQTT broker: connect with the
//! LAN access code, ask for a full report, return the first one, and always
//! disconnect. It never reconnects, so it is safe with details that may be wrong.

use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use std::time::Duration;

use nunsolar_collector_common::{mqtt, now_ms};
use serde_json::{json, Value};
use tokio::io::{AsyncRead, AsyncWrite};

use crate::mappings::{merge_report, pushall_payload};

/// Why a probe failed:
/// - BadAccessCode: the broker refused the connection (CONNACK return code).
/// - Unreachable: no TCP/TLS connection to the address.
/// - Timeout: nothing answered at that address in time.
/// - NoReport: connected and accepted, but no status arrived for this serial
///   (reports are per-serial topics, so usually a wrong serial).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProbeFailure {
    BadAccessCode,
    Unreachable,
    Timeout,
    NoReport,
}

#[derive(Debug, Clone, PartialEq)]
pub struct ProbeError {
    pub reason: ProbeFailure,
    pub message: String,
}

impl std::fmt::Display for ProbeError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for ProbeError {}

fn fail(reason: ProbeFailure, message: String) -> ProbeError {
    ProbeError { reason, message }
}

/// Probes over a stream produced by `connect` (TLS in production, a scripted
/// broker in tests).
pub async fn probe_with<S, F>(connect: F, host: &str, port: u16, serial: &str, access_code: &str, timeout: Duration) -> Result<Value, ProbeError>
where
    S: AsyncRead + AsyncWrite + Unpin + Send + 'static,
    F: std::future::Future<Output = anyhow::Result<S>>,
{
    let connected = Arc::new(AtomicBool::new(false));
    let flag = connected.clone();
    let work = async move {
        let stream = connect.await.map_err(|e| {
            let timed_out = e.chain().any(|c| c.downcast_ref::<std::io::Error>().map_or(false, |io| io.kind() == std::io::ErrorKind::TimedOut))
                || e.to_string().contains("timed out");
            if timed_out {
                fail(ProbeFailure::Timeout, format!("No answer from {host}:{port} ({e})"))
            } else {
                fail(ProbeFailure::Unreachable, format!("Could not connect to {host}:{port} ({e})"))
            }
        })?;
        let opts = mqtt::Options::new(format!("nunsolar_probe_{serial}_{}", now_ms())).credentials("bblp", access_code);
        let (client, mut rx) = mqtt::Client::connect(stream, &opts, timeout).await.map_err(|e| {
            let m = e.to_string();
            if m.starts_with("MQTT connection refused") {
                fail(ProbeFailure::BadAccessCode, format!("The printer refused the access code ({m})"))
            } else {
                fail(ProbeFailure::Unreachable, format!("Could not connect to {host}:{port} ({m})"))
            }
        })?;
        flag.store(true, Ordering::SeqCst);
        let no_report = || fail(ProbeFailure::NoReport, format!("The printer refused the status subscription for serial {serial}"));
        client.subscribe(&format!("device/{serial}/report"), 0).map_err(|_| no_report())?;
        client.publish(&format!("device/{serial}/request"), pushall_payload(1).to_string().as_bytes(), 0).map_err(|_| no_report())?;
        while let Some(m) = rx.recv().await {
            if let Ok(v) = serde_json::from_slice::<Value>(&m.payload) {
                return Ok(merge_report(&json!({}), &v));
            }
        }
        Err(fail(ProbeFailure::NoReport, format!("The printer at {host} accepted the connection but sent no status for serial {serial}")))
    };
    match tokio::time::timeout(timeout, work).await {
        Ok(r) => r,
        Err(_) if connected.load(Ordering::SeqCst) => {
            Err(fail(ProbeFailure::NoReport, format!("The printer at {host} accepted the connection but sent no status for serial {serial}")))
        }
        Err(_) => Err(fail(ProbeFailure::Timeout, format!("No answer from {host}:{port} within {} s", timeout.as_secs_f64().round() as u64))),
    }
}

/// Probes the printer at `host:8883` (self-signed TLS).
pub async fn probe_printer(host: &str, serial: &str, access_code: &str, timeout: Duration) -> Result<Value, ProbeError> {
    let h = host.to_string();
    let connect = async move { nunsolar_collector_common::tls::connect(&h, 8883, false, timeout).await };
    probe_with(connect, host, 8883, serial, access_code, timeout).await
}

#[cfg(test)]
mod tests {
    use super::*;
    use tokio::io::{AsyncReadExt, AsyncWriteExt, DuplexStream};

    const HOST: &str = "192.0.2.60";
    const SERIAL: &str = "01P00A000000001";

    /// Reads from the client until `n` whole MQTT packets arrived; returns them raw.
    async fn read_packets(b: &mut DuplexStream, n: usize) -> Vec<Vec<u8>> {
        let mut buf = vec![];
        let mut out = vec![];
        let mut chunk = [0u8; 2048];
        while out.len() < n {
            loop {
                match mqtt::decode(&buf).unwrap() {
                    Some((_, used)) => {
                        out.push(buf.drain(..used).collect());
                        if out.len() == n {
                            return out;
                        }
                    }
                    None => break,
                }
            }
            let k = b.read(&mut chunk).await.unwrap();
            assert!(k > 0, "client closed early");
            buf.extend_from_slice(&chunk[..k]);
        }
        out
    }

    fn contains(hay: &[u8], needle: &[u8]) -> bool {
        hay.windows(needle.len()).any(|w| w == needle)
    }

    fn ok_stream(s: DuplexStream) -> impl std::future::Future<Output = anyhow::Result<DuplexStream>> {
        async move { Ok(s) }
    }

    #[tokio::test]
    async fn connects_once_asks_for_a_full_report_and_returns_the_first_one() {
        let (a, mut b) = tokio::io::duplex(8192);
        let broker = tokio::spawn(async move {
            let c = read_packets(&mut b, 1).await.remove(0);
            assert_eq!(c[0], 0x10);
            assert!(contains(&c, b"bblp") && contains(&c, b"secret-code"));
            b.write_all(&[0x20, 2, 0, 0]).await.unwrap();
            let p = read_packets(&mut b, 2).await;
            assert_eq!(p[0][0], 0x82);
            assert!(contains(&p[0], format!("device/{SERIAL}/report").as_bytes()));
            assert_eq!(p[1][0] & 0xf0, 0x30);
            let (pk, _) = mqtt::decode(&p[1]).unwrap().unwrap();
            let mqtt::Packet::Publish { topic, payload, .. } = pk else { panic!() };
            assert_eq!(topic, format!("device/{SERIAL}/request"));
            let v: Value = serde_json::from_slice(&payload).unwrap();
            assert_eq!(v["pushing"]["command"], "pushall");
            let report = json!({"print": {"gcode_state": "IDLE", "nozzle_temper": 25}}).to_string();
            b.write_all(&mqtt::encode_publish(&format!("device/{SERIAL}/report"), report.as_bytes(), 0, 0)).await.unwrap();
            // The probe disconnects afterwards.
            let mut rest = vec![];
            let _ = b.read_to_end(&mut rest).await;
            assert!(rest.ends_with(&[0xE0, 0]) || rest.is_empty());
        });
        let r = probe_with(ok_stream(a), HOST, 8883, SERIAL, "secret-code", Duration::from_secs(5)).await.unwrap();
        assert_eq!(r, json!({"print": {"gcode_state": "IDLE", "nozzle_temper": 25}}));
        broker.await.unwrap();
    }

    #[tokio::test]
    async fn a_refused_connack_means_the_access_code_is_wrong() {
        let (a, mut b) = tokio::io::duplex(8192);
        tokio::spawn(async move {
            read_packets(&mut b, 1).await;
            b.write_all(&[0x20, 2, 0, 5]).await.unwrap();
            b
        });
        let e = probe_with(ok_stream(a), HOST, 8883, SERIAL, "bad", Duration::from_secs(5)).await.unwrap_err();
        assert_eq!(e.reason, ProbeFailure::BadAccessCode);
    }

    #[tokio::test]
    async fn a_socket_error_means_the_address_is_unreachable() {
        let connect = async {
            Err::<DuplexStream, _>(anyhow::Error::new(std::io::Error::new(std::io::ErrorKind::ConnectionRefused, "connect ECONNREFUSED")))
        };
        let e = probe_with(connect, HOST, 8883, SERIAL, "x", Duration::from_secs(5)).await.unwrap_err();
        assert_eq!(e.reason, ProbeFailure::Unreachable);
    }

    #[tokio::test(start_paused = true)]
    async fn times_out_when_nothing_answers() {
        let connect = std::future::pending::<anyhow::Result<DuplexStream>>();
        let e = probe_with(connect, HOST, 8883, SERIAL, "x", Duration::from_secs(5)).await.unwrap_err();
        assert_eq!(e.reason, ProbeFailure::Timeout);
        assert_eq!(e.message, "No answer from 192.0.2.60:8883 within 5 s");
    }

    #[tokio::test(start_paused = true)]
    async fn connected_but_silent_means_no_status_for_that_serial() {
        let (a, mut b) = tokio::io::duplex(8192);
        let broker = tokio::spawn(async move {
            read_packets(&mut b, 1).await;
            b.write_all(&[0x20, 2, 0, 0]).await.unwrap();
            read_packets(&mut b, 2).await;
            tokio::time::sleep(Duration::from_secs(60)).await;
            b
        });
        let e = probe_with(ok_stream(a), HOST, 8883, SERIAL, "x", Duration::from_secs(5)).await.unwrap_err();
        assert_eq!(e.reason, ProbeFailure::NoReport);
        broker.abort();
    }

    #[tokio::test]
    async fn settles_once_skipping_non_json_messages() {
        let (a, mut b) = tokio::io::duplex(8192);
        tokio::spawn(async move {
            read_packets(&mut b, 1).await;
            b.write_all(&[0x20, 2, 0, 0]).await.unwrap();
            read_packets(&mut b, 2).await;
            b.write_all(&mqtt::encode_publish("t", b"not json", 0, 0)).await.unwrap();
            b.write_all(&mqtt::encode_publish("t", br#"{"print":{"mc_percent":10}}"#, 0, 0)).await.unwrap();
            drop(b); // a late socket close changes nothing
        });
        let r = probe_with(ok_stream(a), HOST, 8883, SERIAL, "x", Duration::from_secs(5)).await.unwrap();
        assert_eq!(r, json!({"print": {"mc_percent": 10}}));
    }
}

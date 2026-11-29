//! Minimal Google Cast v2 sender: a TLS socket to the device's port 8009 carrying
//! length-prefixed protobuf `CastMessage`s with JSON payloads. Only what NunSolar needs
//! (connect, heartbeat, receiver status / launch / stop, one custom namespace) — so the
//! handful of protobuf fields are encoded by hand instead of pulling in a protobuf stack.
//!
//! ```text
//!   message CastMessage {
//!     required ProtocolVersion protocol_version = 1;  // 0 = CASTV2_1_0
//!     required string source_id      = 2;
//!     required string destination_id = 3;
//!     required string namespace      = 4;
//!     required PayloadType payload_type = 5;          // 0 = STRING
//!     optional string payload_utf8   = 6;
//!     optional bytes  payload_binary = 7;
//!   }
//! ```

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;

use serde_json::{json, Value};
use tokio::io::{AsyncRead, AsyncReadExt, AsyncWrite, AsyncWriteExt};
use tokio::net::TcpStream;
use tokio::sync::{broadcast, mpsc};
use tokio::task::JoinHandle;
use tokio_rustls::rustls;

pub const CAST_PORT: u16 = 8009;
pub const NS_CONNECTION: &str = "urn:x-cast:com.google.cast.tp.connection";
pub const NS_HEARTBEAT: &str = "urn:x-cast:com.google.cast.tp.heartbeat";
pub const NS_RECEIVER: &str = "urn:x-cast:com.google.cast.receiver";
pub const PLATFORM_RECEIVER: &str = "receiver-0";
const SENDER_ID: &str = "sender-nunsolar";
/// A frame larger than this is not a Cast message (the protocol caps them at 64 KiB).
const MAX_FRAME: usize = 1 << 20;

#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct CastMessage {
    pub source_id: String,
    pub destination_id: String,
    pub namespace: String,
    /// JSON text (binary payloads are not used by any namespace we talk to).
    pub payload: String,
}

fn varint(out: &mut Vec<u8>, n: usize) {
    let mut v = n as u64;
    while v > 0x7f {
        out.push(((v & 0x7f) as u8) | 0x80);
        v >>= 7;
    }
    out.push(v as u8);
}

fn string_field(out: &mut Vec<u8>, tag: u8, value: &str) {
    out.push(tag);
    varint(out, value.len());
    out.extend_from_slice(value.as_bytes());
}

/// One CastMessage → its wire frame (4-byte big-endian length + protobuf).
pub fn encode_frame(msg: &CastMessage) -> Vec<u8> {
    let mut body = Vec::with_capacity(32 + msg.payload.len());
    body.extend_from_slice(&[0x08, 0x00]); // protocol_version = CASTV2_1_0
    string_field(&mut body, 0x12, &msg.source_id);
    string_field(&mut body, 0x1a, &msg.destination_id);
    string_field(&mut body, 0x22, &msg.namespace);
    body.extend_from_slice(&[0x28, 0x00]); // payload_type = STRING
    string_field(&mut body, 0x32, &msg.payload);
    let mut frame = Vec::with_capacity(4 + body.len());
    frame.extend_from_slice(&(body.len() as u32).to_be_bytes());
    frame.extend_from_slice(&body);
    frame
}

/// Protobuf body (without the length prefix) → CastMessage. Unknown fields are skipped.
pub fn decode_message(body: &[u8]) -> Result<CastMessage, String> {
    let mut msg = CastMessage::default();
    let mut i = 0usize;
    let read_varint = |i: &mut usize| -> Result<u64, String> {
        let mut shift = 0u32;
        let mut value = 0u64;
        loop {
            let b = *body.get(*i).ok_or("truncated varint")?;
            *i += 1;
            value |= ((b & 0x7f) as u64) << shift;
            if b & 0x80 == 0 {
                return Ok(value);
            }
            shift += 7;
            if shift > 63 {
                return Err("varint too long".into());
            }
        }
    };
    while i < body.len() {
        let key = read_varint(&mut i)?;
        let field = key >> 3;
        match key & 7 {
            0 => {
                read_varint(&mut i)?;
            }
            1 => i += 8,
            5 => i += 4,
            2 => {
                let len = read_varint(&mut i)? as usize;
                if i + len > body.len() {
                    return Err("truncated field".into());
                }
                let text = String::from_utf8_lossy(&body[i..i + len]).into_owned();
                i += len;
                match field {
                    2 => msg.source_id = text,
                    3 => msg.destination_id = text,
                    4 => msg.namespace = text,
                    6 => msg.payload = text,
                    _ => {}
                }
            }
            w => return Err(format!("unsupported protobuf wire type {w}")),
        }
    }
    Ok(msg)
}

/// Splits a byte stream into CastMessage bodies.
#[derive(Default)]
pub struct FrameReader {
    buf: Vec<u8>,
}

impl FrameReader {
    pub fn push(&mut self, chunk: &[u8]) -> Result<Vec<Vec<u8>>, String> {
        self.buf.extend_from_slice(chunk);
        let mut frames = Vec::new();
        let mut at = 0usize;
        while self.buf.len() - at >= 4 {
            let len = u32::from_be_bytes(self.buf[at..at + 4].try_into().unwrap()) as usize;
            if len > MAX_FRAME {
                return Err(format!("cast frame of {len} bytes"));
            }
            if self.buf.len() - at < 4 + len {
                break;
            }
            frames.push(self.buf[at + 4..at + 4 + len].to_vec());
            at += 4 + len;
        }
        self.buf.drain(..at);
        Ok(frames)
    }
}

/// An incoming message with its JSON payload.
#[derive(Debug, Clone)]
pub struct Incoming {
    pub payload: Value,
    #[allow(dead_code)]
    pub msg: CastMessage,
}

trait Stream: AsyncRead + AsyncWrite + Unpin + Send {}
impl<T: AsyncRead + AsyncWrite + Unpin + Send> Stream for T {}

/// Cast devices present a per-device self-signed certificate: there is no CA to verify against.
#[derive(Debug)]
struct AcceptAnyCert(Arc<rustls::crypto::CryptoProvider>);

impl rustls::client::danger::ServerCertVerifier for AcceptAnyCert {
    fn verify_server_cert(
        &self,
        _end_entity: &rustls::pki_types::CertificateDer<'_>,
        _intermediates: &[rustls::pki_types::CertificateDer<'_>],
        _server_name: &rustls::pki_types::ServerName<'_>,
        _ocsp_response: &[u8],
        _now: rustls::pki_types::UnixTime,
    ) -> Result<rustls::client::danger::ServerCertVerified, rustls::Error> {
        Ok(rustls::client::danger::ServerCertVerified::assertion())
    }
    fn verify_tls12_signature(
        &self,
        message: &[u8],
        cert: &rustls::pki_types::CertificateDer<'_>,
        dss: &rustls::DigitallySignedStruct,
    ) -> Result<rustls::client::danger::HandshakeSignatureValid, rustls::Error> {
        rustls::crypto::verify_tls12_signature(message, cert, dss, &self.0.signature_verification_algorithms)
    }
    fn verify_tls13_signature(
        &self,
        message: &[u8],
        cert: &rustls::pki_types::CertificateDer<'_>,
        dss: &rustls::DigitallySignedStruct,
    ) -> Result<rustls::client::danger::HandshakeSignatureValid, rustls::Error> {
        rustls::crypto::verify_tls13_signature(message, cert, dss, &self.0.signature_verification_algorithms)
    }
    fn supported_verify_schemes(&self) -> Vec<rustls::SignatureScheme> {
        self.0.signature_verification_algorithms.supported_schemes()
    }
}

fn tls_connector() -> tokio_rustls::TlsConnector {
    static CFG: OnceLock<Arc<rustls::ClientConfig>> = OnceLock::new();
    let cfg = CFG.get_or_init(|| {
        let provider = Arc::new(rustls::crypto::ring::default_provider());
        let cfg = rustls::ClientConfig::builder_with_provider(provider.clone())
            .with_safe_default_protocol_versions()
            .expect("TLS versions")
            .dangerous()
            .with_custom_certificate_verifier(Arc::new(AcceptAnyCert(provider)))
            .with_no_client_auth();
        Arc::new(cfg)
    });
    tokio_rustls::TlsConnector::from(cfg.clone())
}

/// One sender connection to a Cast device. Short-lived: open, do one thing, close.
pub struct CastConnection {
    tx: Option<mpsc::UnboundedSender<Vec<u8>>>,
    incoming: broadcast::Sender<Arc<Incoming>>,
    close_error: Arc<Mutex<Option<String>>>,
    next_request_id: AtomicU64,
    reader: JoinHandle<()>,
    writer: Option<JoinHandle<()>>,
}

fn frame(namespace: &str, payload: &Value, destination: &str) -> Vec<u8> {
    encode_frame(&CastMessage {
        source_id: SENDER_ID.into(),
        destination_id: destination.into(),
        namespace: namespace.into(),
        payload: payload.to_string(),
    })
}

impl CastConnection {
    /// Opens the socket and the virtual connection to the platform receiver.
    /// `secure: false` (plain TCP) exists for tests; real devices only speak TLS.
    pub async fn connect(host: &str, port: u16, timeout_ms: u64, secure: bool) -> Result<CastConnection, String> {
        let open = async {
            let tcp = TcpStream::connect((host, port)).await.map_err(|e| format!("connect {e} {host}:{port}"))?;
            let _ = tcp.set_nodelay(true);
            if !secure {
                return Ok::<Box<dyn Stream>, String>(Box::new(tcp));
            }
            let name = rustls::pki_types::ServerName::try_from(host.to_string()).map_err(|e| e.to_string())?;
            let tls = tls_connector().connect(name, tcp).await.map_err(|e| e.to_string())?;
            Ok(Box::new(tls))
        };
        let stream = tokio::time::timeout(Duration::from_millis(timeout_ms), open)
            .await
            .map_err(|_| format!("timed out connecting to {host}:{port}"))??;
        let conn = Self::over(stream);
        conn.send(NS_CONNECTION, &json!({"type": "CONNECT"}), PLATFORM_RECEIVER)?;
        Ok(conn)
    }

    fn over(stream: Box<dyn Stream>) -> CastConnection {
        let (mut rd, mut wr) = tokio::io::split(stream);
        let (tx, mut rx) = mpsc::unbounded_channel::<Vec<u8>>();
        let (incoming, _) = broadcast::channel::<Arc<Incoming>>(256);
        let close_error = Arc::new(Mutex::new(None::<String>));

        let writer = tokio::spawn(async move {
            while let Some(bytes) = rx.recv().await {
                if wr.write_all(&bytes).await.is_err() {
                    return;
                }
            }
            let _ = wr.flush().await;
            let _ = wr.shutdown().await;
        });

        let reader = {
            let tx = tx.clone();
            let incoming = incoming.clone();
            let close_error = close_error.clone();
            tokio::spawn(async move {
                let mut fr = FrameReader::default();
                let mut buf = vec![0u8; 16 * 1024];
                let why = loop {
                    let n = match rd.read(&mut buf).await {
                        Ok(0) => break "cast connection closed".to_string(),
                        Ok(n) => n,
                        Err(e) => break e.to_string(),
                    };
                    let frames = match fr.push(&buf[..n]) {
                        Ok(f) => f,
                        Err(e) => break e,
                    };
                    for f in frames {
                        let Ok(msg) = decode_message(&f) else { continue };
                        let Ok(payload) = serde_json::from_str::<Value>(&msg.payload) else { continue };
                        // The device drops senders that do not answer its keep-alive.
                        if msg.namespace == NS_HEARTBEAT && payload.get("type").and_then(Value::as_str) == Some("PING") {
                            let dest = if msg.source_id.is_empty() { PLATFORM_RECEIVER } else { &msg.source_id };
                            let _ = tx.send(frame(NS_HEARTBEAT, &json!({"type": "PONG"}), dest));
                            continue;
                        }
                        let _ = incoming.send(Arc::new(Incoming { payload, msg }));
                    }
                };
                close_error.lock().unwrap().get_or_insert(why);
                // Dropping `incoming` here ends every waiter with "closed".
            })
        };
        CastConnection { tx: Some(tx), incoming, close_error, next_request_id: AtomicU64::new(1), reader, writer: Some(writer) }
    }

    fn closed_error(&self) -> String {
        self.close_error.lock().unwrap().clone().unwrap_or_else(|| "cast connection closed".into())
    }

    pub fn send(&self, namespace: &str, payload: &Value, destination: &str) -> Result<(), String> {
        if self.reader.is_finished() {
            return Err(self.closed_error());
        }
        let tx = self.tx.as_ref().ok_or_else(|| self.closed_error())?;
        tx.send(frame(namespace, payload, destination)).map_err(|_| self.closed_error())
    }

    /// Opens a virtual connection to a running app (its transportId) so it accepts our messages.
    pub fn connect_to(&self, transport_id: &str) -> Result<(), String> {
        self.send(NS_CONNECTION, &json!({"type": "CONNECT"}), transport_id)
    }

    /// Every incoming payload from now on.
    pub fn subscribe(&self) -> broadcast::Receiver<Arc<Incoming>> {
        self.incoming.subscribe()
    }

    /// The first payload on `rx` that `matches`; errors on timeout or a dropped socket.
    pub async fn wait_on(
        &self,
        rx: &mut broadcast::Receiver<Arc<Incoming>>,
        matches: impl Fn(&Incoming) -> bool,
        timeout_ms: u64,
        what: &str,
    ) -> Result<Value, String> {
        let wait = async {
            loop {
                if self.reader.is_finished() && rx.is_empty() {
                    return Err(self.closed_error());
                }
                match tokio::time::timeout(Duration::from_millis(50), rx.recv()).await {
                    Ok(Ok(m)) if matches(&m) => return Ok(m.payload.clone()),
                    Ok(Ok(_)) | Ok(Err(broadcast::error::RecvError::Lagged(_))) | Err(_) => continue,
                    Ok(Err(broadcast::error::RecvError::Closed)) => return Err(self.closed_error()),
                }
            }
        };
        tokio::time::timeout(Duration::from_millis(timeout_ms), wait)
            .await
            .map_err(|_| format!("timed out waiting for {what}"))?
    }

    /// Sends a platform request and resolves with the reply carrying the same requestId.
    pub async fn request(&self, mut payload: Value, timeout_ms: u64) -> Result<Value, String> {
        let request_id = self.next_request_id.fetch_add(1, Ordering::SeqCst);
        let what = format!("{} reply", payload.get("type").and_then(Value::as_str).unwrap_or(""));
        payload["requestId"] = json!(request_id);
        let mut rx = self.subscribe();
        self.send(NS_RECEIVER, &payload, PLATFORM_RECEIVER)?;
        self.wait_on(&mut rx, |m| m.payload.get("requestId").and_then(Value::as_u64) == Some(request_id), timeout_ms, &what).await
    }

    /// Flushes pending writes, then closes.
    pub async fn close(mut self) {
        self.reader.abort();
        self.tx.take();
        if let Some(w) = self.writer.take() {
            let _ = tokio::time::timeout(Duration::from_millis(500), w).await;
        }
    }
}

impl Drop for CastConnection {
    fn drop(&mut self) {
        self.reader.abort();
        if let Some(w) = self.writer.take() {
            // Let queued frames go out; the task ends once every sender is gone.
            drop(w);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn frames_a_message_exactly_as_the_protocol_defines_it() {
        let f = encode_frame(&CastMessage { source_id: "s".into(), destination_id: "d".into(), namespace: "n".into(), payload: "{}".into() });
        assert_eq!(f, vec![0, 0, 0, 17, 0x08, 0, 0x12, 1, 0x73, 0x1a, 1, 0x64, 0x22, 1, 0x6e, 0x28, 0, 0x32, 2, 0x7b, 0x7d]);
    }

    #[test]
    fn reads_messages_back_across_chunks_ignoring_unknown_fields() {
        let big = json!({"text": "ç".repeat(300)}).to_string();
        let a = encode_frame(&CastMessage {
            source_id: "sender-0".into(),
            destination_id: "receiver-0".into(),
            namespace: NS_RECEIVER.into(),
            payload: big.clone(),
        });
        let mut with_unknown = vec![0x08, 0x00, 0x12, 1, 0x61, 0x1a, 1, 0x62, 0x22, 1, 0x63, 0x28, 0x00, 0x32, 2, 0x7b, 0x7d];
        with_unknown.extend_from_slice(&[0x3a, 2, 9, 9, 0x40, 0x96, 0x01]);
        let mut stream = a.clone();
        stream.extend_from_slice(&(with_unknown.len() as u32).to_be_bytes());
        stream.extend_from_slice(&with_unknown);
        let mut r = FrameReader::default();
        let mut frames = r.push(&stream[..7]).unwrap();
        frames.extend(r.push(&stream[7..200]).unwrap());
        frames.extend(r.push(&stream[200..]).unwrap());
        assert_eq!(frames.len(), 2);
        assert_eq!(
            decode_message(&frames[0]).unwrap(),
            CastMessage { source_id: "sender-0".into(), destination_id: "receiver-0".into(), namespace: NS_RECEIVER.into(), payload: big }
        );
        assert_eq!(
            decode_message(&frames[1]).unwrap(),
            CastMessage { source_id: "a".into(), destination_id: "b".into(), namespace: "c".into(), payload: "{}".into() }
        );
    }

    #[test]
    fn refuses_a_frame_that_cannot_be_a_cast_message() {
        let err = FrameReader::default().push(&50_000_000u32.to_be_bytes()).unwrap_err();
        assert!(err.contains("cast frame"), "{err}");
    }

    #[tokio::test]
    async fn a_device_that_never_replies_does_not_hang_the_caller() {
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        let hold = tokio::spawn(async move {
            let (mut s, _) = l.accept().await.unwrap();
            let mut b = [0u8; 1024];
            while matches!(s.read(&mut b).await, Ok(n) if n > 0) {}
        });
        let conn = CastConnection::connect("127.0.0.1", port, 1000, false).await.unwrap();
        let err = conn.request(json!({"type": "GET_STATUS"}), 80).await.unwrap_err();
        assert!(err.contains("timed out waiting for GET_STATUS reply"), "{err}");
        conn.close().await;
        hold.abort();
    }
}

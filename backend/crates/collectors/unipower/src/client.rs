//! Modbus RTU through a transparent RS485-to-TCP bridge (raw RTU frames on a
//! TCP socket). The RS485 line can be noisy: replies may carry flipped bits,
//! dropped bytes and trailing junk, so every reply is CRC-checked, the frame
//! is looked for anywhere in what arrived, and a read is retried a few times.
//!
//! Read-only: only function 0x04 (read input registers) is ever sent.

use std::time::Duration;

use nunsolar_collector_common::modbus::{build_modbus_rtu_frame, find_rtu_exception, find_rtu_read_response};
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpStream;
use tokio::time::Instant;

use crate::registers::REGISTER_COUNT;

/// Read input registers: the one function code this crate sends.
const READ_INPUT_REGISTERS: u8 = 0x04;

#[derive(Debug, Clone, PartialEq)]
pub struct RtuBridge {
    pub host: String,
    pub port: u16,
    pub slave_id: u8,
}

#[derive(Debug, Clone)]
pub struct RetryPolicy {
    /// Tries per read before giving up.
    pub attempts: u32,
    /// How long one try waits for a good reply.
    pub read_timeout: Duration,
    /// Pause between tries.
    pub gap: Duration,
    pub connect_timeout: Duration,
}

impl Default for RetryPolicy {
    fn default() -> Self {
        RetryPolicy {
            attempts: 4,
            read_timeout: Duration::from_millis(1500),
            gap: Duration::from_millis(150),
            connect_timeout: Duration::from_secs(5),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum ReadError {
    /// The bridge did not accept a TCP connection.
    Unreachable { host: String, port: u16, reason: String },
    /// The bridge dropped the connection (its serial adapter is gone, or another client took over).
    Closed { host: String, port: u16 },
    /// Connected, but no reply with a good CRC came in any try.
    NoAnswer { attempts: u32 },
    /// The battery answered with a Modbus exception.
    Refused { code: u8 },
    /// A reply came, but its values are not those of a 48 V bank.
    Implausible,
}

impl std::fmt::Display for ReadError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ReadError::Unreachable { host, port, reason } => write!(f, "The RS485 bridge at {host}:{port} is not reachable ({reason})."),
            ReadError::Closed { host, port } => {
                write!(f, "The RS485 bridge at {host}:{port} closed the connection (is the USB adapter plugged in?).")
            }
            ReadError::NoAnswer { attempts } => write!(f, "The battery did not answer (asked {attempts} times)."),
            ReadError::Refused { code } => write!(f, "The battery refused the read (Modbus exception {code})."),
            ReadError::Implausible => {
                write!(f, "The battery answered with values that are not a 48 V bank (is its RS485 protocol set to 5?).")
            }
        }
    }
}

impl std::error::Error for ReadError {}

async fn connect(bridge: &RtuBridge, policy: &RetryPolicy) -> Result<TcpStream, ReadError> {
    let unreachable = |reason: String| ReadError::Unreachable { host: bridge.host.clone(), port: bridge.port, reason };
    match tokio::time::timeout(policy.connect_timeout, TcpStream::connect((bridge.host.as_str(), bridge.port))).await {
        Ok(Ok(s)) => {
            let _ = s.set_nodelay(true);
            Ok(s)
        }
        Ok(Err(e)) => Err(unreachable(e.to_string())),
        Err(_) => Err(unreachable("timeout".into())),
    }
}

/// Throws away whatever is waiting on the socket (late replies, line noise).
/// False when the bridge has closed the connection.
fn drain(stream: &TcpStream) -> bool {
    let mut buf = [0u8; 256];
    loop {
        match stream.try_read(&mut buf) {
            Ok(0) => return false,
            Ok(_) => continue,
            Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => return true,
            Err(_) => return false,
        }
    }
}

/// Reads `count` input registers from `start`, retrying on a noisy line.
/// Connects, reads and closes: the bridge takes one client at a time.
pub async fn read_input_registers(bridge: &RtuBridge, start: u16, count: u16, policy: &RetryPolicy) -> Result<Vec<u16>, ReadError> {
    let request = build_modbus_rtu_frame(bridge.slave_id, READ_INPUT_REGISTERS, start, count);
    let closed = || ReadError::Closed { host: bridge.host.clone(), port: bridge.port };
    let mut stream = connect(bridge, policy).await?;
    let attempts = policy.attempts.max(1);
    for attempt in 0..attempts {
        if attempt > 0 {
            tokio::time::sleep(policy.gap).await;
        }
        if !drain(&stream) || stream.write_all(&request).await.is_err() {
            return Err(closed());
        }
        let deadline = Instant::now() + policy.read_timeout;
        let mut got: Vec<u8> = Vec::with_capacity(128);
        let mut chunk = [0u8; 256];
        loop {
            match tokio::time::timeout_at(deadline, stream.read(&mut chunk)).await {
                Ok(Ok(n)) if n > 0 => {
                    got.extend_from_slice(&chunk[..n]);
                    if let Some(values) = find_rtu_read_response(&got, bridge.slave_id, READ_INPUT_REGISTERS, count) {
                        if attempt > 0 {
                            tracing::debug!(host = %bridge.host, attempt = attempt + 1, "Unipower read needed retries");
                        }
                        return Ok(values);
                    }
                    if let Some(code) = find_rtu_exception(&got, bridge.slave_id, READ_INPUT_REGISTERS) {
                        return Err(ReadError::Refused { code });
                    }
                }
                Ok(_) => return Err(closed()),
                Err(_) => break, // this try timed out
            }
        }
        tracing::debug!(host = %bridge.host, attempt = attempt + 1, bytes = got.len(), "Unipower: no valid reply");
    }
    Err(ReadError::NoAnswer { attempts })
}

/// Registers 0..31 of the bank, in one request.
pub async fn read_bank(bridge: &RtuBridge, policy: &RetryPolicy) -> Result<Vec<u16>, ReadError> {
    read_input_registers(bridge, 0, REGISTER_COUNT, policy).await
}

#[cfg(test)]
pub mod tests {
    use super::*;
    use crate::registers::tests::REAL;
    use nunsolar_collector_common::modbus::{build_rtu_read_response, crc16modbus};
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::Arc;
    use tokio::net::TcpListener;

    pub fn fast_policy() -> RetryPolicy {
        RetryPolicy {
            attempts: 4,
            read_timeout: Duration::from_millis(200),
            gap: Duration::from_millis(10),
            connect_timeout: Duration::from_secs(1),
        }
    }

    /// A fake bridge: `reply(n)` gives the bytes for the n-th request (0-based).
    /// It checks every request is a well-formed function 0x04 read.
    pub async fn fake_bridge(reply: impl Fn(usize) -> Vec<u8> + Send + Sync + 'static) -> (u16, Arc<AtomicUsize>) {
        let l = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        let count = Arc::new(AtomicUsize::new(0));
        let c2 = count.clone();
        let reply = Arc::new(reply);
        tokio::spawn(async move {
            loop {
                let Ok((mut s, _)) = l.accept().await else { return };
                let c3 = c2.clone();
                let reply = reply.clone();
                tokio::spawn(async move {
                    let mut req = [0u8; 8];
                    while s.read_exact(&mut req).await.is_ok() {
                        assert_eq!(req[1], 0x04, "only function 4 is ever sent");
                        assert_eq!(u16::from_le_bytes([req[6], req[7]]), crc16modbus(&req[..6]));
                        let n = c3.fetch_add(1, Ordering::SeqCst);
                        let bytes = reply(n);
                        // Split the reply in two to exercise the reassembly.
                        let mid = bytes.len() / 2;
                        if s.write_all(&bytes[..mid]).await.is_err() {
                            return;
                        }
                        tokio::time::sleep(Duration::from_millis(5)).await;
                        if s.write_all(&bytes[mid..]).await.is_err() {
                            return;
                        }
                    }
                });
            }
        });
        (port, count)
    }

    pub fn bridge(port: u16) -> RtuBridge {
        RtuBridge { host: "127.0.0.1".into(), port, slave_id: 1 }
    }

    pub fn good() -> Vec<u8> {
        build_rtu_read_response(1, 4, &REAL)
    }

    #[tokio::test]
    async fn reads_a_clean_reply_with_trailing_noise() {
        let (port, count) = fake_bridge(|_| {
            let mut b = good();
            b.extend([0xff, 0xff]);
            b
        })
        .await;
        assert_eq!(read_bank(&bridge(port), &fast_policy()).await.unwrap(), REAL.to_vec());
        assert_eq!(count.load(Ordering::SeqCst), 1);
    }

    #[tokio::test]
    async fn retries_past_corrupt_replies() {
        let (port, count) = fake_bridge(|n| {
            let mut b = good();
            match n {
                0 => b[10] ^= 0x04, // a flipped bit
                1 => {
                    b.remove(20); // a dropped byte
                }
                _ => b.insert(0, 0xff), // junk before the frame
            }
            b
        })
        .await;
        assert_eq!(read_bank(&bridge(port), &fast_policy()).await.unwrap(), REAL.to_vec());
        assert_eq!(count.load(Ordering::SeqCst), 3);
    }

    #[tokio::test]
    async fn gives_up_after_the_attempts() {
        let (port, count) = fake_bridge(|_| vec![0xff; 10]).await;
        let e = read_bank(&bridge(port), &fast_policy()).await.unwrap_err();
        assert_eq!(e, ReadError::NoAnswer { attempts: 4 });
        assert_eq!(e.to_string(), "The battery did not answer (asked 4 times).");
        assert_eq!(count.load(Ordering::SeqCst), 4);
    }

    #[tokio::test]
    async fn an_exception_is_reported() {
        let (port, _) = fake_bridge(|_| {
            let mut b = vec![1, 0x84, 0x02];
            let crc = crc16modbus(&b);
            b.extend(crc.to_le_bytes());
            b
        })
        .await;
        assert_eq!(read_bank(&bridge(port), &fast_policy()).await.unwrap_err(), ReadError::Refused { code: 2 });
    }

    #[tokio::test]
    async fn an_unreachable_bridge_is_said_in_plain_words() {
        let l = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        drop(l);
        let e = read_bank(&bridge(port), &fast_policy()).await.unwrap_err();
        assert!(e.to_string().starts_with(&format!("The RS485 bridge at 127.0.0.1:{port} is not reachable (")));
    }

    #[tokio::test]
    async fn a_bridge_that_hangs_up_is_said_in_plain_words() {
        let l = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        tokio::spawn(async move {
            let (s, _) = l.accept().await.unwrap();
            drop(s);
        });
        let e = read_bank(&bridge(port), &fast_policy()).await.unwrap_err();
        assert_eq!(e.to_string(), format!("The RS485 bridge at 127.0.0.1:{port} closed the connection (is the USB adapter plugged in?)."));
    }
}

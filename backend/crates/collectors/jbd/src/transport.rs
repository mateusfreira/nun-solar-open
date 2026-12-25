//! The way to the batteries. Only whole operations: every read connects, asks,
//! and disconnects again, so the battery's single Bluetooth connection is free
//! for the phone app in between.

use std::collections::BTreeMap;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Arc;

use futures_util::future::BoxFuture;
use serde::{Deserialize, Serialize};

/// Why a Bluetooth operation did not work.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BmsCode {
    /// The Bluetooth helper is not running, or the server has no usable adapter.
    Unavailable,
    /// The battery is not advertising: out of range, or another app holds its one connection.
    NotFound,
    /// It connected but did not answer in time.
    Timeout,
    /// The request itself was refused (not a battery address, not a read register).
    Invalid,
    Failed,
}

impl BmsCode {
    pub fn as_str(self) -> &'static str {
        match self {
            BmsCode::Unavailable => "unavailable",
            BmsCode::NotFound => "not_found",
            BmsCode::Timeout => "timeout",
            BmsCode::Invalid => "invalid",
            BmsCode::Failed => "failed",
        }
    }
    pub fn parse(s: &str) -> Option<BmsCode> {
        Some(match s {
            "unavailable" => BmsCode::Unavailable,
            "not_found" => BmsCode::NotFound,
            "timeout" => BmsCode::Timeout,
            "invalid" => BmsCode::Invalid,
            "failed" => BmsCode::Failed,
            _ => return None,
        })
    }
    /// HTTP status the helper answers with.
    pub fn http_status(self) -> u16 {
        match self {
            BmsCode::Invalid => 400,
            BmsCode::NotFound => 404,
            BmsCode::Unavailable => 503,
            BmsCode::Timeout => 504,
            BmsCode::Failed => 502,
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct BmsError {
    pub code: BmsCode,
    pub message: String,
}

impl BmsError {
    pub fn new(code: BmsCode, message: impl Into<String>) -> Self {
        BmsError { code, message: message.into() }
    }
}

impl std::fmt::Display for BmsError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for BmsError {}

impl From<crate::protocol::FrameError> for BmsError {
    fn from(e: crate::protocol::FrameError) -> Self {
        BmsError::new(BmsCode::Failed, e.0)
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct NearbyBms {
    pub address: String,
    pub name: Option<String>,
    /// Signal strength in dBm (closer to 0 = stronger); None when BlueZ no longer has one.
    pub rssi: Option<i32>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct BmsHealth {
    pub ok: bool,
    /// Bluetooth address of the server's adapter, when there is one.
    pub adapter: Option<String>,
    pub reason: Option<String>,
}

/// When the helper last tried to reach a battery and last heard one (epoch ms, None = not yet).
/// A host watchdog (scripts/ble-heal) uses it: reads going on but nothing heard for long means
/// the radio may have hung.
#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct BmsActivity {
    pub started_at: u64,
    pub tried_at: Option<u64>,
    pub heard_at: Option<u64>,
}

/// Raw reply frames per register, exactly as the battery sent them.
pub type BmsFrames = BTreeMap<u8, Vec<u8>>;

pub trait BmsTransport: Send + Sync {
    fn health(&self) -> BoxFuture<'_, BmsHealth>;
    /// Batteries (JBD service ff00) advertising nearby right now. None = the default (8 s).
    fn scan(&self, seconds: Option<u32>) -> BoxFuture<'_, Result<Vec<NearbyBms>, BmsError>>;
    fn read<'a>(&'a self, address: &'a str, registers: &'a [u8]) -> BoxFuture<'a, Result<BmsFrames, BmsError>>;
    /// When a battery was last looked for and heard; None for transports that do not keep it.
    fn activity(&self) -> Option<BmsActivity> {
        None
    }
}

/// "a5:c2:37:18:8f:36" → "A5:C2:37:18:8F:36"; None when it is not a Bluetooth address.
pub fn normalize_address(value: &str) -> Option<String> {
    let a = value.trim().to_uppercase().replace('-', ":");
    let parts: Vec<&str> = a.split(':').collect();
    let ok = parts.len() == 6 && parts.iter().all(|p| p.len() == 2 && p.bytes().all(|c| c.is_ascii_hexdigit()));
    ok.then_some(a)
}

/// Runs async jobs one at a time, in order: the adapter does one thing at a time.
#[derive(Default, Clone)]
pub struct SerialQueue {
    lock: Arc<tokio::sync::Mutex<()>>,
    waiting: Arc<AtomicUsize>,
}

impl SerialQueue {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn pending(&self) -> usize {
        self.waiting.load(Ordering::SeqCst)
    }

    pub async fn run<T>(&self, job: impl std::future::Future<Output = T>) -> T {
        self.waiting.fetch_add(1, Ordering::SeqCst);
        let _g = self.lock.lock().await; // tokio's Mutex is fair: FIFO
        let out = job.await;
        self.waiting.fetch_sub(1, Ordering::SeqCst);
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Mutex;
    use std::time::Duration;

    #[test]
    fn normalises_addresses_and_rejects_everything_else() {
        assert_eq!(normalize_address("a5:c2:37:18:8f:36").as_deref(), Some("A5:C2:37:18:8F:36"));
        assert_eq!(normalize_address(" A5-C2-37-18-8F-36 ").as_deref(), Some("A5:C2:37:18:8F:36"));
        for bad in ["", "A5:C2:37:18:8F", "A5:C2:37:18:8F:3G", "/org/bluez/hci0", "../../x", "12"] {
            assert_eq!(normalize_address(bad), None, "{bad}");
        }
    }

    #[tokio::test]
    async fn serial_queue_runs_jobs_one_at_a_time_in_order_and_survives_a_failure() {
        let q = SerialQueue::new();
        let log = Arc::new(Mutex::new(Vec::<String>::new()));
        let job = |name: &'static str, ms: u64, fail: bool| {
            let q = q.clone();
            let log = log.clone();
            async move {
                q.run(async {
                    log.lock().unwrap().push(format!("start {name}"));
                    tokio::time::sleep(Duration::from_millis(ms)).await;
                    log.lock().unwrap().push(format!("end {name}"));
                    if fail {
                        Err(name)
                    } else {
                        Ok(name)
                    }
                })
                .await
            }
        };
        let (a, b, c) = tokio::join!(job("a", 15, false), job("b", 1, true), job("c", 1, false));
        assert_eq!(*log.lock().unwrap(), ["start a", "end a", "start b", "end b", "start c", "end c"]);
        assert_eq!((a.is_ok(), b.is_ok(), c.is_ok()), (true, false, true));
        assert_eq!(q.pending(), 0);
    }
}

//! Reads a Unipower bank on a timer (default every 30 s, `UNIPOWER_POLL_INTERVAL`
//! in ms). Each poll connects to the bridge, reads registers 0..31 and closes.

use std::sync::Arc;
use std::time::Duration;

use nunsolar_collector_common::slow::SlowReadingGate;
use nunsolar_collector_common::{now_ms, Sink};
use nunsolar_core::ReadingBatch;

use crate::client::{read_bank, ReadError, RetryPolicy, RtuBridge};
use crate::registers::{decode, is_plausible, to_readings};

pub const DEFAULT_PORT: u16 = 7020;
pub const DEFAULT_SLAVE_ID: u8 = 1;

/// `UNIPOWER_POLL_INTERVAL` (ms), default 30 s.
pub fn poll_interval_from_env() -> Duration {
    let ms = std::env::var("UNIPOWER_POLL_INTERVAL")
        .ok()
        .and_then(|v| nunsolar_collector_common::parse_int_prefix(&v))
        .filter(|n| *n > 0)
        .unwrap_or(30_000);
    Duration::from_millis(ms as u64)
}

/// Called with the reason while the bank cannot be read, and with None once it can again.
pub type OnProblem = Arc<dyn Fn(Option<String>) + Send + Sync>;

pub struct UnipowerCollector {
    device_id: String,
    bridge: RtuBridge,
    policy: RetryPolicy,
    gate: SlowReadingGate,
    consecutive_errors: u32,
    on_problem: Option<OnProblem>,
}

impl UnipowerCollector {
    pub fn new(device_id: &str, bridge: RtuBridge, on_problem: Option<OnProblem>) -> Self {
        UnipowerCollector {
            device_id: device_id.to_string(),
            bridge,
            policy: RetryPolicy::default(),
            gate: SlowReadingGate::default(),
            consecutive_errors: 0,
            on_problem,
        }
    }

    pub fn with_policy(mut self, policy: RetryPolicy) -> Self {
        self.policy = policy;
        self
    }

    fn problem(&self, p: Option<String>) {
        if let Some(cb) = &self.on_problem {
            cb(p);
        }
    }

    /// One poll. Never fails: a failed read writes nothing and its reason is reported.
    pub async fn poll(&mut self, now: impl FnOnce() -> i64) -> Option<ReadingBatch> {
        let res = read_bank(&self.bridge, &self.policy).await.and_then(|regs| match decode(&regs) {
            Ok(s) if is_plausible(&s) => Ok(s),
            _ => Err(ReadError::Implausible),
        });
        match res {
            Ok(sample) => {
                let now = now();
                let r = to_readings(&sample);
                let mut readings = r.fast;
                readings.extend(self.gate.filter(r.slow, now));
                if self.consecutive_errors > 0 {
                    tracing::info!(device = %self.device_id, after = self.consecutive_errors, "Unipower bank is readable again");
                }
                self.consecutive_errors = 0;
                self.problem(None);
                Some(ReadingBatch { device_id: self.device_id.clone(), timestamp: now, readings })
            }
            Err(e) => {
                self.consecutive_errors += 1;
                if self.consecutive_errors == 1 || self.consecutive_errors % 20 == 0 {
                    tracing::warn!(device = %self.device_id, attempt = self.consecutive_errors, "Unipower bank read failed: {e}");
                } else {
                    tracing::debug!(device = %self.device_id, attempt = self.consecutive_errors, "Unipower bank read failed: {e}");
                }
                self.problem(Some(e.to_string()));
                None
            }
        }
    }

    /// Reads at once, then every `interval` (missed ticks are skipped), until
    /// aborted or the sink closes.
    pub async fn run(mut self, interval: Duration, sink: Sink) -> anyhow::Result<()> {
        tracing::info!(device = %self.device_id, host = %self.bridge.host, port = self.bridge.port, slave = self.bridge.slave_id, "Unipower collector starting");
        let mut tick = tokio::time::interval(interval);
        tick.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
        loop {
            tick.tick().await;
            if let Some(batch) = self.poll(now_ms).await {
                sink.send(batch).map_err(|_| anyhow::anyhow!("reading sink closed"))?;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::client::tests::{bridge, fake_bridge, fast_policy, good};
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::Mutex;

    fn problems() -> (Arc<Mutex<Vec<Option<String>>>>, OnProblem) {
        let p = Arc::new(Mutex::new(vec![]));
        let p2 = p.clone();
        (p, Arc::new(move |x| p2.lock().unwrap().push(x)))
    }

    #[tokio::test]
    async fn fast_readings_every_poll_slow_ones_on_change() {
        let (port, _) = fake_bridge(|_| good()).await;
        let (probs, cb) = problems();
        let mut c = UnipowerCollector::new("bank", bridge(port), Some(cb)).with_policy(fast_policy());
        let b = c.poll(|| 1_000).await.unwrap();
        assert_eq!((b.device_id.as_str(), b.timestamp), ("bank", 1_000));
        let names: Vec<&str> = b.readings.iter().map(|r| r.metric_name.as_str()).collect();
        for m in ["battery_voltage", "battery_soc", "battery_soh", "bms_pack_count", "battery_remaining_ah", "bms_status"] {
            assert!(names.contains(&m), "{m}");
        }
        let b2 = c.poll(|| 31_000).await.unwrap();
        let names: Vec<&str> = b2.readings.iter().map(|r| r.metric_name.as_str()).collect();
        assert_eq!(names, vec!["battery_voltage", "battery_current", "battery_power", "battery_soc", "battery_temperature"]);
        assert_eq!(*probs.lock().unwrap(), vec![None, None]);
    }

    #[tokio::test]
    async fn every_miss_is_reported_and_a_read_clears_it() {
        let fail = Arc::new(AtomicBool::new(false));
        let f2 = fail.clone();
        let (port, _) = fake_bridge(move |_| if f2.load(Ordering::SeqCst) { vec![0xff; 4] } else { good() }).await;
        let (probs, cb) = problems();
        let mut p = fast_policy();
        p.attempts = 1;
        let mut c = UnipowerCollector::new("bank", bridge(port), Some(cb)).with_policy(p);
        assert!(c.poll(|| 1).await.is_some());
        fail.store(true, Ordering::SeqCst);
        assert!(c.poll(|| 2).await.is_none());
        assert_eq!(probs.lock().unwrap()[1].as_deref(), Some("The battery did not answer (asked 1 times)."));
        fail.store(false, Ordering::SeqCst);
        assert!(c.poll(|| 3).await.is_some());
        assert_eq!(probs.lock().unwrap().last().unwrap(), &None);
    }

    #[tokio::test]
    async fn values_that_are_not_a_48v_bank_are_refused() {
        use crate::registers::tests::REAL;
        let mut r = REAL;
        r[10] = 1200; // 12 V
        let (port, _) = fake_bridge(move |_| nunsolar_collector_common::modbus::build_rtu_read_response(1, 4, &r)).await;
        let (probs, cb) = problems();
        let mut c = UnipowerCollector::new("bank", bridge(port), Some(cb)).with_policy(fast_policy());
        assert!(c.poll(|| 1).await.is_none());
        assert_eq!(
            probs.lock().unwrap()[0].as_deref(),
            Some("The battery answered with values that are not a 48 V bank (is its RS485 protocol set to 5?).")
        );
    }

    #[tokio::test]
    async fn a_down_bridge_is_reported_at_once() {
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        drop(l);
        let (probs, cb) = problems();
        let mut c = UnipowerCollector::new("bank", bridge(port), Some(cb)).with_policy(fast_policy());
        assert!(c.poll(|| 1).await.is_none());
        assert!(probs.lock().unwrap()[0].as_deref().unwrap().starts_with(&format!("The RS485 bridge at 127.0.0.1:{port} is not reachable (")));
    }
}

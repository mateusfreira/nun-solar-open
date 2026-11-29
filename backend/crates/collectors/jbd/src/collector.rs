//! Reads one JBD ("XiaoXiang") battery on a timer. Every round connects, reads
//! and disconnects (the transport does that), so the phone app can still get
//! in. Read-only: the transport can only ask for the three read registers.

use std::sync::Arc;
use std::time::Duration;

use nunsolar_collector_common::{now_ms, Sink};
use nunsolar_core::ReadingBatch;

use crate::protocol::{decode_basic_info, decode_cell_voltages, parse_frame, JbdBasicInfo};
use crate::readings::{to_readings, SlowReadingGate};
use crate::transport::{normalize_address, BmsCode, BmsError, BmsTransport};

#[derive(Debug, Clone, PartialEq)]
pub struct BmsSample {
    pub info: JbdBasicInfo,
    pub cells: Vec<f64>,
}

/// One read of a battery: basic info and cell voltages, decoded and checked.
pub async fn read_bms_sample(transport: &dyn BmsTransport, address: &str) -> Result<BmsSample, BmsError> {
    let frames = transport.read(address, &[0x03, 0x04]).await?;
    let basic = frames.get(&0x03).ok_or_else(|| BmsError::new(BmsCode::Failed, "The battery did not send its basic info."))?;
    let parsed = parse_frame(basic)?;
    if parsed.register != 0x03 {
        return Err(BmsError::new(BmsCode::Failed, "The battery answered with the wrong register."));
    }
    let info = decode_basic_info(&parsed.data)?;
    let cells = match frames.get(&0x04) {
        Some(f) => decode_cell_voltages(&parse_frame(f)?.data)?,
        None => vec![],
    };
    Ok(BmsSample { info, cells })
}

/// Plain words for why a battery could not be read.
pub fn describe_bms_problem(err: &BmsError) -> String {
    match err.code {
        BmsCode::NotFound => {
            "Cannot connect to the battery: it is out of Bluetooth range, or the XiaoXiang app is connected to it (close the app).".into()
        }
        BmsCode::Timeout => "The battery connected but did not answer in time.".into(),
        _ => err.message.clone(),
    }
}

/// Called with the reason while the battery cannot be read, and with None once it can again.
pub type OnProblem = Arc<dyn Fn(Option<String>) + Send + Sync>;

pub struct JbdCollector {
    device_id: String,
    address: Option<String>,
    transport: Arc<dyn BmsTransport>,
    gate: SlowReadingGate,
    consecutive_errors: u32,
    ever_read: bool,
    on_problem: Option<OnProblem>,
}

impl JbdCollector {
    /// `address` is the raw `connectionInfo.address` (normalised here).
    pub fn new(device_id: &str, address: Option<&str>, transport: Arc<dyn BmsTransport>, on_problem: Option<OnProblem>) -> Self {
        JbdCollector {
            device_id: device_id.to_string(),
            address: address.and_then(normalize_address),
            transport,
            gate: SlowReadingGate::default(),
            consecutive_errors: 0,
            ever_read: false,
            on_problem,
        }
    }

    pub fn with_heartbeat(mut self, ms: i64) -> Self {
        self.gate = SlowReadingGate::new(ms);
        self
    }

    fn problem(&self, p: Option<String>) {
        if let Some(cb) = &self.on_problem {
            cb(p);
        }
    }

    /// One round. Never fails: a failed read writes nothing and is reported
    /// (at once before the first success, for a missing helper or address,
    /// otherwise when it lasts three rounds: a phone app borrowing the battery
    /// for a minute is normal).
    pub async fn poll(&mut self, now: impl FnOnce() -> i64) -> Option<ReadingBatch> {
        let res = match &self.address {
            None => Err(BmsError::new(BmsCode::Invalid, "This battery has no Bluetooth address.")),
            Some(a) => read_bms_sample(self.transport.as_ref(), a).await,
        };
        match res {
            Ok(BmsSample { info, cells }) => {
                let now = now();
                let r = to_readings(&info, &cells);
                let mut readings = r.fast;
                readings.extend(self.gate.filter(r.slow, now));
                if self.consecutive_errors > 0 {
                    tracing::info!(device = %self.device_id, after = self.consecutive_errors, "JBD battery is readable again");
                }
                self.consecutive_errors = 0;
                self.ever_read = true;
                self.problem(None);
                Some(ReadingBatch { device_id: self.device_id.clone(), timestamp: now, readings })
            }
            Err(e) => {
                self.consecutive_errors += 1;
                if self.consecutive_errors == 1 || self.consecutive_errors == 3 {
                    tracing::warn!(device = %self.device_id, code = e.code.as_str(), attempt = self.consecutive_errors, "JBD battery read failed: {}", e.message);
                } else {
                    tracing::debug!(device = %self.device_id, code = e.code.as_str(), attempt = self.consecutive_errors, "JBD battery read failed: {}", e.message);
                }
                if !self.ever_read || self.consecutive_errors >= 3 || matches!(e.code, BmsCode::Unavailable | BmsCode::Invalid) {
                    self.problem(Some(describe_bms_problem(&e)));
                }
                None
            }
        }
    }

    /// Reads at once, then every `interval` (a round still running delays the
    /// next one; missed ticks are skipped), until aborted or the sink closes.
    pub async fn run(mut self, interval: Duration, sink: Sink) -> anyhow::Result<()> {
        tracing::info!(device = %self.device_id, address = ?self.address, "JBD battery collector starting");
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
pub mod tests {
    use super::*;
    use crate::protocol::fixtures::*;
    use crate::transport::{BmsFrames, BmsHealth, NearbyBms};
    use futures_util::future::BoxFuture;
    use std::sync::Mutex;

    pub const ADDRESS: &str = "AA:BB:CC:DD:EE:01";

    pub fn good_frames() -> BmsFrames {
        let mut f = BmsFrames::new();
        f.insert(3, frame_of(&A_BASIC));
        f.insert(4, frame_of(&A_CELLS));
        f
    }

    type ReadFn = Box<dyn Fn() -> Result<BmsFrames, BmsError> + Send + Sync>;

    pub struct FakeTransport {
        pub reads: Mutex<Vec<(String, Vec<u8>)>>,
        read: ReadFn,
        pub delay: Duration,
    }

    impl FakeTransport {
        pub fn new(read: impl Fn() -> Result<BmsFrames, BmsError> + Send + Sync + 'static) -> Arc<Self> {
            Arc::new(FakeTransport { reads: Mutex::new(vec![]), read: Box::new(read), delay: Duration::ZERO })
        }
        pub fn count(&self) -> usize {
            self.reads.lock().unwrap().len()
        }
    }

    impl BmsTransport for FakeTransport {
        fn health(&self) -> BoxFuture<'_, BmsHealth> {
            Box::pin(async { BmsHealth { ok: true, adapter: None, reason: None } })
        }
        fn scan(&self, _s: Option<u32>) -> BoxFuture<'_, Result<Vec<NearbyBms>, BmsError>> {
            Box::pin(async { Ok(vec![]) })
        }
        fn read<'a>(&'a self, address: &'a str, registers: &'a [u8]) -> BoxFuture<'a, Result<BmsFrames, BmsError>> {
            self.reads.lock().unwrap().push((address.to_string(), registers.to_vec()));
            Box::pin(async move {
                if !self.delay.is_zero() {
                    tokio::time::sleep(self.delay).await;
                }
                (self.read)()
            })
        }
    }

    #[tokio::test]
    async fn sample_asks_for_basic_info_and_cells() {
        let t = FakeTransport::new(|| Ok(good_frames()));
        let s = read_bms_sample(t.as_ref(), ADDRESS).await.unwrap();
        assert_eq!(t.reads.lock().unwrap()[0], (ADDRESS.to_string(), vec![3, 4]));
        assert_eq!(s.info.voltage_v, 13.31);
        assert_eq!(s.cells, vec![3.329, 3.329, 3.33, 3.329]);
    }

    #[tokio::test]
    async fn sample_fails_on_missing_corrupt_or_wrong_register() {
        let e = read_bms_sample(FakeTransport::new(|| Ok(BmsFrames::new())).as_ref(), ADDRESS).await.unwrap_err();
        assert!(e.message.contains("did not send its basic info"));
        let e = read_bms_sample(
            FakeTransport::new(|| {
                let mut c = frame_of(&A_BASIC);
                c[6] ^= 0xff;
                Ok(BmsFrames::from([(3, c)]))
            })
            .as_ref(),
            ADDRESS,
        )
        .await
        .unwrap_err();
        assert!(e.message.contains("checksum"));
        let e = read_bms_sample(FakeTransport::new(|| Ok(BmsFrames::from([(3, make_frame(4, &[0x0d, 0x01], 0))]))).as_ref(), ADDRESS)
            .await
            .unwrap_err();
        assert!(e.message.contains("wrong register"));
    }

    #[tokio::test]
    async fn sample_works_without_cell_voltages() {
        let s = read_bms_sample(FakeTransport::new(|| Ok(BmsFrames::from([(3, frame_of(&A_BASIC))]))).as_ref(), ADDRESS).await.unwrap();
        assert!(s.cells.is_empty());
    }

    fn problems() -> (Arc<Mutex<Vec<Option<String>>>>, OnProblem) {
        let p = Arc::new(Mutex::new(vec![]));
        let p2 = p.clone();
        (p, Arc::new(move |x| p2.lock().unwrap().push(x)))
    }

    #[tokio::test]
    async fn reads_with_the_normalised_address_then_only_what_moves() {
        let t = FakeTransport::new(|| Ok(good_frames()));
        let (probs, cb) = problems();
        let mut c = JbdCollector::new("bat-1", Some(&ADDRESS.to_lowercase()), t.clone(), Some(cb));
        let b = c.poll(|| 1_000_000).await.unwrap();
        assert_eq!(t.reads.lock().unwrap()[0], (ADDRESS.to_string(), vec![3, 4]));
        assert_eq!((b.device_id.as_str(), b.timestamp), ("bat-1", 1_000_000));
        let v = |m: &str| b.readings.iter().find(|r| r.metric_name == m).map(|r| r.value);
        assert_eq!(v("battery_voltage"), Some(13.31));
        assert_eq!(v("battery_soc"), Some(99.0));
        assert_eq!(v("battery_remaining_ah"), Some(95.41));
        assert_eq!(v("cell_voltage_1"), Some(3.329));
        assert_eq!(v("battery_cycles"), Some(236.0));
        assert_eq!(v("bms_discharge_fet"), Some(1.0));
        let b2 = c.poll(|| 1_060_000).await.unwrap();
        let names: Vec<&str> = b2.readings.iter().map(|r| r.metric_name.as_str()).collect();
        assert!(names.contains(&"battery_voltage"));
        assert!(!names.contains(&"cell_voltage_1"));
        assert!(!names.contains(&"battery_cycles"));
        assert_eq!(*probs.lock().unwrap(), vec![None, None]);
    }

    #[tokio::test]
    async fn a_failed_read_writes_nothing_and_the_first_failure_is_reported() {
        let t = FakeTransport::new(|| Err(BmsError::new(BmsCode::NotFound, "not advertising")));
        let (probs, cb) = problems();
        let mut c = JbdCollector::new("bat-1", Some(ADDRESS), t, Some(cb));
        assert!(c.poll(|| 1).await.is_none());
        let p = probs.lock().unwrap();
        assert_eq!(p.len(), 1);
        assert!(p[0].as_ref().unwrap().contains("XiaoXiang app is connected to it"));
    }

    #[tokio::test]
    async fn after_working_a_miss_is_reported_when_it_lasts_three_rounds() {
        let fail = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let f2 = fail.clone();
        let t = FakeTransport::new(move || {
            if f2.load(std::sync::atomic::Ordering::SeqCst) {
                Err(BmsError::new(BmsCode::NotFound, "not advertising"))
            } else {
                Ok(good_frames())
            }
        });
        let (probs, cb) = problems();
        let mut c = JbdCollector::new("bat-1", Some(ADDRESS), t, Some(cb));
        let mut batches = 0;
        batches += c.poll(|| 1).await.is_some() as i32;
        fail.store(true, std::sync::atomic::Ordering::SeqCst);
        c.poll(|| 2).await;
        c.poll(|| 3).await;
        assert_eq!(*probs.lock().unwrap(), vec![None], "two misses: the phone app borrowing it is normal");
        c.poll(|| 4).await;
        assert!(probs.lock().unwrap()[1].as_ref().unwrap().contains("close the app"));
        fail.store(false, std::sync::atomic::Ordering::SeqCst);
        batches += c.poll(|| 5).await.is_some() as i32;
        assert_eq!(probs.lock().unwrap().last().unwrap(), &None);
        assert_eq!(batches, 2);
    }

    #[tokio::test]
    async fn a_missing_helper_is_reported_at_once_even_after_it_worked() {
        let fail = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let f2 = fail.clone();
        let t = FakeTransport::new(move || {
            if f2.load(std::sync::atomic::Ordering::SeqCst) {
                Err(BmsError::new(BmsCode::Unavailable, "The Bluetooth helper is not running on this server."))
            } else {
                Ok(good_frames())
            }
        });
        let (probs, cb) = problems();
        let mut c = JbdCollector::new("bat-1", Some(ADDRESS), t, Some(cb));
        c.poll(|| 1).await;
        fail.store(true, std::sync::atomic::Ordering::SeqCst);
        c.poll(|| 2).await;
        assert_eq!(probs.lock().unwrap().last().unwrap().as_deref(), Some("The Bluetooth helper is not running on this server."));
    }

    #[tokio::test]
    async fn no_usable_address_never_reaches_the_transport() {
        let t = FakeTransport::new(|| Ok(good_frames()));
        let (probs, cb) = problems();
        let mut c = JbdCollector::new("bat-1", Some("not-an-address"), t.clone(), Some(cb));
        assert!(c.poll(|| 1).await.is_none());
        assert_eq!(t.count(), 0);
        assert_eq!(*probs.lock().unwrap(), vec![Some("This battery has no Bluetooth address.".to_string())]);
    }

    #[tokio::test(start_paused = true)]
    async fn run_reads_at_once_then_every_interval_never_overlapping() {
        let t = Arc::new(FakeTransport { reads: Mutex::new(vec![]), read: Box::new(|| Ok(good_frames())), delay: Duration::from_secs(150) });
        let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel();
        let c = JbdCollector::new("bat-1", Some(ADDRESS), t.clone(), None);
        let h = tokio::spawn(c.run(Duration::from_secs(60), tx));
        tokio::time::sleep(Duration::from_secs(1)).await;
        assert_eq!(t.count(), 1);
        tokio::time::sleep(Duration::from_secs(120)).await;
        assert_eq!(t.count(), 1, "a slow read is never overlapped");
        tokio::time::sleep(Duration::from_secs(40)).await; // read done at 150 s; next tick at 180 s
        assert!(rx.try_recv().is_ok());
        tokio::time::sleep(Duration::from_secs(30)).await;
        assert_eq!(t.count(), 2);
        h.abort();
    }

    #[test]
    fn describes_problems_in_plain_words() {
        assert!(describe_bms_problem(&BmsError::new(BmsCode::Timeout, "x")).contains("did not answer in time"));
        assert_eq!(
            describe_bms_problem(&BmsError::new(BmsCode::Unavailable, "Bluetooth is turned off on this server.")),
            "Bluetooth is turned off on this server."
        );
        assert_eq!(describe_bms_problem(&BmsError::new(BmsCode::Failed, "boom")), "boom");
    }
}

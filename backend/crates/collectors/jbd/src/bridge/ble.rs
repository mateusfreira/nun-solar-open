//! JBD batteries over Bluetooth LE, through a [`BleBackend`] (BlueZ via
//! `bluer` with the `ble` feature, a fake in tests).
//!
//! One operation at a time (the adapter does not multiplex well). A read always
//! ends with a disconnect, even when it fails: BlueZ keeps a link open after
//! its client dies, and a battery that stays connected stops advertising, which
//! would lock the owner's phone app out.

use std::sync::{Arc, Mutex};
use std::time::Duration;

use futures_util::future::BoxFuture;
use tokio::sync::mpsc::UnboundedReceiver;
use tokio::time::Instant;

use crate::protocol::{assert_read_frame, build_read_request, is_read_register, FrameAssembler, JBD_SERVICE_UUID};
use crate::transport::{normalize_address, BmsActivity, BmsCode, BmsError, BmsFrames, BmsHealth, BmsTransport, NearbyBms, SerialQueue};

#[derive(Debug, Clone, PartialEq)]
pub struct BleAdapter {
    pub address: Option<String>,
    pub powered: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct BleDevice {
    pub address: String,
    pub name: Option<String>,
    /// Only present while the device is heard advertising.
    pub rssi: Option<i32>,
    pub uuids: Vec<String>,
    pub connected: bool,
}

/// What the transport needs from the Bluetooth stack.
pub trait BleBackend: Send + Sync {
    /// True once the connection to the stack (system bus) is lost.
    fn is_closed(&self) -> bool;
    /// The adapter to use: a powered one if any, else any; None = no adapter.
    fn adapter(&self) -> BoxFuture<'_, anyhow::Result<Option<BleAdapter>>>;
    fn start_discovery(&self) -> BoxFuture<'_, anyhow::Result<()>>;
    fn stop_discovery(&self) -> BoxFuture<'_, ()>;
    fn devices(&self) -> BoxFuture<'_, anyhow::Result<Vec<BleDevice>>>;
    fn connect<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<()>>;
    fn disconnect<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<()>>;
    fn services_resolved<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<bool>>;
    /// Starts notifications on ff01; None when the device has no ff01/ff02 characteristics.
    fn open_jbd<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<Option<UnboundedReceiver<Vec<u8>>>>>;
    /// Writes (without response) to ff02.
    fn write<'a>(&'a self, address: &'a str, bytes: &'a [u8]) -> BoxFuture<'a, anyhow::Result<()>>;
    fn close_jbd<'a>(&'a self, address: &'a str) -> BoxFuture<'a, ()>;
}

pub type Opener = Arc<dyn Fn() -> BoxFuture<'static, anyhow::Result<Arc<dyn BleBackend>>> + Send + Sync>;

#[derive(Debug, Clone)]
pub struct BleOptions {
    /// How long to wait for the battery's next advertisement before a read.
    pub find: Duration,
    pub connect_timeout: Duration,
    pub resolve_timeout: Duration,
    /// How long to wait for a reply before asking once more, and then before giving up.
    pub reply_timeout: Duration,
    /// Pause between two requests on one connection.
    pub gap: Duration,
    pub poll: Duration,
}

impl Default for BleOptions {
    fn default() -> Self {
        BleOptions {
            find: Duration::from_secs(15),
            connect_timeout: Duration::from_secs(15),
            resolve_timeout: Duration::from_secs(12),
            reply_timeout: Duration::from_millis(2500),
            gap: Duration::from_millis(150),
            poll: Duration::from_millis(250),
        }
    }
}

pub struct BleBmsTransport {
    open: Opener,
    backend: Mutex<Option<Arc<dyn BleBackend>>>,
    queue: SerialQueue,
    o: BleOptions,
    seen: Mutex<BmsActivity>,
}

fn epoch_ms() -> u64 {
    std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map(|d| d.as_millis() as u64).unwrap_or(0)
}

fn failed(e: anyhow::Error) -> BmsError {
    match e.downcast::<BmsError>() {
        Ok(b) => b,
        Err(e) => BmsError::new(BmsCode::Failed, format!("{e:#}")),
    }
}

impl BleBmsTransport {
    pub fn new(open: Opener, o: BleOptions) -> Self {
        BleBmsTransport { open, backend: Mutex::new(None), queue: SerialQueue::new(), o, seen: Mutex::new(BmsActivity { started_at: epoch_ms(), tried_at: None, heard_at: None }) }
    }

    /// A battery was looked for (and, when `heard`, at least one answered the radio).
    fn note(&self, heard: bool) {
        let now = epoch_ms();
        let mut s = self.seen.lock().unwrap();
        s.tried_at = Some(now);
        if heard {
            s.heard_at = Some(now);
        }
    }

    async fn ensure(&self) -> Result<Arc<dyn BleBackend>, BmsError> {
        if let Some(b) = self.backend.lock().unwrap().as_ref().filter(|b| !b.is_closed()) {
            return Ok(b.clone());
        }
        *self.backend.lock().unwrap() = None;
        match (self.open)().await {
            Ok(b) => {
                *self.backend.lock().unwrap() = Some(b.clone());
                Ok(b)
            }
            Err(e) => Err(BmsError::new(BmsCode::Unavailable, format!("Bluetooth is not available on this server: {e:#}"))),
        }
    }

    async fn adapter(b: &dyn BleBackend) -> Result<BleAdapter, BmsError> {
        match b.adapter().await.map_err(failed)? {
            Some(a) if a.powered => Ok(a),
            Some(_) => Err(BmsError::new(BmsCode::Unavailable, "Bluetooth is turned off on this server.")),
            None => Err(BmsError::new(BmsCode::Unavailable, "This server has no Bluetooth adapter.")),
        }
    }

    /// Runs discovery for up to `d`, calling `tick` every poll; stops early when it returns true.
    async fn discover<F>(&self, b: &dyn BleBackend, d: Duration, mut tick: F) -> Result<bool, BmsError>
    where
        F: FnMut(Vec<BleDevice>) -> bool,
    {
        b.start_discovery().await.map_err(failed)?;
        let end = Instant::now() + d;
        let r = async {
            loop {
                tokio::time::sleep(self.o.poll).await;
                if tick(b.devices().await.map_err(failed)?) {
                    return Ok(true);
                }
                if Instant::now() >= end {
                    return Ok(false);
                }
            }
        }
        .await;
        b.stop_discovery().await;
        r
    }

    fn lost(&self, e: BmsError, b: &dyn BleBackend) -> BmsError {
        if e.code == BmsCode::Failed && b.is_closed() {
            *self.backend.lock().unwrap() = None;
            return BmsError::new(BmsCode::Unavailable, "The connection to the system bus was lost.");
        }
        e
    }

    async fn read_inner(&self, b: &dyn BleBackend, address: &str, registers: &[u8]) -> Result<BmsFrames, BmsError> {
        Self::adapter(b).await?;
        // Connect only to a battery heard advertising just now (BlueZ shows a signal strength
        // only then): connecting to one it merely remembers often went nowhere on real hardware.
        let found = self.discover(b, self.o.find, |ds| ds.iter().any(|d| d.address == address && d.rssi.is_some())).await?;
        self.note(found);
        if !found {
            return Err(BmsError::new(BmsCode::NotFound, format!("{address} is not advertising: it is out of range, or another app is connected to it.")));
        }
        let res = self.session(b, address, registers).await;
        // Also cancels a connection attempt that is still pending.
        if let Err(e) = tokio::time::timeout(Duration::from_secs(8), b.disconnect(address)).await.unwrap_or_else(|_| Err(anyhow::anyhow!("timed out"))) {
            tracing::warn!(address, "Could not disconnect from the battery: {e:#}");
        }
        res
    }

    async fn session(&self, b: &dyn BleBackend, address: &str, registers: &[u8]) -> Result<BmsFrames, BmsError> {
        // A connection attempt is now and then aborted by the radio for no lasting reason: try twice.
        let mut attempt = 1;
        loop {
            let r = tokio::time::timeout(self.o.connect_timeout, b.connect(address)).await.unwrap_or_else(|_| Err(anyhow::anyhow!("connection timed out")));
            match r {
                Ok(()) => break,
                Err(e) if attempt >= 2 => {
                    return Err(BmsError::new(
                        BmsCode::NotFound,
                        format!("{address} did not accept a connection: it is out of range, or another app is connected to it. ({e:#})"),
                    ))
                }
                Err(_) => {
                    let _ = b.disconnect(address).await;
                    tokio::time::sleep(Duration::from_millis(800)).await;
                    attempt += 1;
                }
            }
        }
        let resolve_by = Instant::now() + self.o.resolve_timeout;
        while !b.services_resolved(address).await.map_err(failed)? {
            if Instant::now() > resolve_by {
                return Err(BmsError::new(BmsCode::Timeout, format!("{address} connected but its services did not show up in time.")));
            }
            tokio::time::sleep(Duration::from_millis(100)).await;
        }
        let Some(mut rx) = b.open_jbd(address).await.map_err(failed)? else {
            return Err(BmsError::new(BmsCode::Failed, format!("{address} is not a JBD battery (no ff01 / ff02 characteristics).")));
        };
        let mut asm = FrameAssembler::new();
        let mut frames = BmsFrames::new();
        for &register in registers {
            let request = build_read_request(register)?;
            let mut frame = None;
            // The first request after connecting is sometimes swallowed: ask once more before giving up.
            for _ in 0..2 {
                if frame.is_some() {
                    break;
                }
                asm.reset();
                while rx.try_recv().is_ok() {} // answers nobody waits for any more
                assert_read_frame(&request)?; // the one place bytes leave for a battery: read requests only
                b.write(address, &request).await.map_err(failed)?;
                let deadline = Instant::now() + self.o.reply_timeout;
                frame = loop {
                    match tokio::time::timeout_at(deadline, rx.recv()).await {
                        Ok(Some(chunk)) => {
                            if let Some(f) = asm.push(&chunk) {
                                if f[1] == register {
                                    break Some(f);
                                } // else: a late answer to an earlier request
                            }
                        }
                        Ok(None) | Err(_) => break None,
                    }
                };
            }
            let f = frame.ok_or_else(|| BmsError::new(BmsCode::Timeout, format!("{address} did not answer register {register}.")))?;
            frames.insert(register, f);
            tokio::time::sleep(self.o.gap).await;
        }
        let _ = tokio::time::timeout(Duration::from_secs(5), b.close_jbd(address)).await;
        Ok(frames)
    }

    /// Disconnects every JBD battery BlueZ still holds a link to. Run at start:
    /// a helper that died in the middle of a read leaves its battery connected.
    pub async fn drop_leftover_links(&self) -> Result<Vec<String>, BmsError> {
        self.queue
            .run(async {
                let b = self.ensure().await?;
                let mut dropped = vec![];
                for d in b.devices().await.map_err(failed)? {
                    if !d.connected || !d.uuids.iter().any(|u| u == JBD_SERVICE_UUID) {
                        continue;
                    }
                    match b.disconnect(&d.address).await {
                        Ok(()) => dropped.push(d.address),
                        Err(e) => tracing::warn!(address = %d.address, "Could not drop a leftover battery link: {e:#}"),
                    }
                }
                Ok(dropped)
            })
            .await
    }
}

impl BmsTransport for BleBmsTransport {
    fn health(&self) -> BoxFuture<'_, BmsHealth> {
        // Not queued: a health check must answer while a read is in progress.
        Box::pin(async move {
            let r = async {
                let b = self.ensure().await?;
                Self::adapter(b.as_ref()).await
            }
            .await;
            match r {
                Ok(a) => BmsHealth { ok: true, adapter: a.address, reason: None },
                Err(e) => BmsHealth { ok: false, adapter: None, reason: Some(e.message) },
            }
        })
    }

    fn scan(&self, seconds: Option<u32>) -> BoxFuture<'_, Result<Vec<NearbyBms>, BmsError>> {
        let secs = seconds.unwrap_or(8).clamp(2, 30);
        Box::pin(self.queue.run(async move {
            let b = self.ensure().await?;
            let r = async {
                Self::adapter(b.as_ref()).await?;
                // Signal strength only exists while discovering, so it is collected on the way.
                let mut seen: Vec<NearbyBms> = vec![];
                self.discover(b.as_ref(), Duration::from_secs(secs as u64), |ds| {
                    for d in ds {
                        let Some(rssi) = d.rssi else { continue };
                        if !d.uuids.iter().any(|u| u == JBD_SERVICE_UUID) {
                            continue;
                        }
                        match seen.iter_mut().find(|s| s.address == d.address) {
                            Some(s) => {
                                s.rssi = Some(s.rssi.unwrap_or(rssi).max(rssi));
                                s.name = d.name.clone().or(s.name.take());
                            }
                            None => seen.push(NearbyBms { address: d.address.clone(), name: d.name.clone(), rssi: Some(rssi) }),
                        }
                    }
                    false
                })
                .await?;
                seen.sort_by(|a, b| b.rssi.unwrap_or(-999).cmp(&a.rssi.unwrap_or(-999)));
                self.note(!seen.is_empty());
                Ok(seen)
            }
            .await;
            r.map_err(|e| self.lost(e, b.as_ref()))
        }))
    }

    fn read<'a>(&'a self, address: &'a str, registers: &'a [u8]) -> BoxFuture<'a, Result<BmsFrames, BmsError>> {
        Box::pin(async move {
            let address = normalize_address(address).ok_or_else(|| BmsError::new(BmsCode::Invalid, "That is not a Bluetooth address."))?;
            if registers.is_empty() || registers.len() > 3 || !registers.iter().all(|r| is_read_register(*r)) {
                return Err(BmsError::new(BmsCode::Invalid, "Only the read registers 3, 4 and 5 can be requested."));
            }
            self.queue
                .run(async {
                    let b = self.ensure().await?;
                    self.read_inner(b.as_ref(), &address, registers).await.map_err(|e| self.lost(e, b.as_ref()))
                })
                .await
        })
    }

    fn activity(&self) -> Option<BmsActivity> {
        Some(*self.seen.lock().unwrap())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::protocol::fixtures::*;
    use crate::protocol::{from_hex, to_hex};
    use std::collections::HashMap;
    use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
    use tokio::sync::mpsc;

    const A: &str = "AA:BB:CC:DD:EE:01";
    const B: &str = "AA:BB:CC:DD:EE:02";

    #[derive(Clone, Default)]
    struct Dev {
        address: String,
        name: Option<String>,
        uuids: Option<Vec<String>>,
        rssi: Option<i32>,
        connected: bool,
        hidden: bool,
        connect_error: bool,
        connect_failures: u32,
        replies: Option<HashMap<u8, Vec<String>>>,
        swallow: u32,
    }

    fn replies(pairs: &[(u8, &Reply)]) -> Option<HashMap<u8, Vec<String>>> {
        Some(pairs.iter().map(|(r, rep)| (*r, rep.chunks.iter().map(|c| c.to_string()).collect())).collect())
    }
    fn battery_a() -> Dev {
        Dev {
            address: A.into(),
            name: Some("DP04S014L4S100A".into()),
            rssi: Some(-55),
            replies: replies(&[(3, &A_BASIC), (4, &A_CELLS), (5, &A_HARDWARE)]),
            ..Default::default()
        }
    }
    fn battery_b() -> Dev {
        Dev { address: B.into(), name: Some("DP04S014L4S100A".into()), rssi: Some(-62), replies: replies(&[(3, &B_BASIC), (4, &B_CELLS)]), ..Default::default() }
    }

    struct FakeBus {
        closed: AtomicBool,
        devices: Mutex<Vec<Dev>>,
        calls: Mutex<Vec<String>>,
        writes: Mutex<Vec<String>>,
        adapter: Mutex<Option<bool>>,
        discovering: AtomicBool,
        notify: Mutex<HashMap<String, mpsc::UnboundedSender<Vec<u8>>>>,
    }

    impl FakeBus {
        fn new(devices: Vec<Dev>) -> Arc<Self> {
            Arc::new(FakeBus {
                closed: AtomicBool::new(false),
                devices: Mutex::new(devices),
                calls: Mutex::new(vec![]),
                writes: Mutex::new(vec![]),
                adapter: Mutex::new(Some(true)),
                discovering: AtomicBool::new(false),
                notify: Mutex::new(HashMap::new()),
            })
        }
        fn call(&self, m: &str, addr: &str) -> anyhow::Result<()> {
            if self.closed.load(Ordering::SeqCst) {
                anyhow::bail!("closed");
            }
            self.calls.lock().unwrap().push(format!("{m} {addr}").trim().to_string());
            Ok(())
        }
        fn members(&self) -> Vec<String> {
            self.calls.lock().unwrap().iter().map(|c| c.split(' ').next().unwrap().to_string()).collect()
        }
        fn with<R>(&self, addr: &str, f: impl FnOnce(&mut Dev) -> R) -> Option<R> {
            self.devices.lock().unwrap().iter_mut().find(|d| d.address == addr).map(f)
        }
    }

    impl BleBackend for FakeBus {
        fn is_closed(&self) -> bool {
            self.closed.load(Ordering::SeqCst)
        }
        fn adapter(&self) -> BoxFuture<'_, anyhow::Result<Option<BleAdapter>>> {
            Box::pin(async move {
                self.call("GetManagedObjects", "")?;
                Ok(self.adapter.lock().unwrap().map(|p| BleAdapter { address: Some("00:11:22:33:44:55".into()), powered: p }))
            })
        }
        fn start_discovery(&self) -> BoxFuture<'_, anyhow::Result<()>> {
            Box::pin(async move {
                self.call("StartDiscovery", "")?;
                self.discovering.store(true, Ordering::SeqCst);
                for d in self.devices.lock().unwrap().iter_mut() {
                    d.hidden = false;
                }
                Ok(())
            })
        }
        fn stop_discovery(&self) -> BoxFuture<'_, ()> {
            Box::pin(async move {
                let _ = self.call("StopDiscovery", "");
                self.discovering.store(false, Ordering::SeqCst);
            })
        }
        fn devices(&self) -> BoxFuture<'_, anyhow::Result<Vec<BleDevice>>> {
            Box::pin(async move {
                self.call("GetManagedObjects", "")?;
                let disc = self.discovering.load(Ordering::SeqCst);
                Ok(self
                    .devices
                    .lock()
                    .unwrap()
                    .iter()
                    .filter(|d| !d.hidden)
                    .map(|d| BleDevice {
                        address: d.address.clone(),
                        name: d.name.clone(),
                        rssi: if disc { d.rssi } else { None },
                        uuids: d.uuids.clone().unwrap_or_else(|| vec![JBD_SERVICE_UUID.into()]),
                        connected: d.connected,
                    })
                    .collect())
            })
        }
        fn connect<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<()>> {
            Box::pin(async move {
                self.call("Connect", address)?;
                self.with(address, |d| {
                    if d.connect_error {
                        anyhow::bail!("le-connection-abort-by-local");
                    }
                    if d.connect_failures > 0 {
                        d.connect_failures -= 1;
                        anyhow::bail!("le-connection-abort-by-local");
                    }
                    d.connected = true;
                    Ok(())
                })
                .unwrap_or_else(|| Err(anyhow::anyhow!("no such device")))
            })
        }
        fn disconnect<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<()>> {
            Box::pin(async move {
                self.call("Disconnect", address)?;
                self.with(address, |d| d.connected = false);
                self.notify.lock().unwrap().remove(address);
                Ok(())
            })
        }
        fn services_resolved<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<bool>> {
            Box::pin(async move {
                self.call("Get", address)?;
                Ok(self.with(address, |d| d.connected).unwrap_or(false))
            })
        }
        fn open_jbd<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<Option<UnboundedReceiver<Vec<u8>>>>> {
            Box::pin(async move {
                self.call("GetManagedObjects", "")?;
                if self.with(address, |d| d.replies.is_none()).unwrap_or(true) {
                    return Ok(None);
                }
                self.call("StartNotify", address)?;
                let (tx, rx) = mpsc::unbounded_channel();
                self.notify.lock().unwrap().insert(address.to_string(), tx);
                Ok(Some(rx))
            })
        }
        fn write<'a>(&'a self, address: &'a str, bytes: &'a [u8]) -> BoxFuture<'a, anyhow::Result<()>> {
            Box::pin(async move {
                self.call("WriteValue", address)?;
                self.writes.lock().unwrap().push(to_hex(bytes));
                let chunks = self.with(address, |d| {
                    if d.swallow > 0 {
                        d.swallow -= 1;
                        return vec![];
                    }
                    d.replies.as_ref().and_then(|r| r.get(&bytes[2]).cloned()).unwrap_or_default()
                });
                if let Some(tx) = self.notify.lock().unwrap().get(address) {
                    for c in chunks.unwrap_or_default() {
                        let _ = tx.send(from_hex(&c).unwrap());
                    }
                }
                Ok(())
            })
        }
        fn close_jbd<'a>(&'a self, address: &'a str) -> BoxFuture<'a, ()> {
            Box::pin(async move {
                let _ = self.call("StopNotify", address);
            })
        }
    }

    fn opts() -> BleOptions {
        BleOptions {
            find: Duration::from_secs(5),
            connect_timeout: Duration::from_secs(15),
            resolve_timeout: Duration::from_secs(12),
            reply_timeout: Duration::from_millis(25),
            gap: Duration::ZERO,
            poll: Duration::from_millis(500),
        }
    }

    fn setup(devices: Vec<Dev>) -> (Arc<FakeBus>, BleBmsTransport, Arc<AtomicUsize>) {
        let bus = FakeBus::new(devices);
        let opens = Arc::new(AtomicUsize::new(0));
        let (b, o) = (bus.clone(), opens.clone());
        let opener: Opener = Arc::new(move || {
            o.fetch_add(1, Ordering::SeqCst);
            let b: Arc<dyn BleBackend> = b.clone();
            Box::pin(async move { Ok(b) })
        });
        (bus, BleBmsTransport::new(opener, opts()), opens)
    }

    #[tokio::test(start_paused = true)]
    async fn connects_asks_returns_the_frames_and_always_disconnects() {
        let (bus, t, _) = setup(vec![battery_a()]);
        let f = t.read(&A.to_lowercase(), &[3, 4, 5]).await.unwrap();
        assert_eq!(f[&3], frame_of(&A_BASIC));
        assert_eq!(f[&4], frame_of(&A_CELLS));
        assert_eq!(f[&5], frame_of(&A_HARDWARE));
        assert_eq!(
            bus.members(),
            [
                "GetManagedObjects",
                "StartDiscovery",
                "GetManagedObjects",
                "StopDiscovery",
                "Connect",
                "Get",
                "GetManagedObjects",
                "StartNotify",
                "WriteValue",
                "WriteValue",
                "WriteValue",
                "StopNotify",
                "Disconnect"
            ]
        );
        assert_eq!(*bus.writes.lock().unwrap(), [A_BASIC.request, A_CELLS.request, A_HARDWARE.request]);
        assert!(!bus.with(A, |d| d.connected).unwrap());
    }

    #[tokio::test(start_paused = true)]
    async fn looks_for_a_battery_bluez_does_not_know() {
        let (bus, t, _) = setup(vec![Dev { hidden: true, ..battery_a() }]);
        assert!(t.read(A, &[3]).await.unwrap().contains_key(&3));
        assert!(!bus.discovering.load(Ordering::SeqCst));
    }

    #[tokio::test(start_paused = true)]
    async fn a_remembered_but_silent_battery_is_not_found_without_connecting() {
        let (bus, t, _) = setup(vec![Dev { rssi: None, ..battery_a() }]);
        assert_eq!(t.read(A, &[3]).await.unwrap_err().code, BmsCode::NotFound);
        assert!(!bus.members().contains(&"Connect".to_string()));
        assert!(!bus.discovering.load(Ordering::SeqCst));
        let (bus, t, _) = setup(vec![]);
        assert_eq!(t.read(A, &[3]).await.unwrap_err().code, BmsCode::NotFound);
        assert!(bus.members().contains(&"StopDiscovery".to_string()));
    }

    #[tokio::test(start_paused = true)]
    async fn refused_twice_is_not_found_and_the_attempt_is_cancelled() {
        let (bus, t, _) = setup(vec![Dev { connect_error: true, ..battery_a() }]);
        assert_eq!(t.read(A, &[3]).await.unwrap_err().code, BmsCode::NotFound);
        assert_eq!(bus.members().iter().filter(|m| *m == "Connect").count(), 2);
        assert_eq!(bus.members().last().unwrap(), "Disconnect");
        assert!(bus.writes.lock().unwrap().is_empty());
    }

    #[tokio::test(start_paused = true)]
    async fn aborted_once_is_tried_again() {
        let (bus, t, _) = setup(vec![Dev { connect_failures: 1, ..battery_a() }]);
        assert_eq!(t.read(A, &[3]).await.unwrap()[&3], frame_of(&A_BASIC));
        assert_eq!(bus.members().iter().filter(|m| *m == "Connect").count(), 2);
        assert!(!bus.with(A, |d| d.connected).unwrap());
    }

    #[tokio::test(start_paused = true)]
    async fn asks_again_when_the_first_request_is_swallowed() {
        let (bus, t, _) = setup(vec![Dev { swallow: 1, ..battery_a() }]);
        assert_eq!(t.read(A, &[3, 4]).await.unwrap()[&3], frame_of(&A_BASIC));
        assert_eq!(*bus.writes.lock().unwrap(), [A_BASIC.request, A_BASIC.request, A_CELLS.request]);
    }

    #[tokio::test(start_paused = true)]
    async fn never_answering_is_a_timeout_and_it_is_disconnected() {
        let (bus, t, _) = setup(vec![Dev { replies: Some(HashMap::new()), ..battery_a() }]);
        assert_eq!(t.read(A, &[3]).await.unwrap_err().code, BmsCode::Timeout);
        assert_eq!(*bus.writes.lock().unwrap(), [A_BASIC.request, A_BASIC.request]);
        assert!(!bus.with(A, |d| d.connected).unwrap());
    }

    #[tokio::test(start_paused = true)]
    async fn a_device_without_jbd_characteristics_is_refused() {
        let (bus, t, _) = setup(vec![Dev { replies: None, ..battery_a() }]);
        let e = t.read(A, &[3]).await.unwrap_err();
        assert_eq!(e.code, BmsCode::Failed);
        assert!(e.message.contains("not a JBD battery"));
        assert!(bus.writes.lock().unwrap().is_empty());
        assert!(!bus.with(A, |d| d.connected).unwrap());
    }

    #[tokio::test(start_paused = true)]
    async fn ignores_a_late_answer_to_an_earlier_request() {
        let mut r = HashMap::new();
        r.insert(3u8, A_CELLS.chunks.iter().chain(A_BASIC.chunks.iter()).map(|c| c.to_string()).collect());
        let (_, t, _) = setup(vec![Dev { replies: Some(r), ..battery_a() }]);
        assert_eq!(t.read(A, &[3]).await.unwrap()[&3], frame_of(&A_BASIC));
    }

    #[tokio::test(start_paused = true)]
    async fn refuses_bad_input_before_touching_the_bus() {
        let (bus, t, opens) = setup(vec![battery_a()]);
        assert_eq!(t.read("not-an-address", &[3]).await.unwrap_err().code, BmsCode::Invalid);
        assert_eq!(t.read(&format!("{A}/../x"), &[3]).await.unwrap_err().code, BmsCode::Invalid);
        for regs in [&[][..], &[0xe1], &[3, 0x5a], &[3, 4, 5, 3]] {
            assert_eq!(t.read(A, regs).await.unwrap_err().code, BmsCode::Invalid);
        }
        assert_eq!(opens.load(Ordering::SeqCst), 0);
        assert!(bus.calls.lock().unwrap().is_empty());
    }

    #[tokio::test(start_paused = true)]
    async fn two_reads_never_overlap() {
        let (bus, t, _) = setup(vec![battery_a(), battery_b()]);
        let (a, b) = tokio::join!(t.read(A, &[3, 4]), t.read(B, &[3, 4]));
        assert_eq!(a.unwrap()[&3], frame_of(&A_BASIC));
        assert_eq!(b.unwrap()[&4], frame_of(&B_CELLS));
        let order: Vec<String> = bus.calls.lock().unwrap().iter().filter(|c| c.starts_with("Connect ") || c.starts_with("Disconnect ")).cloned().collect();
        assert_eq!(order, [format!("Connect {A}"), format!("Disconnect {A}"), format!("Connect {B}"), format!("Disconnect {B}")]);
    }

    #[tokio::test(start_paused = true)]
    async fn scan_lists_advertising_jbd_batteries_strongest_first() {
        let (bus, t, _) = setup(vec![
            battery_b(),
            battery_a(),
            Dev { address: "AA:BB:CC:DD:EE:03".into(), name: Some("Headphones".into()), uuids: Some(vec!["0000110b-0000-1000-8000-00805f9b34fb".into()]), rssi: Some(-40), ..Default::default() },
            Dev { address: "AA:BB:CC:DD:EE:04".into(), name: Some("DP04S014L4S100A".into()), ..Default::default() },
        ]);
        assert_eq!(
            t.scan(Some(4)).await.unwrap(),
            vec![
                NearbyBms { address: A.into(), name: Some("DP04S014L4S100A".into()), rssi: Some(-55) },
                NearbyBms { address: B.into(), name: Some("DP04S014L4S100A".into()), rssi: Some(-62) },
            ]
        );
        assert!(!bus.discovering.load(Ordering::SeqCst));
        assert!(!bus.members().contains(&"Connect".to_string()));
    }

    #[tokio::test(start_paused = true)]
    async fn drops_leftover_battery_links_and_nothing_else() {
        let (bus, t, _) = setup(vec![
            Dev { connected: true, ..battery_a() },
            battery_b(),
            Dev { address: "AA:BB:CC:DD:EE:03".into(), uuids: Some(vec!["00001812-0000-1000-8000-00805f9b34fb".into()]), connected: true, ..Default::default() },
        ]);
        assert_eq!(t.drop_leftover_links().await.unwrap(), vec![A.to_string()]);
        let disc: Vec<String> = bus.calls.lock().unwrap().iter().filter(|c| c.starts_with("Disconnect")).cloned().collect();
        assert_eq!(disc, [format!("Disconnect {A}")]);
        assert!(bus.with("AA:BB:CC:DD:EE:03", |d| d.connected).unwrap());
    }

    #[tokio::test(start_paused = true)]
    async fn health_ready_off_missing_or_no_bus() {
        let (_, t, _) = setup(vec![]);
        assert_eq!(t.health().await, BmsHealth { ok: true, adapter: Some("00:11:22:33:44:55".into()), reason: None });
        let (bus, t, _) = setup(vec![]);
        *bus.adapter.lock().unwrap() = Some(false);
        assert_eq!(t.health().await.reason.as_deref(), Some("Bluetooth is turned off on this server."));
        let (bus, t, _) = setup(vec![]);
        *bus.adapter.lock().unwrap() = None;
        assert_eq!(t.health().await.reason.as_deref(), Some("This server has no Bluetooth adapter."));
        let refused = BleBmsTransport::new(Arc::new(|| Box::pin(async { Err(anyhow::anyhow!("The system bus refused this process: AccessDenied")) })), opts());
        assert!(refused.health().await.reason.unwrap().starts_with("Bluetooth is not available on this server: The system bus refused"));
        assert_eq!(refused.read(A, &[3]).await.unwrap_err().code, BmsCode::Unavailable);
    }

    #[tokio::test(start_paused = true)]
    async fn activity_says_when_a_battery_was_last_looked_for_and_heard() {
        let (bus, t, _) = setup(vec![]);
        let a = t.activity().unwrap();
        assert_eq!((a.tried_at, a.heard_at), (None, None));
        assert_eq!(t.read(A, &[3]).await.unwrap_err().code, BmsCode::NotFound);
        let a = t.activity().unwrap();
        assert!(a.tried_at.is_some());
        assert_eq!(a.heard_at, None); // looked, heard nothing
        bus.devices.lock().unwrap().push(battery_a());
        t.read(A, &[3]).await.unwrap();
        assert!(t.activity().unwrap().heard_at.is_some());
    }

    #[tokio::test(start_paused = true)]
    async fn opens_the_bus_once_and_again_after_it_was_lost() {
        let buses: Arc<Mutex<Vec<Arc<FakeBus>>>> = Arc::new(Mutex::new(vec![]));
        let b2 = buses.clone();
        let opener: Opener = Arc::new(move || {
            let bus = FakeBus::new(vec![battery_a()]);
            b2.lock().unwrap().push(bus.clone());
            let bus: Arc<dyn BleBackend> = bus;
            Box::pin(async move { Ok(bus) })
        });
        let t = BleBmsTransport::new(opener, opts());
        t.read(A, &[3]).await.unwrap();
        t.read(A, &[3]).await.unwrap();
        assert_eq!(buses.lock().unwrap().len(), 1);
        buses.lock().unwrap()[0].closed.store(true, Ordering::SeqCst);
        assert_eq!(t.read(A, &[3]).await.unwrap()[&3], frame_of(&A_BASIC));
        assert_eq!(buses.lock().unwrap().len(), 2);
        assert_eq!(*buses.lock().unwrap()[1].writes.lock().unwrap(), [A_BASIC.request]);
    }
}

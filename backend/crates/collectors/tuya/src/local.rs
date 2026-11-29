//! Tuya LAN client. Each poll or command opens one TCP connection (through a
//! TCP bridge when `port` is set), negotiates the 3.4 session key when needed,
//! asks for a DP refresh and a DP query, and closes. DPs the device pushes
//! are cached and merged into every status, so sensors that only report on
//! refresh (water testers) keep flowing.

use std::collections::{BTreeMap, HashMap};
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::Mutex;
use std::time::Duration;

use futures_util::future::BoxFuture;
use serde_json::{json, Map, Value};
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpStream;
use tokio::time::Instant;

use crate::protocol::{self, cmd, Frame, Version};
use crate::{DpStatus, TuyaClient};

pub const DEFAULT_PORT: u16 = 6668;
/// Per-request timeout so a silent device cannot stall the poll loop.
const REQUEST_TIMEOUT: Duration = Duration::from_secs(8);
/// How long a DP refresh may wait for the device's push.
const REFRESH_TIMEOUT: Duration = Duration::from_secs(5);
/// Upper bound on TCP connect + the 3.4 session-key handshake.
const CONNECT_TIMEOUT: Duration = Duration::from_secs(10);
/// How long a SET waits for the device's status echo.
const SET_ECHO_TIMEOUT: Duration = Duration::from_secs(5);

/// The DPs a refresh asks for (tuyapi's default).
const REFRESH_DPS: [u32; 6] = [4, 5, 6, 18, 19, 20];

#[derive(Debug, Clone, Default)]
pub struct LocalOptions {
    pub device_id: String,
    pub local_key: String,
    pub ip: String,
    /// TCP port (default 6668); set when reached through a TCP forwarder/bridge.
    pub port: Option<u16>,
    pub protocol_version: Option<String>,
    pub dp_mapping: Option<BTreeMap<String, String>>,
    pub device_type: Option<String>,
    pub device_name: Option<String>,
}

fn default_dp_map() -> BTreeMap<String, String> {
    [("1", "switch_1"), ("18", "cur_current"), ("19", "cur_power"), ("20", "cur_voltage")]
        .iter()
        .map(|(a, b)| (a.to_string(), b.to_string()))
        .collect()
}

fn contains_any(s: &str, words: &[&str]) -> bool {
    words.iter().any(|w| s.contains(w))
}

fn n_in_1(name: &str) -> bool {
    // /5.?in.?1|7.?in.?1|8.?in.?1/
    let b = name.as_bytes();
    for (i, c) in b.iter().enumerate() {
        if matches!(c, b'5' | b'7' | b'8') {
            let rest = &name[i + 1..];
            for skip in 0..=1 {
                let r = rest.get(skip..).unwrap_or("");
                if let Some(r2) = r.strip_prefix("in") {
                    for skip2 in 0..=1 {
                        if r2.get(skip2..).map_or(false, |x| x.starts_with('1')) {
                            return true;
                        }
                    }
                }
            }
        }
    }
    false
}

/// Default DP → code map by device type + name: water testers get the
/// water-quality DPs on top of the switch/plug defaults.
pub fn pick_default_dp_map(device_type: Option<&str>, device_name: Option<&str>) -> BTreeMap<String, String> {
    let t = device_type.unwrap_or("").to_lowercase();
    let n = device_name.unwrap_or("").to_lowercase();
    let water = if t == "tuya_sensor" {
        contains_any(&n, &["water", "tester", "quality", "ph", "salinity", "tds"])
    } else {
        contains_any(&n, &["water", "tester", "quality"]) || n_in_1(&n)
    };
    let mut m = default_dp_map();
    if water {
        for base in [1u32, 101] {
            for (i, code) in ["ph_current", "temp_current", "tds_current", "ec_current", "salinity_current", "orp_current", "pro_current"].iter().enumerate() {
                m.insert((base + i as u32).to_string(), code.to_string());
            }
        }
    }
    m
}

/// The `dps` object of a decoded payload: `{dps}` or (3.4) `{data: {dps}}`.
pub fn extract_dps(v: &Value) -> Option<Map<String, Value>> {
    if let Some(d) = v.get("dps").and_then(Value::as_object) {
        return Some(d.clone());
    }
    v.get("data").and_then(|d| d.get("dps")).and_then(Value::as_object).cloned()
}

struct Conn {
    stream: TcpStream,
    key: [u8; 16],
    buf: Vec<u8>,
}

#[derive(Debug)]
struct RequestTimeout(String);
impl std::fmt::Display for RequestTimeout {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}
impl std::error::Error for RequestTimeout {}

pub struct TuyaLocalClient {
    opts: LocalOptions,
    version: Version,
    local_key: [u8; 16],
    dp_map: BTreeMap<String, String>,
    reverse: HashMap<String, String>,
    latest: Mutex<Map<String, Value>>,
    lock: tokio::sync::Mutex<()>,
    seq: AtomicU32,
}

impl TuyaLocalClient {
    pub fn new(opts: LocalOptions) -> anyhow::Result<Self> {
        let version = Version::parse(opts.protocol_version.as_deref())?;
        let local_key = protocol::key16(&opts.local_key)?;
        let dp_map = opts.dp_mapping.clone().unwrap_or_else(|| pick_default_dp_map(opts.device_type.as_deref(), opts.device_name.as_deref()));
        let reverse = dp_map.iter().map(|(k, v)| (v.clone(), k.clone())).collect();
        Ok(TuyaLocalClient { opts, version, local_key, dp_map, reverse, latest: Mutex::new(Map::new()), lock: tokio::sync::Mutex::new(()), seq: AtomicU32::new(1) })
    }

    pub fn options(&self) -> &LocalOptions {
        &self.opts
    }

    pub fn port(&self) -> u16 {
        self.opts.port.unwrap_or(DEFAULT_PORT)
    }

    fn next_seq(&self) -> u32 {
        self.seq.fetch_add(1, Ordering::Relaxed)
    }

    async fn write(&self, c: &mut Conn, command: u32, payload: &[u8]) -> anyhow::Result<()> {
        let f = protocol::encode(self.version, &c.key, self.next_seq(), command, payload);
        c.stream.write_all(&f).await?;
        Ok(())
    }

    /// Next frame before `deadline`. EOF and socket errors are hard errors;
    /// the deadline is a [`RequestTimeout`].
    async fn read_frame(&self, c: &mut Conn, deadline: Instant, what: &str) -> anyhow::Result<Frame> {
        let mut chunk = [0u8; 4096];
        loop {
            if let Some((f, used)) = protocol::decode_frame(&c.buf, self.version)? {
                c.buf.drain(..used);
                return Ok(f);
            }
            let n = match tokio::time::timeout_at(deadline, c.stream.read(&mut chunk)).await {
                Err(_) => return Err(RequestTimeout(format!("Tuya request timed out ({what})")).into()),
                Ok(r) => r?,
            };
            if n == 0 {
                anyhow::bail!("Tuya device {} closed the connection", self.opts.device_id);
            }
            c.buf.extend_from_slice(&chunk[..n]);
        }
    }

    fn decode_json(&self, c: &Conn, f: &Frame) -> Option<Value> {
        let text = protocol::decrypt_payload(self.version, &c.key, &f.payload).ok()?;
        serde_json::from_str(&text).ok()
    }

    async fn open(&self) -> anyhow::Result<Conn> {
        let fut = async {
            let stream = TcpStream::connect((self.opts.ip.as_str(), self.port())).await?;
            stream.set_nodelay(true).ok();
            let mut c = Conn { stream, key: self.local_key, buf: vec![] };
            if self.version == Version::V34 {
                self.negotiate(&mut c).await?;
            }
            Ok::<Conn, anyhow::Error>(c)
        };
        match tokio::time::timeout(CONNECT_TIMEOUT, fut).await {
            Ok(r) => r,
            Err(_) => anyhow::bail!("Tuya local connection timeout"),
        }
    }

    /// 3.4: exchange nonces, check the device's HMAC, derive the session key.
    async fn negotiate(&self, c: &mut Conn) -> anyhow::Result<()> {
        let local_nonce: [u8; 16] = rand::random();
        self.write(c, cmd::SESS_KEY_NEG_START, &local_nonce).await?;
        let deadline = Instant::now() + CONNECT_TIMEOUT;
        let f = loop {
            let f = self.read_frame(c, deadline, "session key").await?;
            if f.command == cmd::SESS_KEY_NEG_RESP {
                break f;
            }
        };
        let plain = protocol::aes_ecb_decrypt(&self.local_key, &f.payload)?;
        if plain.len() < 48 {
            anyhow::bail!("Tuya session key answer too short");
        }
        let mut remote = [0u8; 16];
        remote.copy_from_slice(&plain[..16]);
        if plain[16..48] != protocol::hmac_sha256(&self.local_key, &local_nonce) {
            anyhow::bail!("Tuya session key answer has a bad HMAC (wrong local key?)");
        }
        let finish = protocol::hmac_sha256(&self.local_key, &remote);
        self.write(c, cmd::SESS_KEY_NEG_FINISH, &finish).await?;
        c.key = protocol::session_key(&self.local_key, &local_nonce, &remote);
        Ok(())
    }

    fn t() -> String {
        (nunsolar_core::now_ms() / 1000).to_string()
    }

    fn query_payload(&self) -> (u32, Vec<u8>) {
        let id = &self.opts.device_id;
        match self.version {
            Version::V34 => (cmd::DP_QUERY_NEW, b"{}".to_vec()),
            _ => (cmd::DP_QUERY, json!({"gwId": id, "devId": id, "t": Self::t(), "dps": {}, "uid": id}).to_string().into_bytes()),
        }
    }

    fn refresh_payload(&self) -> Vec<u8> {
        let id = &self.opts.device_id;
        match self.version {
            Version::V34 => json!({"dpId": REFRESH_DPS}).to_string().into_bytes(),
            _ => json!({"gwId": id, "devId": id, "t": Self::t(), "dpId": REFRESH_DPS, "uid": id}).to_string().into_bytes(),
        }
    }

    fn control_payload(&self, dp_id: &str, value: &Value) -> (u32, Vec<u8>) {
        let id = &self.opts.device_id;
        let mut dps = Map::new();
        dps.insert(dp_id.to_string(), value.clone());
        match self.version {
            Version::V34 => (cmd::CONTROL_NEW, json!({"protocol": 5, "t": nunsolar_core::now_ms() / 1000, "data": {"dps": dps}}).to_string().into_bytes()),
            _ => (cmd::CONTROL, json!({"gwId": id, "devId": id, "uid": id, "t": Self::t(), "dps": dps}).to_string().into_bytes()),
        }
    }

    /// Sends `command` and reads frames until one carries DPs (merged into the
    /// cache and returned) or `timeout` passes.
    async fn ask_dps(&self, c: &mut Conn, command: u32, payload: &[u8], timeout: Duration, what: &str) -> anyhow::Result<Map<String, Value>> {
        self.write(c, command, payload).await?;
        let deadline = Instant::now() + timeout;
        loop {
            let f = self.read_frame(c, deadline, what).await?;
            if let Some(dps) = self.decode_json(c, &f).as_ref().and_then(extract_dps) {
                if !dps.is_empty() {
                    self.latest.lock().unwrap().extend(dps.clone());
                    return Ok(dps);
                }
            }
        }
    }

    fn map_status(&self, dps: &Map<String, Value>) -> Vec<DpStatus> {
        dps.iter()
            .map(|(id, v)| DpStatus { code: self.dp_map.get(id).cloned().unwrap_or_else(|| format!("dp_{id}")), value: v.clone() })
            .collect()
    }

    pub async fn status(&self) -> anyhow::Result<Vec<DpStatus>> {
        let _g = self.lock.lock().await;
        let mut c = self.open().await?;
        let mut merged = self.latest.lock().unwrap().clone();
        let mut fetched = false;
        match self.ask_dps(&mut c, cmd::DP_REFRESH, &self.refresh_payload(), REFRESH_TIMEOUT, "refresh").await {
            Ok(d) => {
                merged.extend(d);
                fetched = true;
            }
            Err(e) if e.downcast_ref::<RequestTimeout>().is_some() => {}
            Err(e) => return Err(e),
        }
        let (qc, qp) = self.query_payload();
        match self.ask_dps(&mut c, qc, &qp, REQUEST_TIMEOUT, "query").await {
            Ok(d) => merged.extend(d),
            Err(e) => {
                let soft = e.downcast_ref::<RequestTimeout>().is_some();
                if !soft || (!fetched && merged.is_empty()) {
                    return Err(e);
                }
            }
        }
        let _ = c.stream.shutdown().await;
        Ok(self.map_status(&merged))
    }

    pub async fn set(&self, commands: &[DpStatus]) -> anyhow::Result<()> {
        let _g = self.lock.lock().await;
        let mut c = self.open().await?;
        for cmd in commands {
            let dp_id = self.reverse.get(&cmd.code).cloned().unwrap_or_else(|| cmd.code.trim_start_matches("dp_").to_string());
            let (cc, payload) = self.control_payload(&dp_id, &cmd.value);
            match self.ask_dps(&mut c, cc, &payload, SET_ECHO_TIMEOUT, "set").await {
                Ok(_) => {}
                Err(e) if e.downcast_ref::<RequestTimeout>().is_some() => {
                    // No status echo (a no-op SET, or through a bridge): the command may
                    // still have been delivered. Read back; success if the DP holds the value.
                    let err = anyhow::anyhow!("Timeout waiting for status response from device id: {}", self.opts.device_id);
                    let _ = self.ask_dps(&mut c, cmd::DP_REFRESH, &self.refresh_payload(), REQUEST_TIMEOUT, "readback").await;
                    let holds = self.latest.lock().unwrap().get(&dp_id) == Some(&cmd.value);
                    if !holds {
                        return Err(err);
                    }
                    tracing::info!(device = %self.opts.device_id, dp = %dp_id, "Tuya set: no status echo, but readback confirms the requested state");
                }
                Err(e) => return Err(e),
            }
        }
        let _ = c.stream.shutdown().await;
        Ok(())
    }
}

impl TuyaClient for TuyaLocalClient {
    fn get_device_status<'a>(&'a self, _device_id: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<DpStatus>>> {
        Box::pin(self.status())
    }
    fn set_device_state<'a>(&'a self, _device_id: &'a str, commands: &'a [DpStatus]) -> BoxFuture<'a, anyhow::Result<()>> {
        Box::pin(self.set(commands))
    }
}

/// A fake Tuya device speaking the LAN protocol (tests only).
#[cfg(test)]
pub(crate) mod fake {
    use super::*;
    use std::sync::Arc;
    use tokio::net::TcpListener;

    pub struct FakeDevice {
        pub version: Version,
        pub key: [u8; 16],
        pub dps: Mutex<Map<String, Value>>,
        /// Echo a STATUS after CONTROL.
        pub echo: bool,
        /// Answer DP_REFRESH with a STATUS push.
        pub answer_refresh: bool,
        pub connections: AtomicU32,
        pub controls: Mutex<Vec<Value>>,
    }

    impl FakeDevice {
        pub fn new(version: Version, key: &str, dps: Value) -> Arc<FakeDevice> {
            Arc::new(FakeDevice {
                version,
                key: protocol::key16(key).unwrap(),
                dps: Mutex::new(dps.as_object().cloned().unwrap_or_default()),
                echo: true,
                answer_refresh: true,
                connections: AtomicU32::new(0),
                controls: Mutex::new(vec![]),
            })
        }

        /// A device → client frame: retcode 0 + (header) + encrypted JSON.
        fn frame(&self, key: &[u8; 16], command: u32, plain: &[u8], header: bool) -> Vec<u8> {
            let body = match self.version {
                Version::V34 => {
                    let mut p = vec![];
                    if header {
                        p.extend_from_slice(b"3.4");
                        p.extend_from_slice(&[0u8; 12]);
                    }
                    p.extend_from_slice(plain);
                    protocol::aes_ecb_encrypt(key, &p, true)
                }
                _ => {
                    let enc = protocol::aes_ecb_encrypt(key, plain, true);
                    if header {
                        let mut p = b"3.3".to_vec();
                        p.extend_from_slice(&[0u8; 12]);
                        p.extend(enc);
                        p
                    } else {
                        enc
                    }
                }
            };
            let mut payload = 0u32.to_be_bytes().to_vec();
            payload.extend(body);
            let tail = if self.version == Version::V34 { 36 } else { 8 };
            let mut out = protocol::PREFIX.to_be_bytes().to_vec();
            out.extend(0u32.to_be_bytes());
            out.extend(command.to_be_bytes());
            out.extend(((payload.len() + tail) as u32).to_be_bytes());
            out.extend(payload);
            if self.version == Version::V34 {
                let m = protocol::hmac_sha256(key, &out);
                out.extend(m);
            } else {
                let c = protocol::crc32(&out);
                out.extend(c.to_be_bytes());
            }
            out.extend(protocol::SUFFIX.to_be_bytes());
            out
        }

        fn status_json(&self) -> Vec<u8> {
            let dps = self.dps.lock().unwrap().clone();
            match self.version {
                Version::V34 => json!({"protocol": 4, "t": 1, "data": {"dps": dps}}).to_string().into_bytes(),
                _ => json!({"devId": "x", "dps": dps, "t": 1}).to_string().into_bytes(),
            }
        }

        async fn serve_conn(self: Arc<Self>, mut s: TcpStream) -> anyhow::Result<()> {
            let mut key = self.key;
            let mut buf = vec![];
            let mut chunk = [0u8; 4096];
            let mut local_nonce = [0u8; 16];
            let remote_nonce = [7u8; 16];
            loop {
                let (f, used) = match protocol::decode_frame(&buf, self.version)? {
                    Some(x) => x,
                    None => {
                        let n = s.read(&mut chunk).await?;
                        if n == 0 {
                            return Ok(());
                        }
                        buf.extend_from_slice(&chunk[..n]);
                        continue;
                    }
                };
                buf.drain(..used);
                let plain = if f.payload.is_empty() {
                    vec![]
                } else if self.version == Version::V34 {
                    let p = protocol::aes_ecb_decrypt(&key, &f.payload)?;
                    if p.starts_with(b"3.4") { p[15..].to_vec() } else { p }
                } else {
                    let p = if f.payload.starts_with(b"3.3") { f.payload[15..].to_vec() } else { f.payload.clone() };
                    protocol::aes_ecb_decrypt(&key, &p)?
                };
                match f.command {
                    cmd::SESS_KEY_NEG_START => {
                        local_nonce.copy_from_slice(&plain[..16]);
                        let mut resp = remote_nonce.to_vec();
                        resp.extend(protocol::hmac_sha256(&self.key, &local_nonce));
                        s.write_all(&self.frame(&key, cmd::SESS_KEY_NEG_RESP, &resp, false)).await?;
                    }
                    cmd::SESS_KEY_NEG_FINISH => {
                        assert_eq!(plain, protocol::hmac_sha256(&self.key, &remote_nonce).to_vec());
                        key = protocol::session_key(&self.key, &local_nonce, &remote_nonce);
                    }
                    cmd::DP_QUERY | cmd::DP_QUERY_NEW => {
                        let j = self.status_json();
                        s.write_all(&self.frame(&key, f.command, &j, false)).await?;
                    }
                    cmd::DP_REFRESH => {
                        s.write_all(&self.frame(&key, cmd::DP_REFRESH, b"", false)[..]).await.ok();
                        if self.answer_refresh {
                            let j = self.status_json();
                            s.write_all(&self.frame(&key, cmd::STATUS, &j, true)).await?;
                        }
                    }
                    cmd::CONTROL | cmd::CONTROL_NEW => {
                        let v: Value = serde_json::from_slice(&plain)?;
                        self.controls.lock().unwrap().push(v.clone());
                        if let Some(d) = extract_dps(&v) {
                            self.dps.lock().unwrap().extend(d);
                        }
                        if self.echo {
                            let j = self.status_json();
                            s.write_all(&self.frame(&key, cmd::STATUS, &j, true)).await?;
                        }
                    }
                    _ => {}
                }
            }
        }

        pub async fn listen(self: Arc<Self>) -> u16 {
            let l = TcpListener::bind("127.0.0.1:0").await.unwrap();
            let port = l.local_addr().unwrap().port();
            tokio::spawn(async move {
                while let Ok((s, _)) = l.accept().await {
                    self.connections.fetch_add(1, Ordering::SeqCst);
                    let me = self.clone();
                    tokio::spawn(async move {
                        let _ = me.serve_conn(s).await;
                    });
                }
            });
            port
        }
    }
}

#[cfg(test)]
mod tests {
    use super::fake::FakeDevice;
    use super::*;
    use std::sync::Arc;

    const KEY: &str = "0123456789abcdef";

    fn client(port: u16, version: &str, map: Option<&[(&str, &str)]>) -> TuyaLocalClient {
        TuyaLocalClient::new(LocalOptions {
            device_id: "eb71234d".into(),
            local_key: KEY.into(),
            ip: "127.0.0.1".into(),
            port: Some(port),
            protocol_version: Some(version.into()),
            dp_mapping: map.map(|m| m.iter().map(|(a, b)| (a.to_string(), b.to_string())).collect()),
            ..Default::default()
        })
        .unwrap()
    }

    #[tokio::test]
    async fn reads_and_switches_a_v33_plug() {
        let dev = FakeDevice::new(Version::V33, KEY, json!({"1": true, "19": 1234, "20": 2201}));
        let port = dev.clone().listen().await;
        let c = client(port, "3.3", None);
        let st = c.status().await.unwrap();
        assert!(st.contains(&DpStatus::new("switch_1", json!(true))));
        assert!(st.contains(&DpStatus::new("cur_power", json!(1234))));
        c.set(&[DpStatus::new("switch_1", json!(false))]).await.unwrap();
        assert_eq!(dev.dps.lock().unwrap()["1"], json!(false));
        assert_eq!(dev.controls.lock().unwrap()[0]["dps"], json!({"1": false}));
    }

    #[tokio::test]
    async fn negotiates_a_v34_session_and_uses_control_new() {
        let dev = FakeDevice::new(Version::V34, KEY, json!({"1": false, "105": 7}));
        let port = dev.clone().listen().await;
        let c = client(port, "3.4", None);
        let st = c.status().await.unwrap();
        assert!(st.contains(&DpStatus::new("switch_1", json!(false))));
        assert!(st.contains(&DpStatus::new("dp_105", json!(7))));
        c.set(&[DpStatus::new("switch_1", json!(true))]).await.unwrap();
        let ctl = dev.controls.lock().unwrap()[0].clone();
        assert_eq!((ctl["protocol"].clone(), ctl["data"]["dps"].clone()), (json!(5), json!({"1": true})));
    }

    #[tokio::test]
    async fn connects_to_the_configured_bridge_port_directly() {
        let dev = FakeDevice::new(Version::V34, KEY, json!({"1": true}));
        let port = dev.clone().listen().await;
        let c = client(port, "3.4", None);
        assert_eq!(c.port(), port);
        c.status().await.unwrap();
        assert_eq!(dev.connections.load(Ordering::SeqCst), 1);
        let plain = TuyaLocalClient::new(LocalOptions { device_id: "eb04fa71".into(), local_key: KEY.into(), ip: "192.168.86.46".into(), ..Default::default() }).unwrap();
        assert_eq!(plain.port(), 6668);
    }

    // The 2026-11-11 "Car charger" outage: the bridge accepts, then closes
    // because the device behind it moved. Polls must fail, not hang.
    #[tokio::test]
    async fn rejects_instead_of_hanging_through_a_dead_bridge() {
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        tokio::spawn(async move {
            while let Ok((s, _)) = l.accept().await {
                tokio::spawn(async move {
                    tokio::time::sleep(Duration::from_millis(50)).await;
                    drop(s);
                });
            }
        });
        let c = client(port, "3.4", None);
        for _ in 0..2 {
            let started = std::time::Instant::now();
            assert!(c.status().await.is_err());
            assert!(started.elapsed() < Duration::from_secs(15));
        }
    }

    fn switch_map() -> Option<&'static [(&'static str, &'static str)]> {
        Some(&[("1", "switch_1")])
    }

    #[tokio::test]
    async fn set_without_echo_succeeds_when_readback_confirms() {
        let mut d = FakeDevice::new(Version::V34, KEY, json!({"1": true}));
        Arc::get_mut(&mut d).unwrap().echo = false;
        let port = d.clone().listen().await;
        let c = client(port, "3.4", switch_map());
        c.set(&[DpStatus::new("switch_1", json!(false))]).await.unwrap();
    }

    #[tokio::test]
    async fn set_without_echo_fails_when_readback_differs() {
        let mut d = FakeDevice::new(Version::V34, KEY, json!({"1": true}));
        {
            let m = Arc::get_mut(&mut d).unwrap();
            m.echo = false;
            m.answer_refresh = false;
        }
        // Device ignores the SET (no echo, no refresh answer) and holds `true`.
        let port = d.clone().listen().await;
        let c = client(port, "3.4", switch_map());
        c.latest.lock().unwrap().insert("1".into(), json!(true));
        let e = c.set(&[DpStatus::new("switch_1", json!(false))]).await.unwrap_err();
        assert!(e.to_string().contains("Timeout"), "{e}");
    }

    #[tokio::test]
    async fn non_timeout_set_errors_are_rethrown() {
        let c = client(1, "3.3", switch_map());
        assert!(c.set(&[DpStatus::new("switch_1", json!(true))]).await.is_err());
    }

    #[test]
    fn default_maps_pick_water_dps_by_name() {
        assert_eq!(pick_default_dp_map(Some("tuya_sensor"), Some("pH tester"))["102"], "temp_current");
        assert_eq!(pick_default_dp_map(Some("tuya_switch"), Some("Tank 5-in-1"))["1"], "ph_current");
        assert_eq!(pick_default_dp_map(Some("tuya_plug"), Some("Starlink"))["1"], "switch_1");
        assert!(!pick_default_dp_map(Some("tuya_plug"), Some("Starlink")).contains_key("101"));
    }
}

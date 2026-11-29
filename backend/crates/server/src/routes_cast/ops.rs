//! What NunSolar does with a Cast device (Chromecast, Nest Hub, Cast-enabled TV):
//! read what is on it, put a web page on it, take the page off again.
//!
//! A Cast device only runs registered receiver apps. DashCast is a public one whose whole job
//! is "open this address", so the TV page needs no registration with Google. Contract (read
//! from its receiver page): namespace NS_DASHCAST, message { url, force, reload, reload_time };
//! `force` makes it navigate to the address instead of framing it. The receiver page is HTTPS
//! and NunSolar is plain HTTP on the LAN, so a frame would be blocked as mixed content —
//! `force` is required.

use std::future::Future;
use std::net::Ipv4Addr;
use std::sync::OnceLock;
use std::time::{Duration, Instant};

use futures_util::StreamExt;
use serde::Serialize;
use serde_json::{json, Value};
use tokio::sync::broadcast::error::TryRecvError;

use super::castv2::{CastConnection, CAST_PORT, NS_RECEIVER, PLATFORM_RECEIVER};
use super::CastError;

pub const DASHCAST_APP_ID: &str = "84912283";
pub const NS_DASHCAST: &str = "urn:x-cast:com.madmod.dashcast";

#[derive(Debug, Clone)]
pub struct CastTarget {
    pub host: String,
    pub port: u16,
    /// Tests only: plain TCP instead of TLS.
    pub plain: bool,
}

impl CastTarget {
    pub fn new(host: &str) -> Self {
        CastTarget { host: host.to_string(), port: CAST_PORT, plain: false }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct CastApp {
    pub app_id: String,
    pub display_name: String,
    pub session_id: String,
    pub transport_id: String,
    pub is_idle_screen: bool,
    pub namespaces: Vec<String>,
}

/// idle = nothing (or the ambient screen); showing = our dashboard app; busy = somebody is using the TV.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct CastStatus {
    pub state: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub app: Option<String>,
}

impl CastStatus {
    pub fn idle() -> Self {
        CastStatus { state: "idle", app: None }
    }
    pub fn showing() -> Self {
        CastStatus { state: "showing", app: None }
    }
    pub fn busy(app: &str) -> Self {
        CastStatus { state: "busy", app: Some(app.to_string()) }
    }
}

fn str_of(v: &Value) -> Option<String> {
    match v {
        Value::Null => None,
        Value::String(s) => Some(s.clone()),
        other => Some(other.to_string()),
    }
}

pub fn first_app(status: &Value) -> Option<CastApp> {
    let a = status.get("status")?.get("applications")?.get(0)?;
    let app_id = a.get("appId")?.as_str()?.to_string();
    let display_name = a.get("displayName").and_then(Value::as_str).filter(|s| !s.is_empty()).map(str::to_string).unwrap_or_else(|| app_id.clone());
    let session = a.get("sessionId").and_then(str_of);
    Some(CastApp {
        display_name,
        session_id: session.clone().unwrap_or_default(),
        transport_id: a.get("transportId").and_then(str_of).or(session).unwrap_or_default(),
        is_idle_screen: a.get("isIdleScreen") == Some(&Value::Bool(true)),
        namespaces: a
            .get("namespaces")
            .and_then(Value::as_array)
            .map(|l| l.iter().map(|n| n.get("name").and_then(str_of).unwrap_or_default()).collect())
            .unwrap_or_default(),
        app_id,
    })
}

pub fn status_of(app: Option<&CastApp>) -> CastStatus {
    match app {
        None => CastStatus::idle(),
        Some(a) if a.is_idle_screen => CastStatus::idle(),
        Some(a) if a.app_id == DASHCAST_APP_ID => CastStatus::showing(),
        Some(a) => CastStatus::busy(&a.display_name),
    }
}

async fn open(t: &CastTarget, timeout_ms: u64) -> Result<CastConnection, CastError> {
    CastConnection::connect(&t.host, t.port, timeout_ms, !t.plain).await.map_err(CastError::Net)
}

const REQUEST_MS: u64 = 5000;

/// What the device is running right now. Errors when it cannot be reached.
pub async fn cast_status(target: &CastTarget, timeout_ms: u64) -> Result<CastStatus, CastError> {
    let conn = open(target, timeout_ms).await?;
    let res = conn.request(json!({"type": "GET_STATUS"}), timeout_ms).await;
    conn.close().await;
    Ok(status_of(first_app(&res.map_err(CastError::Net)?).as_ref()))
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ShowOptions {
    /// Take the TV over even when another app is on it.
    pub replace: bool,
    /// How long the TV may take to start the dashboard app.
    pub launch_timeout_ms: u64,
    /// Once the app is listed but has not announced its message channel, send anyway after this long.
    pub settle_ms: u64,
    pub poll_ms: u64,
    /// Stay connected this long after sending the address, so the device delivers it before we hang up.
    pub linger_ms: u64,
}

impl Default for ShowOptions {
    fn default() -> Self {
        ShowOptions { replace: false, launch_timeout_ms: 25_000, settle_ms: 6000, poll_ms: 800, linger_ms: 500 }
    }
}

/// Puts `url` on the TV. Starting an app wakes the TV and switches its input (HDMI-CEC), the
/// same as casting from a phone.
pub async fn show_url(target: &CastTarget, url: &str, opts: ShowOptions) -> Result<(), CastError> {
    let conn = open(target, 4000).await?;
    let res = show_on(&conn, url, opts).await;
    conn.close().await;
    res
}

async fn show_on(conn: &CastConnection, url: &str, opts: ShowOptions) -> Result<(), CastError> {
    let net = CastError::Net;
    let current = first_app(&conn.request(json!({"type": "GET_STATUS"}), REQUEST_MS).await.map_err(net)?);
    if let Some(c) = current.as_ref().filter(|c| !c.is_idle_screen) {
        if c.app_id != DASHCAST_APP_ID && !opts.replace {
            return Err(CastError::Busy(c.display_name.clone()));
        }
        // A dashboard already on screen has navigated away from the receiver page, so that session
        // can no longer take a new address: start a fresh one.
        if c.app_id == DASHCAST_APP_ID {
            conn.request(json!({"type": "STOP", "sessionId": c.session_id}), REQUEST_MS).await.map_err(net)?;
        }
    }

    let mut events = conn.subscribe();
    conn.send(NS_RECEIVER, &json!({"type": "LAUNCH", "appId": DASHCAST_APP_ID, "requestId": 0}), PLATFORM_RECEIVER).map_err(net)?;

    let started = Instant::now();
    let deadline = started + Duration::from_millis(opts.launch_timeout_ms);
    let mut listed_since: Option<Instant> = None;
    let app = loop {
        // A LAUNCH_ERROR may arrive at any point while we wait.
        loop {
            match events.try_recv() {
                Ok(m) if m.payload.get("type").and_then(Value::as_str) == Some("LAUNCH_ERROR") => {
                    let reason = m.payload.get("reason").and_then(str_of).unwrap_or_else(|| "unknown reason".into());
                    return Err(CastError::Net(format!("the TV refused to open the dashboard app ({reason})")));
                }
                Ok(_) | Err(TryRecvError::Lagged(_)) => continue,
                Err(_) => break,
            }
        }
        if Instant::now() > deadline {
            return Err(CastError::Net("the TV did not open the dashboard app in time".into()));
        }
        let now = first_app(&conn.request(json!({"type": "GET_STATUS"}), REQUEST_MS).await.map_err(net)?);
        if let Some(now) = now.filter(|a| a.app_id == DASHCAST_APP_ID && !a.transport_id.is_empty()) {
            let since = *listed_since.get_or_insert_with(Instant::now);
            // Ready once the app has registered its channel; some firmwares never list it, so do not wait forever.
            if now.namespaces.iter().any(|n| n == NS_DASHCAST) || since.elapsed() >= Duration::from_millis(opts.settle_ms) {
                break now;
            }
        }
        tokio::time::sleep(Duration::from_millis(opts.poll_ms)).await;
    };

    conn.connect_to(&app.transport_id).map_err(net)?;
    conn.send(NS_DASHCAST, &json!({"url": url, "force": true, "reload": false, "reload_time": 0}), &app.transport_id).map_err(net)?;
    tokio::time::sleep(Duration::from_millis(opts.linger_ms)).await;
    Ok(())
}

/// Takes the dashboard off the TV. Returns false when there was nothing to stop.
pub async fn stop_showing(target: &CastTarget, force: bool) -> Result<bool, CastError> {
    let conn = open(target, 4000).await?;
    let res = async {
        let current = first_app(&conn.request(json!({"type": "GET_STATUS"}), REQUEST_MS).await.map_err(CastError::Net)?);
        let Some(c) = current.filter(|c| !c.is_idle_screen) else { return Ok(false) };
        if c.app_id != DASHCAST_APP_ID && !force {
            return Err(CastError::Busy(c.display_name));
        }
        conn.request(json!({"type": "STOP", "sessionId": c.session_id}), REQUEST_MS).await.map_err(CastError::Net)?;
        Ok(true)
    }
    .await;
    conn.close().await;
    res
}

/* ───────────────────────────── finding devices ───────────────────────────── */

#[derive(Debug, Clone, PartialEq)]
pub struct FoundCast {
    /// Stable across address changes (the device's UPnP id).
    pub id: String,
    pub name: String,
    pub host: String,
    pub model: String,
    /// False for speakers: nothing to show a page on.
    pub has_display: bool,
}

fn http() -> &'static reqwest::Client {
    static C: OnceLock<reqwest::Client> = OnceLock::new();
    // Cast devices serve their setup API with a self-signed certificate.
    C.get_or_init(|| reqwest::Client::builder().danger_accept_invalid_certs(true).build().expect("http client"))
}

async fn get_json(url: &str, timeout_ms: u64) -> Result<Value, String> {
    let fetch = async {
        let mut res = http().get(url).send().await.map_err(|e| e.to_string())?;
        if res.status().as_u16() != 200 {
            return Err(format!("HTTP {}", res.status().as_u16()));
        }
        let mut body = Vec::new();
        while let Some(chunk) = res.chunk().await.map_err(|e| e.to_string())? {
            body.extend_from_slice(&chunk);
            if body.len() > 256_000 {
                return Err("reply too large".into());
            }
        }
        serde_json::from_slice(&body).map_err(|e| e.to_string())
    };
    tokio::time::timeout(Duration::from_millis(timeout_ms), fetch).await.map_err(|_| "timeout".to_string())?
}

/// Asks one address whether it is a Cast device (its local setup API). None when it is not one.
/// A port of 0 skips that endpoint.
pub async fn probe_cast_device(host: &str, timeout_ms: u64, secure_port: u16, plain_port: u16) -> Option<FoundCast> {
    let mut info: Option<Value> = None;
    // `info?.name` truthy, as the original reads it.
    let has_name = |i: &Option<Value>| match i.as_ref().and_then(|v| v.get("name")) {
        None | Some(Value::Null) | Some(Value::Bool(false)) => false,
        Some(Value::String(s)) => !s.is_empty(),
        Some(Value::Number(n)) => n.as_f64() != Some(0.0),
        Some(_) => true,
    };
    // The HTTPS endpoint tells model and whether there is a screen; older firmware only has the plain one.
    if secure_port != 0 {
        info = get_json(&format!("https://{host}:{secure_port}/setup/eureka_info?params=name,device_info"), timeout_ms).await.ok();
    }
    if !has_name(&info) && plain_port != 0 {
        info = get_json(&format!("http://{host}:{plain_port}/setup/eureka_info"), timeout_ms).await.ok();
    }
    let info = info?;
    let name = info.get("name")?.as_str().filter(|s| !s.is_empty())?.to_string();
    let di = info.get("device_info").cloned().unwrap_or(Value::Null);
    let pick = |k: &str| di.get(k).and_then(str_of).or_else(|| info.get(k).and_then(str_of));
    let udn = di
        .get("ssdp_udn")
        .and_then(str_of)
        .or_else(|| info.get("ssdp_udn").and_then(str_of))
        .or_else(|| pick("mac_address"))
        .unwrap_or_else(|| host.to_string());
    Some(FoundCast {
        id: udn.chars().filter(|c| c.is_ascii_alphanumeric()).collect::<String>().to_lowercase(),
        name,
        host: host.to_string(),
        model: di.get("model_name").and_then(Value::as_str).unwrap_or("").to_string(),
        has_display: di.get("capabilities").and_then(|c| c.get("display_supported")) != Some(&Value::Bool(false)),
    })
}

pub fn is_ipv4(s: &str) -> bool {
    s.parse::<Ipv4Addr>().is_ok()
}

/// `192.168.86` / `192.168.86.0/24` / `192.168.86.x` → `192.168.86`; None when it is not a private /24.
pub fn subnet_prefix(input: &str) -> Option<String> {
    let mut s = input.trim();
    if let Some(rest) = s.strip_suffix("/24") {
        s = rest;
    }
    let parts: Vec<&str> = s.split('.').collect();
    if parts.len() != 3 && parts.len() != 4 {
        return None;
    }
    let octet = |p: &str| -> Option<u32> {
        if p.is_empty() || p.len() > 3 || !p.bytes().all(|b| b.is_ascii_digit()) {
            return None;
        }
        p.parse().ok()
    };
    let (a, b, c) = (octet(parts[0])?, octet(parts[1])?, octet(parts[2])?);
    if parts.len() == 4 {
        let last = parts[3];
        if !(last.eq_ignore_ascii_case("x") || last == "*" || octet(last).is_some()) {
            return None;
        }
    }
    if a > 255 || b > 255 || c > 255 {
        return None;
    }
    let private = a == 10 || (a == 192 && b == 168) || (a == 172 && (16..=31).contains(&b));
    private.then(|| format!("{a}.{b}.{c}"))
}

/// True when something accepts connections on the Cast control port — a cheap first question to ask 254 addresses.
pub async fn cast_port_open(host: &str, timeout_ms: u64, port: u16) -> bool {
    matches!(tokio::time::timeout(Duration::from_millis(timeout_ms), tokio::net::TcpStream::connect((host, port))).await, Ok(Ok(_)))
}

/// Looks for Cast devices on a /24: every address is asked whether its Cast port is open, and the ones
/// that answer are asked who they are. mDNS does not cross routers; this does (in production the TVs
/// sit behind a routed subnet).
pub async fn scan_subnet_with<P, PF, Q, QF>(prefix: &str, concurrency: usize, port_open: P, probe: Q) -> Vec<FoundCast>
where
    P: Fn(String) -> PF,
    PF: Future<Output = bool>,
    Q: Fn(String) -> QF,
    QF: Future<Output = Option<FoundCast>>,
{
    let hosts: Vec<String> = (1..=254).map(|i| format!("{prefix}.{i}")).collect();
    let port_open = &port_open;
    let probe = &probe;
    let mut found: Vec<FoundCast> = futures_util::stream::iter(hosts)
        .map(|host| async move {
            if !port_open(host.clone()).await {
                return None;
            }
            probe(host).await
        })
        .buffer_unordered(concurrency.max(1))
        .filter_map(|x| async move { x })
        .collect()
        .await;
    found.sort_by(|a, b| locale_cmp(&a.name, &b.name));
    found
}

pub async fn scan_subnet(prefix: &str) -> Vec<FoundCast> {
    scan_subnet_with(prefix, 64, |h| async move { cast_port_open(&h, 700, CAST_PORT).await }, |h| async move {
        probe_cast_device(&h, 2500, 8443, 8008).await
    })
    .await
}

/// Close to `localeCompare` for names: case-insensitive first, then exact.
pub fn locale_cmp(a: &str, b: &str) -> std::cmp::Ordering {
    a.to_lowercase().cmp(&b.to_lowercase()).then_with(|| a.cmp(b))
}

#[cfg(test)]
pub(crate) mod tests {
    use super::super::castv2::{decode_message, encode_frame, CastMessage, FrameReader, NS_CONNECTION, NS_HEARTBEAT};
    use super::*;
    use std::sync::{Arc, Mutex};
    use tokio::io::{AsyncReadExt, AsyncWriteExt};

    #[derive(Clone, Debug)]
    pub struct Logged {
        pub ns: String,
        pub dest: String,
        pub payload: Value,
    }

    /// A Cast device, as far as a sender can tell (plain TCP).
    #[derive(Default)]
    pub struct FakeState {
        pub app: Option<Value>,
        pub log: Vec<Logged>,
        pub launch_delay_ms: u64,
        /// None = the app never registers its channel.
        pub namespace_delay_ms: Option<u64>,
        pub launch_error: Option<String>,
        session: u32,
    }

    pub struct FakeReceiver {
        pub state: Arc<Mutex<FakeState>>,
        pub port: u16,
        task: tokio::task::JoinHandle<()>,
    }

    impl Drop for FakeReceiver {
        fn drop(&mut self) {
            self.task.abort();
        }
    }

    pub fn app(app_id: &str, name: &str, session: &str, idle: bool) -> Value {
        json!({"appId": app_id, "displayName": name, "sessionId": session, "transportId": session, "isIdleScreen": idle, "namespaces": []})
    }

    impl FakeReceiver {
        pub async fn start() -> FakeReceiver {
            let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
            let port = l.local_addr().unwrap().port();
            let state = Arc::new(Mutex::new(FakeState { launch_delay_ms: 30, namespace_delay_ms: Some(30), ..Default::default() }));
            let st = state.clone();
            let task = tokio::spawn(async move {
                loop {
                    let Ok((sock, _)) = l.accept().await else { return };
                    tokio::spawn(serve(sock, st.clone()));
                }
            });
            FakeReceiver { state, port, task }
        }
        pub fn target(&self) -> CastTarget {
            CastTarget { host: "127.0.0.1".into(), port: self.port, plain: true }
        }
        pub fn set_app(&self, v: Option<Value>) {
            self.state.lock().unwrap().app = v;
        }
        pub fn sent(&self, ns: &str) -> Vec<Logged> {
            self.state.lock().unwrap().log.iter().filter(|m| m.ns == ns).cloned().collect()
        }
        pub fn receiver_types(&self) -> Vec<String> {
            self.sent(NS_RECEIVER)
                .iter()
                .map(|m| m.payload["type"].as_str().unwrap_or("").to_string())
                .filter(|t| t != "GET_STATUS")
                .collect()
        }
    }

    fn status(st: &FakeState, request_id: &Value) -> Value {
        let apps: Vec<Value> = st.app.iter().cloned().collect();
        json!({"type": "RECEIVER_STATUS", "requestId": request_id, "status": {"applications": apps, "volume": {"level": 1, "muted": false}}})
    }

    async fn serve(sock: tokio::net::TcpStream, st: Arc<Mutex<FakeState>>) {
        let (mut rd, wr) = sock.into_split();
        let wr = Arc::new(tokio::sync::Mutex::new(wr));
        let out = |ns: &str, payload: Value, dest: &str| {
            encode_frame(&CastMessage { source_id: "receiver-0".into(), destination_id: dest.into(), namespace: ns.into(), payload: payload.to_string() })
        };
        // A real device pings its senders; ours must answer.
        let _ = wr.lock().await.write_all(&out(NS_HEARTBEAT, json!({"type": "PING"}), "*")).await;
        let mut fr = FrameReader::default();
        let mut buf = [0u8; 4096];
        loop {
            let n = match rd.read(&mut buf).await {
                Ok(0) | Err(_) => return,
                Ok(n) => n,
            };
            for f in fr.push(&buf[..n]).unwrap() {
                let msg = decode_message(&f).unwrap();
                let p: Value = serde_json::from_str(&msg.payload).unwrap();
                let mut replies = Vec::new();
                {
                    let mut s = st.lock().unwrap();
                    s.log.push(Logged { ns: msg.namespace.clone(), dest: msg.destination_id.clone(), payload: p.clone() });
                    if msg.namespace != NS_RECEIVER {
                        continue;
                    }
                    match p["type"].as_str().unwrap_or("") {
                        "GET_STATUS" => replies.push(status(&s, &p["requestId"])),
                        "STOP" => {
                            s.app = None;
                            replies.push(status(&s, &p["requestId"]));
                        }
                        "LAUNCH" => {
                            if let Some(e) = &s.launch_error {
                                replies.push(json!({"type": "LAUNCH_ERROR", "reason": e, "requestId": p["requestId"]}));
                            } else {
                                let (ld, nd) = (s.launch_delay_ms, s.namespace_delay_ms);
                                let st2 = st.clone();
                                let app_id = p["appId"].clone();
                                tokio::spawn(async move {
                                    tokio::time::sleep(Duration::from_millis(ld)).await;
                                    let n = {
                                        let mut s = st2.lock().unwrap();
                                        s.session += 1;
                                        let n = s.session;
                                        s.app = Some(json!({"appId": app_id, "displayName": "DashCast", "sessionId": format!("session-{n}"), "transportId": format!("transport-{n}"), "namespaces": []}));
                                        n
                                    };
                                    if let Some(nd) = nd {
                                        tokio::time::sleep(Duration::from_millis(nd)).await;
                                        let mut s = st2.lock().unwrap();
                                        if let Some(a) = s.app.as_mut().filter(|a| a["sessionId"] == json!(format!("session-{n}"))) {
                                            a["namespaces"] = json!([{"name": NS_DASHCAST}]);
                                        }
                                    }
                                });
                            }
                        }
                        _ => {}
                    }
                }
                for r in replies {
                    let _ = wr.lock().await.write_all(&out(NS_RECEIVER, r, &msg.source_id)).await;
                }
            }
        }
    }

    const PAGE: &str = "http://192.168.1.128:3001/tv?lang=pt-BR";
    fn fast() -> ShowOptions {
        ShowOptions { replace: false, poll_ms: 10, settle_ms: 150, launch_timeout_ms: 2000, linger_ms: 40 }
    }
    fn netflix() -> Value {
        app("CA5E8412", "Netflix", "n1", false)
    }

    #[tokio::test]
    async fn tells_idle_busy_and_showing_apart_and_answers_the_keep_alive() {
        let tv = FakeReceiver::start().await;
        let t = tv.target();
        assert_eq!(cast_status(&t, 3000).await.unwrap(), CastStatus::idle());
        tv.set_app(Some(app("E8C28D3C", "Backdrop", "b1", true)));
        assert_eq!(cast_status(&t, 3000).await.unwrap(), CastStatus::idle());
        tv.set_app(Some(netflix()));
        assert_eq!(cast_status(&t, 3000).await.unwrap(), CastStatus::busy("Netflix"));
        tv.set_app(Some(app(DASHCAST_APP_ID, "DashCast", "n1", false)));
        assert_eq!(cast_status(&t, 3000).await.unwrap(), CastStatus::showing());
        assert!(tv.sent(NS_HEARTBEAT).iter().any(|m| m.payload["type"] == "PONG"));
        let first = &tv.sent(NS_CONNECTION)[0];
        assert_eq!(first.dest, "receiver-0");
        assert_eq!(first.payload["type"], "CONNECT");
    }

    #[tokio::test]
    async fn puts_the_page_on_an_idle_tv() {
        let tv = FakeReceiver::start().await;
        tv.set_app(Some(app("E8C28D3C", "Backdrop", "b1", true)));
        show_url(&tv.target(), PAGE, fast()).await.unwrap();
        assert_eq!(tv.receiver_types(), vec!["LAUNCH"]);
        assert_eq!(tv.sent(NS_RECEIVER).iter().find(|m| m.payload["type"] == "LAUNCH").unwrap().payload["appId"], DASHCAST_APP_ID);
        let sent = tv.sent(NS_DASHCAST);
        assert_eq!(sent.len(), 1);
        assert_eq!(sent[0].dest, "transport-1");
        assert_eq!(sent[0].payload, json!({"url": PAGE, "force": true, "reload": false, "reload_time": 0}));
        // The app only accepts messages from a sender connected to its own transport.
        let log = tv.state.lock().unwrap().log.clone();
        let order: Vec<String> = log
            .iter()
            .map(|m| {
                let k = if m.ns == NS_CONNECTION { "CONNECT".to_string() } else if m.ns == NS_DASHCAST { "URL".into() } else { m.payload["type"].as_str().unwrap_or("").into() };
                format!("{k}>{}", m.dest)
            })
            .collect();
        let c = order.iter().position(|s| s == "CONNECT>transport-1").expect("connected to the app");
        let u = order.iter().position(|s| s == "URL>transport-1").unwrap();
        assert!(c < u);
        // …and never before the app said its channel exists.
        assert_eq!(tv.state.lock().unwrap().app.as_ref().unwrap()["namespaces"], json!([{"name": NS_DASHCAST}]));
    }

    #[tokio::test]
    async fn leaves_a_watched_tv_alone_unless_asked_to_replace() {
        let tv = FakeReceiver::start().await;
        tv.set_app(Some(netflix()));
        let e = show_url(&tv.target(), PAGE, fast()).await.unwrap_err();
        assert!(matches!(&e, CastError::Busy(a) if a == "Netflix"), "{e:?}");
        assert!(tv.receiver_types().is_empty());
        assert!(tv.sent(NS_DASHCAST).is_empty());
        show_url(&tv.target(), PAGE, ShowOptions { replace: true, ..fast() }).await.unwrap();
        assert_eq!(tv.receiver_types(), vec!["LAUNCH"]);
        assert_eq!(tv.sent(NS_DASHCAST).len(), 1);
    }

    #[tokio::test]
    async fn restarts_a_dashboard_that_is_already_on_screen() {
        let tv = FakeReceiver::start().await;
        tv.set_app(Some(app(DASHCAST_APP_ID, "DashCast", "old", false)));
        show_url(&tv.target(), PAGE, fast()).await.unwrap();
        assert_eq!(tv.receiver_types(), vec!["STOP", "LAUNCH"]);
        assert_eq!(tv.sent(NS_RECEIVER).iter().find(|m| m.payload["type"] == "STOP").unwrap().payload["sessionId"], "old");
        assert_eq!(tv.sent(NS_DASHCAST)[0].dest, "transport-1");
    }

    #[tokio::test]
    async fn still_sends_the_address_when_the_channel_is_never_listed() {
        let tv = FakeReceiver::start().await;
        tv.state.lock().unwrap().namespace_delay_ms = None;
        let t0 = Instant::now();
        show_url(&tv.target(), PAGE, fast()).await.unwrap();
        assert!(t0.elapsed() >= Duration::from_millis(fast().settle_ms));
        assert_eq!(tv.sent(NS_DASHCAST).len(), 1);
    }

    #[tokio::test]
    async fn reports_a_tv_that_refuses_or_never_opens_the_app() {
        let tv = FakeReceiver::start().await;
        tv.state.lock().unwrap().launch_error = Some("NOT_FOUND".into());
        let e = show_url(&tv.target(), PAGE, fast()).await.unwrap_err();
        assert_eq!(e.message(), "the TV refused to open the dashboard app (NOT_FOUND)");
        {
            let mut s = tv.state.lock().unwrap();
            s.launch_error = None;
            s.launch_delay_ms = 10_000;
        }
        let e = show_url(&tv.target(), PAGE, ShowOptions { launch_timeout_ms: 200, ..fast() }).await.unwrap_err();
        assert_eq!(e.message(), "the TV did not open the dashboard app in time");
        assert!(tv.sent(NS_DASHCAST).is_empty());
    }

    #[tokio::test]
    async fn stops_our_dashboard_but_not_somebody_elses_app() {
        let tv = FakeReceiver::start().await;
        let t = tv.target();
        assert!(!stop_showing(&t, false).await.unwrap());
        tv.set_app(Some(netflix()));
        assert!(matches!(stop_showing(&t, false).await, Err(CastError::Busy(_))));
        assert!(tv.state.lock().unwrap().app.is_some());
        tv.set_app(Some(app(DASHCAST_APP_ID, "DashCast", "s9", false)));
        assert!(stop_showing(&t, false).await.unwrap());
        assert!(tv.state.lock().unwrap().app.is_none());
    }

    #[tokio::test]
    async fn fails_cleanly_when_nothing_answers() {
        let port = {
            let l = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
            l.local_addr().unwrap().port()
        };
        assert!(cast_status(&CastTarget { host: "127.0.0.1".into(), port, plain: true }, 3000).await.is_err());
    }

    async fn http_server(reply: Arc<Mutex<Value>>) -> (u16, tokio::task::JoinHandle<()>) {
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        let task = tokio::spawn(async move {
            loop {
                let Ok((mut s, _)) = l.accept().await else { return };
                let reply = reply.clone();
                tokio::spawn(async move {
                    let mut buf = vec![0u8; 4096];
                    let n = s.read(&mut buf).await.unwrap_or(0);
                    let req = String::from_utf8_lossy(&buf[..n]).to_string();
                    let resp = if req.starts_with("GET /setup/eureka_info") {
                        let body = reply.lock().unwrap().to_string();
                        format!("HTTP/1.1 200 OK\r\ncontent-type: application/json\r\ncontent-length: {}\r\nconnection: close\r\n\r\n{body}", body.len())
                    } else {
                        "HTTP/1.1 404 Not Found\r\ncontent-length: 0\r\nconnection: close\r\n\r\n".into()
                    };
                    let _ = s.write_all(resp.as_bytes()).await;
                });
            }
        });
        (port, task)
    }

    #[tokio::test]
    async fn reads_name_id_and_model_and_knows_a_speaker_has_no_screen() {
        let reply = Arc::new(Mutex::new(json!({"name": "Living Room TV", "ssdp_udn": "51ee0554-7686-09c3-1010-6897ef7bf66a"})));
        let (port, task) = http_server(reply.clone()).await;
        assert_eq!(
            probe_cast_device("127.0.0.1", 500, 0, port).await,
            Some(FoundCast { id: "51ee0554768609c310106897ef7bf66a".into(), name: "Living Room TV".into(), host: "127.0.0.1".into(), model: "".into(), has_display: true })
        );
        *reply.lock().unwrap() = json!({"name": "Kitchen speaker", "device_info": {"ssdp_udn": "aaaa-bbbb", "model_name": "Google Home", "capabilities": {"display_supported": false}}});
        let sp = probe_cast_device("127.0.0.1", 500, 0, port).await.unwrap();
        assert_eq!((sp.id.as_str(), sp.model.as_str(), sp.has_display), ("aaaabbbb", "Google Home", false));
        task.abort();
        let _ = task.await;
        // Not a Cast device: nothing listening.
        assert_eq!(probe_cast_device("127.0.0.1", 300, 0, port).await, None);
    }

    #[test]
    fn accepts_only_private_24_networks() {
        assert_eq!(subnet_prefix("192.168.86.0/24").as_deref(), Some("192.168.86"));
        assert_eq!(subnet_prefix(" 192.168.86.x ").as_deref(), Some("192.168.86"));
        assert_eq!(subnet_prefix("192.168.86").as_deref(), Some("192.168.86"));
        assert_eq!(subnet_prefix("10.0.3.77").as_deref(), Some("10.0.3"));
        assert_eq!(subnet_prefix("172.20.1.*").as_deref(), Some("172.20.1"));
        assert_eq!(subnet_prefix("8.8.8.0/24"), None);
        assert_eq!(subnet_prefix("100.108.160.34"), None); // tailnet, not a LAN
        assert_eq!(subnet_prefix("192.168.999.1"), None);
        assert_eq!(subnet_prefix("nun-server"), None);
        assert_eq!(subnet_prefix("everything"), None);
    }

    #[tokio::test]
    async fn asks_all_254_addresses_and_identifies_only_open_ones_sorted_by_name() {
        let asked = Arc::new(Mutex::new(Vec::<String>::new()));
        let probed = Arc::new(Mutex::new(Vec::<String>::new()));
        let (a2, p2) = (asked.clone(), probed.clone());
        let found = scan_subnet_with(
            "192.168.86",
            64,
            move |h: String| {
                a2.lock().unwrap().push(h.clone());
                // .1 is the router: something listens there, but it is not a Cast device.
                async move { h.ends_with(".1") || h.ends_with(".22") || h.ends_with(".89") }
            },
            move |h: String| {
                p2.lock().unwrap().push(h.clone());
                async move {
                    if h.ends_with(".89") {
                        Some(FoundCast { id: "b".into(), name: "Living Room TV".into(), host: h, model: "Chromecast".into(), has_display: true })
                    } else if h.ends_with(".22") {
                        Some(FoundCast { id: "a".into(), name: "Churrasco".into(), host: h, model: "Chromecast".into(), has_display: true })
                    } else {
                        None
                    }
                }
            },
        )
        .await;
        let asked = asked.lock().unwrap().clone();
        assert_eq!(asked.iter().collect::<std::collections::HashSet<_>>().len(), 254);
        assert!(asked.contains(&"192.168.86.1".to_string()) && asked.contains(&"192.168.86.254".to_string()));
        let mut probed = probed.lock().unwrap().clone();
        probed.sort();
        assert_eq!(probed, vec!["192.168.86.1", "192.168.86.22", "192.168.86.89"]);
        assert_eq!(found.iter().map(|f| f.name.as_str()).collect::<Vec<_>>(), vec!["Churrasco", "Living Room TV"]);
    }

    #[tokio::test]
    async fn tells_an_open_cast_port_from_a_closed_one() {
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        assert!(cast_port_open("127.0.0.1", 500, port).await);
        drop(l);
        assert!(!cast_port_open("127.0.0.1", 500, port).await);
    }

    #[test]
    fn classifies_receiver_status() {
        let st = |a: Value| status_of(first_app(&json!({"status": {"applications": [a]}})).as_ref());
        assert_eq!(status_of(first_app(&json!({"status": {"applications": []}})).as_ref()), CastStatus::idle());
        assert_eq!(st(app("E8C28D3C", "Backdrop", "b", true)), CastStatus::idle());
        assert_eq!(st(json!({"appId": "X1", "displayName": ""})), CastStatus::busy("X1"));
        assert_eq!(st(json!({"appId": DASHCAST_APP_ID})), CastStatus::showing());
        let a = first_app(&json!({"status": {"applications": [{"appId": "Z", "sessionId": "s"}]}})).unwrap();
        assert_eq!(a.transport_id, "s");
    }
}

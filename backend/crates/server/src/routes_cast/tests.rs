//! Service + HTTP-level tests of the cast module (fake network calls).

use std::collections::HashMap;
use std::sync::atomic::AtomicBool;
use std::sync::{Arc, Mutex};

use axum::http::{header, HeaderMap, HeaderValue, Method, StatusCode};
use axum::response::Response;
use futures_util::future::BoxFuture;
use futures_util::FutureExt;
use serde_json::{json, Value};

use super::background::tests::{jpeg, png, webp};
use super::background::{TvBackground, MAX_BACKGROUND_BYTES};
use super::ops::{CastStatus, FoundCast};
use super::*;

#[derive(Default)]
struct MemSettings(Mutex<HashMap<String, String>>);

impl MemSettings {
    fn with(initial: &[(&str, &str)]) -> Self {
        MemSettings(Mutex::new(initial.iter().map(|(k, v)| (k.to_string(), v.to_string())).collect()))
    }
    fn delete(&self, k: &str) {
        self.0.lock().unwrap().remove(k);
    }
    fn len(&self) -> usize {
        self.0.lock().unwrap().len()
    }
}

impl Settings for MemSettings {
    fn get(&self, key: &str) -> Option<String> {
        self.0.lock().unwrap().get(key).cloned()
    }
    fn set(&self, key: &str, value: &str) {
        self.0.lock().unwrap().insert(key.into(), value.into());
    }
}

type StatusFn = Box<dyn Fn(&str) -> Result<CastStatus, CastError> + Send + Sync>;
type ShowFn = Box<dyn Fn(&str, &str, bool) -> Result<(), CastError> + Send + Sync>;
type StopFn = Box<dyn Fn(&str, bool) -> Result<bool, CastError> + Send + Sync>;
type ProbeFn = Box<dyn Fn(&str) -> Option<FoundCast> + Send + Sync>;
type ScanFn = Box<dyn Fn(&str) -> Vec<FoundCast> + Send + Sync>;

#[derive(Debug, Clone, PartialEq)]
struct Call {
    op: &'static str,
    host: String,
    url: Option<String>,
    flag: bool,
}

struct FakeOps {
    calls: Mutex<Vec<Call>>,
    status: StatusFn,
    show: Option<ShowFn>,
    stop: Option<StopFn>,
    probe: ProbeFn,
    scan: ScanFn,
}

impl Default for FakeOps {
    fn default() -> Self {
        FakeOps {
            calls: Mutex::new(Vec::new()),
            status: Box::new(|_| Ok(CastStatus::idle())),
            show: None,
            stop: None,
            probe: Box::new(|_| None),
            scan: Box::new(|_| Vec::new()),
        }
    }
}

impl CastOps for FakeOps {
    fn status(&self, host: String) -> BoxFuture<'static, Result<CastStatus, CastError>> {
        let r = (self.status)(&host);
        async move { r }.boxed()
    }
    fn show(&self, host: String, url: String, replace: bool) -> BoxFuture<'static, Result<(), CastError>> {
        self.calls.lock().unwrap().push(Call { op: "show", host: host.clone(), url: Some(url.clone()), flag: replace });
        let r = self.show.as_ref().map_or(Ok(()), |f| f(&host, &url, replace));
        async move { r }.boxed()
    }
    fn stop(&self, host: String, force: bool) -> BoxFuture<'static, Result<bool, CastError>> {
        self.calls.lock().unwrap().push(Call { op: "stop", host: host.clone(), url: None, flag: force });
        let r = self.stop.as_ref().map_or(Ok(true), |f| f(&host, force));
        async move { r }.boxed()
    }
    fn probe(&self, host: String) -> BoxFuture<'static, Option<FoundCast>> {
        let r = (self.probe)(&host);
        async move { r }.boxed()
    }
    fn scan(&self, prefix: String) -> BoxFuture<'static, Result<Vec<FoundCast>, CastError>> {
        let r = (self.scan)(&prefix);
        async move { Ok(r) }.boxed()
    }
}

struct Rig {
    settings: MemSettings,
    ops: Arc<FakeOps>,
    scanning: AtomicBool,
}

impl Rig {
    fn new(ops: FakeOps, initial: &[(&str, &str)]) -> Rig {
        Rig { settings: MemSettings::with(initial), ops: Arc::new(ops), scanning: AtomicBool::new(false) }
    }
    fn svc(&self) -> CastService<'_> {
        CastService::new(
            &self.settings,
            self.ops.clone(),
            vec![r#"{"type":"onvif","host":"192.168.86.21","port":80}"#.into(), r#"{"ip":"100.108.160.34"}"#.into()],
            vec![],
            &self.scanning,
        )
    }
    fn calls(&self) -> Vec<Call> {
        self.ops.calls.lock().unwrap().clone()
    }
}

fn o(protocol: &str, host: &str) -> Option<RequestOrigin> {
    Some(RequestOrigin { protocol: protocol.into(), host: host.into() })
}

fn tv() -> FoundCast {
    FoundCast { id: "tv1".into(), name: "Living Room TV".into(), host: "192.168.86.89".into(), model: "Chromecast".into(), has_display: true }
}
fn speaker() -> FoundCast {
    FoundCast { id: "sp1".into(), name: "Living Room speaker".into(), host: "192.168.86.59".into(), model: "Google Home".into(), has_display: false }
}

async fn read(res: Response) -> (StatusCode, HeaderMap, Vec<u8>) {
    let status = res.status();
    let headers = res.headers().clone();
    let body = axum::body::to_bytes(res.into_body(), usize::MAX).await.unwrap().to_vec();
    (status, headers, body)
}

async fn read_json(res: Response) -> (StatusCode, Value) {
    let (s, _, b) = read(res).await;
    (s, if b.is_empty() { Value::Null } else { serde_json::from_slice(&b).unwrap() })
}

/* ───────────────────────────── CastService ───────────────────────────── */

#[test]
fn knows_which_address_a_tv_can_load() {
    let rig = Rig::new(FakeOps::default(), &[("locale", "pt-BR")]);
    let s = rig.svc();
    assert_eq!(s.page_url(o("http", "192.168.1.128:3001").as_ref(), TV_PAGE).as_deref(), Some("http://192.168.1.128:3001/tv?lang=pt-BR"));
    assert_eq!(s.resolve_base(o("http", "192.168.1.128:3001").as_ref()).1, "request");
    // TVs cannot resolve these names, and do not trust the home CA.
    for (p, h) in [("http", "nun-server:3001"), ("https", "192.168.1.128:3443"), ("http", "localhost:5173"), ("http", "127.0.0.1:3000")] {
        assert_eq!(s.page_url(o(p, h).as_ref(), TV_PAGE), None, "{p}://{h}");
    }
    assert_eq!(s.page_url(None, TV_PAGE), None);

    assert_eq!(s.set_base_url(" 192.168.1.128:3001/ ").unwrap(), "http://192.168.1.128:3001");
    assert_eq!(
        s.page_url(o("https", "nun-server.tail734a7c.ts.net:3443").as_ref(), TV_PAGE).as_deref(),
        Some("http://192.168.1.128:3001/tv?lang=pt-BR")
    );
    assert_eq!(s.resolve_base(None).1, "setting");
    assert!(s.set_base_url("ftp://x").unwrap_err().message().contains("http"));
    rig.settings.delete("locale");
    assert_eq!(s.page_url(None, TV_PAGE).as_deref(), Some("http://192.168.1.128:3001/tv"));
    assert_eq!(s.set_base_url("").unwrap(), "");
    assert_eq!(s.resolve_base(None).1, "none");
    // Default ports are dropped, like a URL's host.
    assert_eq!(s.set_base_url("https://Nun-Server:443/x?y").unwrap(), "https://nun-server");
}

#[test]
fn only_ever_sends_a_tv_to_one_of_our_own_pages() {
    // Nothing given = the TV dashboard; the home page is shown as its TV version.
    for v in [Value::Null, json!(""), json!("/"), json!("/tv")] {
        assert_eq!(castable_path(&v).as_deref(), Some("/tv"), "{v}");
    }
    for page in ["/dashboard", "/sisteminha-dashboard", "/3d-house", "/cameras", "/kindle"] {
        assert_eq!(castable_path(&json!(page)).as_deref(), Some(page));
    }
    // Anything that could leave the dashboard, reach the API, or smuggle a query or a second segment.
    let long = format!("/{}", "a".repeat(80));
    let bad = [
        json!("//evil.example/x"),
        json!("http://evil.example"),
        json!("https://192.168.1.128:3001/tv"),
        json!("/\\evil.example"),
        json!("dashboard"),
        json!("/dashboard/../api/settings"),
        json!("/api"),
        json!("/api/settings"),
        json!("/ws"),
        json!("/assets"),
        json!("/dashboard?kiosk=0"),
        json!("/dashboard#x"),
        json!("/Dashboard"),
        json!("/a/b"),
        json!("/-x"),
        json!("/tv "),
        json!(long),
        json!(42),
        json!({}),
        json!(["/tv"]),
    ];
    for b in bad {
        assert_eq!(castable_path(&b), None, "{b}");
    }
}

#[test]
fn opens_other_pages_in_their_tv_presentation_in_the_house_language() {
    let rig = Rig::new(FakeOps::default(), &[("tv_base_url", "http://192.168.1.128:3001"), ("locale", "pt-BR")]);
    let s = rig.svc();
    assert_eq!(s.page_url(None, TV_PAGE).as_deref(), Some("http://192.168.1.128:3001/tv?lang=pt-BR"));
    assert_eq!(s.page_url(None, "/dashboard").as_deref(), Some("http://192.168.1.128:3001/dashboard?kiosk=1&lang=pt-BR"));
    rig.settings.delete("locale");
    assert_eq!(s.page_url(None, "/sisteminha-dashboard").as_deref(), Some("http://192.168.1.128:3001/sisteminha-dashboard?kiosk=1"));
    assert_eq!(s.page_url(None, "/tv").as_deref(), Some("http://192.168.1.128:3001/tv"));
}

#[test]
fn suggests_the_networks_of_known_devices_not_the_tailnet() {
    let rig = Rig::new(FakeOps::default(), &[]);
    let subnets = rig.svc().subnets();
    assert!(subnets.contains(&"192.168.86".to_string()));
    assert!(!subnets.iter().any(|s| s.starts_with("100.")));
    // The server's own addresses count, but not a Docker bridge; never more than four.
    let s = CastService::new(
        &rig.settings,
        rig.ops.clone(),
        vec![],
        vec!["172.17.0.1".into(), "192.168.1.128".into(), "10.0.0.2".into(), "10.0.1.2".into(), "10.0.2.2".into(), "10.0.3.2".into()],
        &rig.scanning,
    );
    assert_eq!(s.subnets(), vec!["192.168.1", "10.0.0", "10.0.1", "10.0.2"]);
}

#[test]
fn finds_addresses_in_text_like_the_original_pattern() {
    assert_eq!(ipv4s_in_text(r#"{"host":"192.168.86.21","x":"a1.2.3.4","y":"1.2.3.4.5","z":"1234.1.1.1"}"#), vec!["192.168.86.21", "1.2.3.4"]);
}

#[tokio::test]
async fn a_search_saves_screens_skips_speakers_and_follows_a_tv_to_its_new_address() {
    let found = Arc::new(Mutex::new(vec![tv(), speaker()]));
    let scanned = Arc::new(Mutex::new(Vec::<String>::new()));
    let (f2, s2) = (found.clone(), scanned.clone());
    let rig = Rig::new(
        FakeOps {
            scan: Box::new(move |p| {
                s2.lock().unwrap().push(p.to_string());
                f2.lock().unwrap().clone()
            }),
            ..Default::default()
        },
        &[],
    );
    let s = rig.svc();
    assert_eq!(s.scan(Some("192.168.86.0/24")).await.unwrap(), 1);
    assert_eq!(*scanned.lock().unwrap(), vec!["192.168.86"]);
    assert_eq!(
        s.devices(),
        vec![SavedCastDevice { id: "tv1".into(), name: "Living Room TV".into(), host: "192.168.86.89".into(), model: "Chromecast".into() }]
    );
    assert_eq!(rig.settings.get("cast_scan_subnets").as_deref(), Some("192.168.86"));

    *found.lock().unwrap() = vec![
        FoundCast { host: "192.168.86.140".into(), ..tv() },
        FoundCast { id: "tv2".into(), name: "Quarto".into(), host: "192.168.86.45".into(), model: "Chromecast".into(), has_display: true },
    ];
    assert_eq!(s.scan(None).await.unwrap(), 2);
    let names: Vec<String> = s.devices().iter().map(|d| format!("{}@{}", d.name, d.host)).collect();
    assert_eq!(names, vec!["Living Room TV@192.168.86.140", "Quarto@192.168.86.45"]);

    // A TV that is switched off during a later search stays in the list.
    found.lock().unwrap().clear();
    assert_eq!(s.scan(Some("192.168.86")).await.unwrap(), 0);
    assert_eq!(s.devices().len(), 2);
    assert_eq!(s.scan(Some("8.8.8.0/24")).await.unwrap_err(), CastError::Status(400, "search a home network like 192.168.86.0/24".into()));
}

#[tokio::test]
async fn only_one_search_at_a_time() {
    let rig = Rig::new(FakeOps::default(), &[]);
    rig.scanning.store(true, std::sync::atomic::Ordering::SeqCst);
    assert_eq!(rig.svc().scan(Some("192.168.86")).await.unwrap_err(), CastError::Status(409, "a search is already running".into()));
    rig.scanning.store(false, std::sync::atomic::Ordering::SeqCst);
    assert_eq!(rig.svc().scan(Some("192.168.86")).await.unwrap(), 0);
    assert!(!rig.scanning.load(std::sync::atomic::Ordering::SeqCst));
}

#[tokio::test]
async fn adds_one_tv_by_ip_refusing_speakers_and_non_cast_devices() {
    let rig = Rig::new(
        FakeOps {
            probe: Box::new(|h| {
                if h == tv().host {
                    Some(tv())
                } else if h == speaker().host {
                    Some(speaker())
                } else {
                    None
                }
            }),
            ..Default::default()
        },
        &[],
    );
    let s = rig.svc();
    assert!(s.add_host("living-room").await.unwrap_err().message().contains("IP address"));
    assert!(s.add_host("192.168.86.1").await.unwrap_err().message().contains("answered as a Chromecast"));
    assert!(s.add_host(&speaker().host).await.unwrap_err().message().contains("speaker"));
    let added = s.add_host(&format!(" {} ", tv().host)).await.unwrap();
    assert_eq!((added.id.as_str(), added.name.as_str()), ("tv1", "Living Room TV"));
    s.remove("tv1").unwrap();
    assert!(s.devices().is_empty());
    assert_eq!(s.remove("tv1").unwrap_err(), CastError::Status(404, "unknown TV".into()));
}

#[tokio::test]
async fn shows_every_saved_tv_with_what_it_is_doing_offline_when_silent() {
    let devices = json!([
        {"id": "a", "name": "Living Room TV", "host": "192.168.86.89", "model": "Chromecast"},
        {"id": "b", "name": "Quarto", "host": "192.168.86.45", "model": "Chromecast"},
        {"id": "c", "name": "Churrasco", "host": "192.168.86.22", "model": "Chromecast"},
    ])
    .to_string();
    let rig = Rig::new(
        FakeOps {
            status: Box::new(|h| {
                if h.ends_with(".89") {
                    Ok(CastStatus::busy("YouTube"))
                } else if h.ends_with(".45") {
                    Ok(CastStatus::showing())
                } else {
                    Err(CastError::Net("EHOSTUNREACH".into()))
                }
            }),
            ..Default::default()
        },
        &[("tv_base_url", "http://192.168.1.128:3001"), ("cast_devices", &devices)],
    );
    let ov = rig.svc().overview(None).await;
    assert_eq!(ov["pageUrl"], "http://192.168.1.128:3001/tv");
    let rows: Vec<(Value, Value, Value)> =
        ov["devices"].as_array().unwrap().iter().map(|d| (d["name"].clone(), d["state"].clone(), d.get("app").cloned().unwrap_or(Value::Null))).collect();
    assert_eq!(
        rows,
        vec![
            (json!("Living Room TV"), json!("busy"), json!("YouTube")),
            (json!("Quarto"), json!("showing"), Value::Null),
            (json!("Churrasco"), json!("offline"), Value::Null),
        ]
    );
    assert!(ov["devices"][1].get("app").is_none());
}

/* ───────────────────────────── routes ───────────────────────────── */

const DEVICES: &str = r#"[{"id":"tv1","name":"Living Room TV","host":"192.168.86.89","model":"Chromecast"}]"#;

fn headers(pairs: &[(&'static str, &str)]) -> HeaderMap {
    let mut h = HeaderMap::new();
    for (k, v) in pairs {
        h.insert(*k, HeaderValue::from_str(v).unwrap());
    }
    h
}

#[tokio::test]
async fn sends_the_address_taken_from_how_the_page_was_opened() {
    let rig = Rig::new(FakeOps::default(), &[("cast_devices", DEVICES)]);
    let (st, body) = read_json(api_show(&rig.svc(), "tv1", origin(&headers(&[("host", "192.168.1.128:3001")])), json!({})).await).await;
    assert_eq!(st, StatusCode::OK);
    assert_eq!(body, json!({"url": "http://192.168.1.128:3001/tv"}));
    assert_eq!(
        rig.calls(),
        vec![Call { op: "show", host: "192.168.86.89".into(), url: Some("http://192.168.1.128:3001/tv".into()), flag: false }]
    );
}

#[tokio::test]
async fn asks_for_an_address_when_opened_by_name_or_https_then_uses_the_saved_one() {
    let rig = Rig::new(FakeOps::default(), &[("cast_devices", DEVICES)]);
    let s = rig.svc();
    let named = origin(&headers(&[("host", "nun-server:3001")]));
    let (st, body) = read_json(api_show(&s, "tv1", named.clone(), json!({})).await).await;
    assert_eq!(st, StatusCode::BAD_REQUEST);
    assert!(body["error"].as_str().unwrap().contains("address the TVs should load"));
    let via_proxy = origin(&headers(&[("host", "192.168.1.128:3443"), ("x-forwarded-proto", "https")]));
    let (_, ov) = read_json(api_overview(&s, via_proxy).await).await;
    assert_eq!((ov["pageUrl"].clone(), ov["baseUrlSource"].clone()), (Value::Null, json!("none")));
    assert!(rig.calls().is_empty());

    let (_, saved) = read_json(api_config(&s, named.clone(), json!({"baseUrl": "http://192.168.1.128:3001"})).await).await;
    assert_eq!((saved["pageUrl"].clone(), saved["baseUrlSource"].clone()), (json!("http://192.168.1.128:3001/tv"), json!("setting")));
    let (st, _) = read_json(api_show(&s, "tv1", named, json!({})).await).await;
    assert_eq!(st, StatusCode::OK);
    assert_eq!(rig.calls()[0].url.as_deref(), Some("http://192.168.1.128:3001/tv"));
    let (st, _) = read_json(api_config(&s, None, json!({"baseUrl": "ftp://nope"})).await).await;
    assert_eq!(st, StatusCode::BAD_REQUEST);
}

#[tokio::test]
async fn answers_409_with_the_app_name_when_busy_and_passes_replace_through() {
    let rig = Rig::new(
        FakeOps {
            show: Some(Box::new(|_, _, replace| if replace { Ok(()) } else { Err(CastError::Busy("Netflix".into())) })),
            stop: Some(Box::new(|_, _| Err(CastError::Busy("Netflix".into())))),
            ..Default::default()
        },
        &[("cast_devices", DEVICES), ("tv_base_url", "http://192.168.1.128:3001")],
    );
    let s = rig.svc();
    let (st, body) = read_json(api_show(&s, "tv1", None, json!({})).await).await;
    assert_eq!(st, StatusCode::CONFLICT);
    assert_eq!(body, json!({"error": "the TV is showing Netflix", "busy": "Netflix"}));
    let (st, _) = read_json(api_show(&s, "tv1", None, json!({"replace": true})).await).await;
    assert_eq!(st, StatusCode::OK);
    // Only `true` itself replaces.
    let (st, _) = read_json(api_show(&s, "tv1", None, json!({"replace": "yes"})).await).await;
    assert_eq!(st, StatusCode::CONFLICT);
    assert_eq!(rig.calls().iter().map(|c| c.flag).collect::<Vec<_>>(), vec![false, true, false]);
    let (st, _) = read_json(api_stop(&s, "tv1", json!({})).await).await;
    assert_eq!(st, StatusCode::CONFLICT);
}

#[tokio::test]
async fn sends_the_page_asked_for_and_refuses_what_is_not_ours() {
    let rig = Rig::new(FakeOps::default(), &[("cast_devices", DEVICES), ("tv_base_url", "http://192.168.1.128:3001"), ("locale", "en")]);
    let s = rig.svc();
    let (st, body) = read_json(api_show(&s, "tv1", None, json!({"path": "/sisteminha-dashboard"})).await).await;
    assert_eq!(st, StatusCode::OK);
    assert_eq!(body, json!({"url": "http://192.168.1.128:3001/sisteminha-dashboard?kiosk=1&lang=en"}));
    let (_, home) = read_json(api_show(&s, "tv1", None, json!({"path": "/"})).await).await;
    assert_eq!(home, json!({"url": "http://192.168.1.128:3001/tv?lang=en"}));
    for path in [json!("http://evil.example/"), json!("//evil.example"), json!("/api/settings"), json!("/dashboard?x=1"), json!(7)] {
        let (st, body) = read_json(api_show(&s, "tv1", None, json!({"path": path})).await).await;
        assert_eq!(st, StatusCode::BAD_REQUEST, "{path}");
        assert_eq!(body["error"], "that is not a page of this dashboard");
    }
    assert_eq!(rig.calls().len(), 2); // nothing was sent to the TV for the refused ones
}

#[tokio::test]
async fn maps_an_unknown_tv_to_404_and_an_unreachable_one_to_502() {
    let rig = Rig::new(
        FakeOps { show: Some(Box::new(|_, _, _| Err(CastError::Net("connect EHOSTUNREACH 192.168.86.89:8009".into())))), ..Default::default() },
        &[("cast_devices", DEVICES), ("tv_base_url", "http://192.168.1.128:3001")],
    );
    let s = rig.svc();
    assert_eq!(read_json(api_show(&s, "nope", None, json!({})).await).await.0, StatusCode::NOT_FOUND);
    let (st, body) = read_json(api_show(&s, "tv1", None, json!({})).await).await;
    assert_eq!(st, StatusCode::BAD_GATEWAY);
    assert!(body["error"].as_str().unwrap().starts_with("could not reach the TV: connect EHOSTUNREACH"));
    assert_eq!(api_remove(&s, "tv1").status(), StatusCode::NO_CONTENT);
    assert_eq!(read_json(api_overview(&s, None).await).await.1["devices"], json!([]));
}

#[tokio::test]
async fn search_and_add_by_ip_return_the_refreshed_list() {
    let rig = Rig::new(
        FakeOps {
            scan: Box::new(|_| vec![tv(), speaker()]),
            probe: Box::new(|h| Some(FoundCast { id: "tv9".into(), name: "Quarto".into(), host: h.into(), ..tv() })),
            ..Default::default()
        },
        &[],
    );
    let s = rig.svc();
    let (st, body) = read_json(api_scan(&s, None, json!({"subnet": "192.168.86.0/24"})).await).await;
    assert_eq!(st, StatusCode::OK);
    assert_eq!(body["found"], 1);
    assert_eq!((body["devices"][0]["id"].clone(), body["devices"][0]["state"].clone()), (json!("tv1"), json!("idle")));
    assert!(body.get("subnets").is_some() && body.get("baseUrlSource").is_some());
    let (_, add) = read_json(api_add(&s, None, json!({"host": "192.168.86.45"})).await).await;
    let names: Vec<&str> = add["devices"].as_array().unwrap().iter().map(|d| d["name"].as_str().unwrap()).collect();
    assert_eq!(names, vec!["Living Room TV", "Quarto"]);
    assert_eq!(read_json(api_scan(&s, None, json!({"subnet": "everything"})).await).await.0, StatusCode::BAD_REQUEST);
}

#[test]
fn reads_the_origin_from_host_and_forwarded_proto() {
    assert_eq!(origin(&HeaderMap::new()), None);
    assert_eq!(origin(&headers(&[("host", "192.168.1.128:3001")])), o("http", "192.168.1.128:3001"));
    assert_eq!(origin(&headers(&[("host", "x"), ("x-forwarded-proto", " https , http")])), o("https", "x"));
    assert_eq!(origin(&headers(&[("host", "x"), ("x-forwarded-proto", "")])), o("http", "x"));
}

#[test]
fn reads_json_bodies_leniently() {
    assert_eq!(body_json(&axum::body::Bytes::new()).unwrap(), Value::Null);
    assert_eq!(body_json(&axum::body::Bytes::from_static(b"{\"a\":1}")).unwrap(), json!({"a": 1}));
    assert!(body_json(&axum::body::Bytes::from_static(b"{nope")).is_err());
    assert_eq!(field_text(&json!({"host": 5}), "host"), "5");
    assert_eq!(field_text(&Value::Null, "host"), "");
}

/* ───────────────────────────── demo ───────────────────────────── */

fn demo_rig() -> (MemSettings, AtomicBool) {
    (MemSettings::default(), AtomicBool::new(false))
}

#[tokio::test]
async fn demo_a_search_finds_nothing_and_remembers_nothing() {
    let (settings, scanning) = demo_rig();
    let s = CastService::new(&settings, Arc::new(DemoOps), vec![], vec![], &scanning);
    assert_eq!(s.scan(Some("192.168.86.0/24")).await.unwrap(), 0);
    assert_eq!(settings.len(), 0);
    assert!(s.devices().is_empty());
}

#[tokio::test]
async fn demo_a_tv_cannot_be_added_by_address() {
    let (settings, scanning) = demo_rig();
    let s = CastService::new(&settings, Arc::new(DemoOps), vec![], vec![], &scanning);
    assert!(matches!(s.add_host("192.168.86.89").await, Err(CastError::Status(400, _))));
    assert!(s.devices().is_empty());
}

#[tokio::test]
async fn demo_never_puts_anything_on_a_screen() {
    let d = DemoOps;
    assert!(d.show("192.168.86.89".into(), "http://example/tv".into(), false).await.unwrap_err().message().contains("turned off in the demo"));
    assert!(!d.stop("192.168.86.89".into(), false).await.unwrap());
    assert!(d.status("192.168.86.89".into()).await.unwrap_err().message().contains("no TVs in the demo"));
}

/* ───────────────────────────── background photo ───────────────────────────── */

struct TempDir(std::path::PathBuf);
impl TempDir {
    fn new() -> TempDir {
        let p = std::env::temp_dir().join(format!("nunsolar-tvbg-{}-{}", std::process::id(), rand::random::<u64>()));
        std::fs::create_dir_all(&p).unwrap();
        TempDir(p)
    }
    fn files(&self) -> Vec<String> {
        let mut v: Vec<String> =
            std::fs::read_dir(self.0.join("tv")).unwrap().map(|e| e.unwrap().file_name().to_string_lossy().into_owned()).collect();
        v.sort();
        v
    }
}
impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn ctype(t: &str) -> HeaderMap {
    let mut h = HeaderMap::new();
    h.insert(header::CONTENT_TYPE, HeaderValue::from_str(t).unwrap());
    h
}

async fn put(bg: &TvBackground, t: &str, body: &[u8]) -> (StatusCode, Value) {
    read_json(api_background_put(bg, &ctype(t), body, body.len() > MAX_BACKGROUND_BYTES)).await
}

async fn get_tv(bg: &TvBackground, method: Method, h: HeaderMap, v: Option<&str>) -> (StatusCode, HeaderMap, Vec<u8>) {
    read(tv_background(bg, &method, &h, v)).await
}

#[tokio::test]
async fn has_no_photo_to_begin_with() {
    let dir = TempDir::new();
    let bg = TvBackground::new(&dir.0);
    assert_eq!(read_json(background_current(&bg)).await.1, json!({"background": null}));
    assert_eq!(get_tv(&bg, Method::GET, HeaderMap::new(), None).await.0, StatusCode::NOT_FOUND);
    assert_eq!(get_tv(&bg, Method::HEAD, HeaderMap::new(), None).await.0, StatusCode::NOT_FOUND);
}

#[tokio::test]
async fn stores_the_photo_and_serves_it_under_an_address_that_changes_with_it() {
    let dir = TempDir::new();
    let bg = TvBackground::new(&dir.0);
    let (st, body) = put(&bg, "image/jpeg", &jpeg()).await;
    assert_eq!(st, StatusCode::OK);
    let url = body["background"].as_str().unwrap().to_string();
    let v = url.strip_prefix("/tv/background?v=").expect("address");
    let (a, b) = v.split_once('-').unwrap();
    assert!(!a.is_empty() && !b.is_empty() && v.bytes().all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == b'-'));
    // The reply is only the photo: saving it must not wait on every TV's status.
    assert_eq!(body, json!({"background": url}));
    assert_eq!(read_json(background_current(&bg)).await.1, json!({"background": url}));

    let (st, h, bytes) = get_tv(&bg, Method::GET, HeaderMap::new(), Some(v)).await;
    assert_eq!(st, StatusCode::OK);
    assert_eq!(h[header::CONTENT_TYPE], "image/jpeg");
    assert_eq!(bytes, jpeg());
    // Asked for by version: cache forever. Asked for plainly (the TV checking for a new photo): revalidate.
    assert!(h[header::CACHE_CONTROL].to_str().unwrap().contains("immutable"));
    let (_, plain, _) = get_tv(&bg, Method::GET, HeaderMap::new(), None).await;
    assert_eq!(plain[header::CACHE_CONTROL], "no-cache");
    assert_eq!(plain[header::ETAG], h[header::ETAG]);
    let mut inm = HeaderMap::new();
    inm.insert(header::IF_NONE_MATCH, h[header::ETAG].clone());
    assert_eq!(get_tv(&bg, Method::GET, inm, None).await.0, StatusCode::NOT_MODIFIED);

    // HEAD is how a running TV notices a change: type + version, no body.
    let (st, head, body) = get_tv(&bg, Method::HEAD, HeaderMap::new(), None).await;
    assert_eq!(st, StatusCode::OK);
    assert_eq!(head[header::CONTENT_TYPE], "image/jpeg");
    assert_eq!(head[header::ETAG], h[header::ETAG]);
    assert!(body.is_empty());
}

#[tokio::test]
async fn a_new_photo_replaces_the_old_one() {
    let dir = TempDir::new();
    let bg = TvBackground::new(&dir.0);
    let first = put(&bg, "image/jpeg", &jpeg()).await.1["background"].clone();
    // Declared as JPEG, really a PNG: the bytes decide.
    let second = put(&bg, "image/jpeg", &png()).await.1["background"].clone();
    assert_ne!(first, second);
    let (_, h, bytes) = get_tv(&bg, Method::GET, HeaderMap::new(), None).await;
    assert_eq!(h[header::CONTENT_TYPE], "image/png");
    assert_eq!(bytes, png());
    assert_eq!(dir.files(), vec!["background.png"]);
}

#[tokio::test]
async fn refuses_what_is_not_a_photo_and_what_is_too_large_keeping_the_current_one() {
    let dir = TempDir::new();
    let bg = TvBackground::new(&dir.0);
    put(&bg, "image/png", &png()).await;
    let (st, body) = put(&bg, "image/jpeg", b"<html>not a photo</html>").await;
    assert_eq!(st, StatusCode::BAD_REQUEST);
    assert_eq!(body["error"], "not a JPEG, PNG or WebP image");
    assert_eq!(put(&bg, "application/json", br#"{"photo":"x"}"#).await.0, StatusCode::BAD_REQUEST);
    assert_eq!(put(&bg, "image/jpeg", b"").await.0, StatusCode::BAD_REQUEST);
    assert_eq!(put(&bg, "application/pdf", &png()).await.0, StatusCode::UNSUPPORTED_MEDIA_TYPE);
    let mut huge = jpeg();
    huge.extend(std::iter::repeat(0u8).take(MAX_BACKGROUND_BYTES));
    assert_eq!(put(&bg, "image/jpeg", &huge).await.0, StatusCode::PAYLOAD_TOO_LARGE);
    assert_eq!(dir.files(), vec!["background.png"]);
    assert_eq!(get_tv(&bg, Method::GET, HeaderMap::new(), None).await.2, png());
}

#[tokio::test]
async fn removes_the_photo() {
    let dir = TempDir::new();
    let bg = TvBackground::new(&dir.0);
    put(&bg, "image/webp", &webp()).await;
    assert_eq!(get_tv(&bg, Method::GET, HeaderMap::new(), None).await.1[header::CONTENT_TYPE], "image/webp");
    assert!(bg.remove());
    assert_eq!(read_json(background_current(&bg)).await.1, json!({"background": null}));
    assert_eq!(get_tv(&bg, Method::GET, HeaderMap::new(), None).await.0, StatusCode::NOT_FOUND);
    // Removing twice is not an error.
    assert!(!bg.remove());
}

#[tokio::test]
async fn the_body_limit_reads_up_to_the_limit_and_flags_more() {
    let ok = axum::body::to_bytes(axum::body::Body::from(vec![1u8; MAX_BACKGROUND_BYTES]), MAX_BACKGROUND_BYTES).await;
    assert!(ok.is_ok());
    let big = axum::body::to_bytes(axum::body::Body::from(vec![1u8; MAX_BACKGROUND_BYTES + 1]), MAX_BACKGROUND_BYTES).await;
    assert!(big.is_err());
}

/* ───────────────────────────── /ws ───────────────────────────── */

#[tokio::test]
async fn the_liveness_socket_says_hello() {
    use tokio::io::{AsyncReadExt, AsyncWriteExt};
    let app: axum::Router = axum::Router::new().route("/ws", axum::routing::get(h_ws));
    let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let addr = l.local_addr().unwrap();
    let server = tokio::spawn(async move { axum::serve(l, app).await.unwrap() });
    let mut s = tokio::net::TcpStream::connect(addr).await.unwrap();
    let req = format!(
        "GET /ws HTTP/1.1\r\nHost: {addr}\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n"
    );
    s.write_all(req.as_bytes()).await.unwrap();
    let mut got = Vec::new();
    let mut buf = [0u8; 1024];
    let hello = br#"{"type":"hello"}"#;
    let deadline = tokio::time::Instant::now() + std::time::Duration::from_secs(3);
    while !got.windows(hello.len()).any(|w| w == hello) {
        let n = tokio::time::timeout_at(deadline, s.read(&mut buf)).await.expect("hello in time").unwrap();
        assert!(n > 0, "closed early: {}", String::from_utf8_lossy(&got));
        got.extend_from_slice(&buf[..n]);
    }
    assert!(String::from_utf8_lossy(&got).starts_with("HTTP/1.1 101"));
    server.abort();
}

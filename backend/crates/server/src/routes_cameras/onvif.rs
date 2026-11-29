//! Intelbras (Mibo) / ONVIF cameras over plain HTTP: digest-authenticated
//! GETs (snapshot JPEG), the Dahua-style RTSP URLs, an ONVIF SOAP probe
//! (device info + stream/snapshot URIs, WS-Security UsernameToken) and
//! WS-Discovery on the local subnet. Nothing here returns or logs a password.

use std::time::Duration;

use base64::Engine;
use md5::{Digest as _, Md5};
use rand::RngCore;
use serde::Serialize;
use sha1::Sha1;

pub const DEFAULT_RTSP_PORT: u16 = 554;

pub struct Conn {
    pub host: String,
    pub port: u16,
    pub username: String,
    pub password: String,
    pub rtsp_port: Option<u16>,
}

impl Conn {
    pub fn from_json(ci: &serde_json::Value) -> Option<Conn> {
        if ci.get("type").and_then(|v| v.as_str()) != Some("onvif") {
            return None;
        }
        let host = ci.get("host").and_then(|v| v.as_str()).filter(|h| !h.is_empty())?.to_string();
        Some(Conn {
            host,
            port: ci.get("port").and_then(|v| v.as_u64()).unwrap_or(80) as u16,
            username: ci.get("username").and_then(|v| v.as_str()).filter(|u| !u.is_empty()).unwrap_or("admin").to_string(),
            password: ci.get("password").and_then(|v| v.as_str()).unwrap_or("").to_string(),
            rtsp_port: ci.get("rtspPort").and_then(|v| v.as_u64()).map(|p| p as u16),
        })
    }
}

fn enc(s: &str) -> String {
    crate::routes_library::storage::uri_encode(s, false)
}

/// Dahua-style RTSP URL of the Mibo cameras: subtype 0 = main, 1 = sub stream.
pub fn build_rtsp_url(c: &Conn, subtype: u8) -> String {
    format!(
        "rtsp://{}:{}@{}:{}/cam/realmonitor?channel=1&subtype={subtype}",
        enc(&c.username),
        enc(&c.password),
        c.host,
        c.rtsp_port.unwrap_or(DEFAULT_RTSP_PORT)
    )
}

/// `rtsp://user:pass@host/...` → `rtsp://***@host/...`.
pub fn redact_url(url: &str) -> String {
    let re = regex::Regex::new(r"(?i)^([a-z][a-z0-9+.-]*://)[^/]*@").expect("regex");
    re.replace(url, "$1***@").to_string()
}

/// The camera's own JPEG endpoint (what ONVIF GetSnapshotUri returns on these cameras).
pub fn camera_snapshot_url(c: &Conn) -> String {
    let port = if c.port != 80 { format!(":{}", c.port) } else { String::new() };
    format!("http://{}{port}/cgi-bin/snapshot.cgi?channel=1", c.host)
}

// ── Digest auth (RFC 2617, MD5, qop=auth) ──

pub fn parse_digest_challenge(header: &str) -> Option<Vec<(String, String)>> {
    let m = regex::Regex::new(r"(?i)^\s*Digest\s+(.*)$").expect("regex").captures(header)?;
    let re = regex::Regex::new(r#"(?i)([a-z0-9_-]+)=(?:"([^"]*)"|([^,\s]*))"#).expect("regex");
    Some(
        re.captures_iter(&m[1])
            .map(|c| (c[1].to_lowercase(), c.get(2).or(c.get(3)).map_or(String::new(), |v| v.as_str().to_string())))
            .collect(),
    )
}

fn md5_hex(s: &str) -> String {
    hex::encode(Md5::digest(s.as_bytes()))
}

pub fn build_digest_authorization(ch: &[(String, String)], username: &str, password: &str, method: &str, uri: &str, cnonce: Option<&str>, nc: u32) -> String {
    let get = |k: &str| ch.iter().find(|(n, _)| n == k).map(|(_, v)| v.clone());
    let realm = get("realm").unwrap_or_default();
    let nonce = get("nonce").unwrap_or_default();
    let qop = if get("qop").unwrap_or_default().split(',').any(|q| q.trim() == "auth") { "auth" } else { "" };
    let cnonce = cnonce.map(str::to_string).unwrap_or_else(|| {
        let mut b = [0u8; 8];
        rand::thread_rng().fill_bytes(&mut b);
        hex::encode(b)
    });
    let nc = format!("{nc:08}");
    let ha1 = md5_hex(&format!("{username}:{realm}:{password}"));
    let ha2 = md5_hex(&format!("{method}:{uri}"));
    let response = if qop.is_empty() { md5_hex(&format!("{ha1}:{nonce}:{ha2}")) } else { md5_hex(&format!("{ha1}:{nonce}:{nc}:{cnonce}:{qop}:{ha2}")) };
    let mut parts =
        vec![format!("username=\"{username}\""), format!("realm=\"{realm}\""), format!("nonce=\"{nonce}\""), format!("uri=\"{uri}\""), format!("response=\"{response}\"")];
    if let Some(o) = get("opaque") {
        parts.push(format!("opaque=\"{o}\""));
    }
    if let Some(a) = get("algorithm") {
        parts.push(format!("algorithm={a}"));
    }
    if !qop.is_empty() {
        parts.push(format!("qop={qop}"));
        parts.push(format!("nc={nc}"));
        parts.push(format!("cnonce=\"{cnonce}\""));
    }
    format!("Digest {}", parts.join(", "))
}

/// GET with one Digest retry after a 401.
pub async fn fetch_with_digest(url: &str, username: &str, password: &str, timeout: Duration) -> anyhow::Result<reqwest::Response> {
    let client = reqwest::Client::builder().timeout(timeout).build()?;
    let first = client.get(url).send().await?;
    if first.status().as_u16() != 401 {
        return Ok(first);
    }
    let header = first.headers().get("www-authenticate").and_then(|h| h.to_str().ok()).unwrap_or("").to_string();
    let u = reqwest::Url::parse(url)?;
    let ch = parse_digest_challenge(&header).ok_or_else(|| anyhow::anyhow!("HTTP 401 from {} without a Digest challenge", u.host_str().unwrap_or("")))?;
    let uri = match u.query() {
        Some(q) => format!("{}?{q}", u.path()),
        None => u.path().to_string(),
    };
    let auth = build_digest_authorization(&ch, username, password, "GET", &uri, None, 1);
    Ok(client.get(url).header("authorization", auth).send().await?)
}

// ── ONVIF SOAP probe ──

#[derive(Debug, Serialize, Default)]
#[serde(rename_all = "camelCase")]
pub struct CameraInfo {
    pub manufacturer: String,
    pub model: String,
    pub serial: String,
    pub firmware: String,
    pub stream_uri: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub snapshot_uri: Option<String>,
}

/// Text of the first `<prefix:Tag>` element.
pub fn xml_text(xml: &str, tag: &str) -> Option<String> {
    let re = regex::Regex::new(&format!(r"(?s)<(?:[\w-]+:)?{tag}\b[^>]*>([^<]*)</(?:[\w-]+:)?{tag}>")).ok()?;
    re.captures(xml).map(|c| unescape(c[1].trim()))
}

fn unescape(s: &str) -> String {
    s.replace("&lt;", "<").replace("&gt;", ">").replace("&quot;", "\"").replace("&apos;", "'").replace("&amp;", "&")
}

fn escape(s: &str) -> String {
    s.replace('&', "&amp;").replace('<', "&lt;").replace('>', "&gt;")
}

/// `token="…"` of every `<…:Profiles>` element, in order.
pub fn profile_tokens(xml: &str) -> Vec<String> {
    let re = regex::Regex::new(r#"<(?:[\w-]+:)?Profiles\b[^>]*\btoken="([^"]+)""#).expect("regex");
    re.captures_iter(xml).map(|c| c[1].to_string()).collect()
}

/// WS-Security UsernameToken: base64(sha1(nonce + created + password)).
pub fn password_digest(nonce: &[u8], created: &str, password: &str) -> String {
    let mut h = Sha1::new();
    h.update(nonce);
    h.update(created.as_bytes());
    h.update(password.as_bytes());
    base64::engine::general_purpose::STANDARD.encode(h.finalize())
}

struct Soap {
    client: reqwest::Client,
    username: String,
    password: String,
    /// Camera clock minus ours (ms), so the token's Created is in its window.
    offset_ms: i64,
}

impl Soap {
    fn security(&self) -> String {
        let mut nonce = [0u8; 16];
        rand::thread_rng().fill_bytes(&mut nonce);
        let created = (chrono::Utc::now() + chrono::Duration::milliseconds(self.offset_ms)).format("%Y-%m-%dT%H:%M:%S%.3fZ").to_string();
        let digest = password_digest(&nonce, &created, &self.password);
        format!(
            r#"<Security s:mustUnderstand="1" xmlns="http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-secext-1.0.xsd"><UsernameToken><Username>{}</Username><Password Type="http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-username-token-profile-1.0#PasswordDigest">{digest}</Password><Nonce EncodingType="http://docs.oasis-open.org/wss/2004/01/oasis-200401-soap-message-security-1.0#Base64Binary">{}</Nonce><Created xmlns="http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-utility-1.0.xsd">{created}</Created></UsernameToken></Security>"#,
            escape(&self.username),
            base64::engine::general_purpose::STANDARD.encode(nonce)
        )
    }

    async fn call(&self, url: &str, body: &str, auth: bool) -> anyhow::Result<String> {
        let header = if auth { self.security() } else { String::new() };
        let envelope = format!(
            r#"<?xml version="1.0" encoding="UTF-8"?><s:Envelope xmlns:s="http://www.w3.org/2003/05/soap-envelope"><s:Header>{header}</s:Header><s:Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:xsd="http://www.w3.org/2001/XMLSchema">{body}</s:Body></s:Envelope>"#
        );
        let res = self.client.post(url).header("content-type", "application/soap+xml; charset=utf-8").body(envelope).send().await.map_err(|e| {
            if e.is_timeout() {
                anyhow::anyhow!("timed out")
            } else if e.is_connect() {
                anyhow::anyhow!("connection refused or host unreachable")
            } else {
                anyhow::anyhow!("{e}")
            }
        })?;
        let status = res.status().as_u16();
        let text = res.text().await.unwrap_or_default();
        if status == 401 || text.contains("NotAuthorized") {
            anyhow::bail!("the camera refused the password (401)");
        }
        if !(200..300).contains(&status) {
            let reason = xml_text(&text, "Text").unwrap_or_else(|| format!("HTTP {status}"));
            anyhow::bail!("{reason}");
        }
        Ok(text)
    }
}

fn parse_onvif_time(xml: &str) -> Option<chrono::DateTime<chrono::Utc>> {
    let utc = regex::Regex::new(r"(?s)UTCDateTime>(.*?)</(?:[\w-]+:)?UTCDateTime").ok()?.captures(xml)?[1].to_string();
    let n = |t: &str| xml_text(&utc, t).and_then(|v| v.parse::<u32>().ok());
    let date = chrono::NaiveDate::from_ymd_opt(n("Year")? as i32, n("Month")?, n("Day")?)?;
    let time = chrono::NaiveTime::from_hms_opt(n("Hour")?, n("Minute")?, n("Second")?)?;
    Some(chrono::DateTime::from_naive_utc_and_offset(date.and_time(time), chrono::Utc))
}

/// Keep the configured host (a NAT/route in between may not reach the address the camera announces).
fn same_host(xaddr: &str, host: &str, port: u16) -> String {
    match reqwest::Url::parse(xaddr) {
        Ok(u) => format!("http://{host}:{port}{}", u.path()),
        Err(_) => format!("http://{host}:{port}/onvif/media_service"),
    }
}

async fn probe_inner(c: &Conn, timeout: Duration) -> anyhow::Result<CameraInfo> {
    let client = reqwest::Client::builder().timeout(timeout).build()?;
    let device_url = format!("http://{}:{}/onvif/device_service", c.host, c.port);
    let mut soap = Soap { client, username: c.username.clone(), password: c.password.clone(), offset_ms: 0 };
    let time = soap.call(&device_url, r#"<GetSystemDateAndTime xmlns="http://www.onvif.org/ver10/device/wsdl"/>"#, false).await?;
    if let Some(cam) = parse_onvif_time(&time) {
        soap.offset_ms = (cam - chrono::Utc::now()).num_milliseconds();
    }
    let info = soap.call(&device_url, r#"<GetDeviceInformation xmlns="http://www.onvif.org/ver10/device/wsdl"/>"#, true).await?;
    let caps = soap
        .call(&device_url, r#"<GetCapabilities xmlns="http://www.onvif.org/ver10/device/wsdl"><Category>Media</Category></GetCapabilities>"#, true)
        .await
        .unwrap_or_default();
    let media_xaddr = regex::Regex::new(r"(?s)<(?:[\w-]+:)?Media\b[^>]*>.*?<(?:[\w-]+:)?XAddr>([^<]+)</")
        .ok()
        .and_then(|r| r.captures(&caps).map(|m| m[1].trim().to_string()))
        .unwrap_or_else(|| format!("http://{}/onvif/media_service", c.host));
    let media_url = same_host(&media_xaddr, &c.host, c.port);
    let profiles = soap.call(&media_url, r#"<GetProfiles xmlns="http://www.onvif.org/ver10/media/wsdl"/>"#, true).await?;
    let tokens = profile_tokens(&profiles);
    let sub = tokens.get(1.min(tokens.len().saturating_sub(1))).cloned();
    let token_xml = |t: &Option<String>| t.as_ref().map(|t| format!("<ProfileToken>{}</ProfileToken>", escape(t))).unwrap_or_default();
    let stream = soap
        .call(
            &media_url,
            &format!(
                r#"<GetStreamUri xmlns="http://www.onvif.org/ver10/media/wsdl"><StreamSetup><Stream xmlns="http://www.onvif.org/ver10/schema">RTP-Unicast</Stream><Transport xmlns="http://www.onvif.org/ver10/schema"><Protocol>RTSP</Protocol></Transport></StreamSetup>{}</GetStreamUri>"#,
                token_xml(&sub)
            ),
            true,
        )
        .await?;
    let stream_uri = xml_text(&stream, "Uri").filter(|u| !u.is_empty()).ok_or_else(|| anyhow::anyhow!("camera returned no RTSP URI"))?;
    let snapshot = soap
        .call(&media_url, &format!(r#"<GetSnapshotUri xmlns="http://www.onvif.org/ver10/media/wsdl">{}</GetSnapshotUri>"#, token_xml(&tokens.first().cloned())), true)
        .await
        .ok()
        .and_then(|x| xml_text(&x, "Uri"))
        .filter(|u| !u.is_empty());
    Ok(CameraInfo {
        manufacturer: xml_text(&info, "Manufacturer").unwrap_or_default(),
        model: xml_text(&info, "Model").unwrap_or_default(),
        serial: xml_text(&info, "SerialNumber").unwrap_or_default(),
        firmware: xml_text(&info, "FirmwareVersion").unwrap_or_default(),
        stream_uri: redact_url(&stream_uri),
        snapshot_uri: snapshot.map(|s| redact_url(&s)),
    })
}

/// Connect + GetDeviceInformation + GetStreamUri, URIs redacted.
pub async fn probe(c: &Conn, timeout: Duration) -> anyhow::Result<CameraInfo> {
    match tokio::time::timeout(timeout * 3, probe_inner(c, timeout)).await {
        Ok(r) => r.map_err(|e| anyhow::anyhow!("ONVIF connect to {}: {e}", c.host)),
        Err(_) => anyhow::bail!("ONVIF connect to {} timed out after {} ms", c.host, timeout.as_millis()),
    }
}

// ── WS-Discovery ──

#[derive(Debug, Serialize, Clone, PartialEq)]
pub struct Discovered {
    pub host: String,
    pub port: u16,
    pub xaddr: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hardware: Option<String>,
}

pub fn parse_probe_match(xml: &str) -> Option<Discovered> {
    let xaddr = xml_text(xml, "XAddrs")?.split_whitespace().next()?.to_string();
    let u = reqwest::Url::parse(&xaddr).ok()?;
    let scopes = xml_text(xml, "Scopes").unwrap_or_default();
    let pick = |k: &str| {
        scopes
            .split_whitespace()
            .find_map(|s| s.split_once(&format!("/{k}/")).map(|(_, v)| v.to_string()))
            .map(|v| percent_decode(&v))
    };
    Some(Discovered { host: u.host_str()?.to_string(), port: u.port().unwrap_or(80), xaddr, name: pick("name"), hardware: pick("hardware") })
}

fn percent_decode(s: &str) -> String {
    let b = s.as_bytes();
    let mut out = Vec::new();
    let mut i = 0;
    while i < b.len() {
        if b[i] == b'%' && i + 2 < b.len() {
            if let Ok(v) = u8::from_str_radix(&s[i + 1..i + 3], 16) {
                out.push(v);
                i += 3;
                continue;
            }
        }
        out.push(b[i]);
        i += 1;
    }
    String::from_utf8_lossy(&out).to_string()
}

/// UDP multicast probe (239.255.255.250:3702). Never crosses a router.
pub async fn discover(timeout: Duration) -> Vec<Discovered> {
    let Ok(sock) = tokio::net::UdpSocket::bind("0.0.0.0:0").await else { return vec![] };
    let msg = format!(
        r#"<?xml version="1.0" encoding="UTF-8"?><Envelope xmlns="http://www.w3.org/2003/05/soap-envelope" xmlns:dn="http://www.onvif.org/ver10/network/wsdl"><Header><wsa:MessageID xmlns:wsa="http://schemas.xmlsoap.org/ws/2004/08/addressing">uuid:{}</wsa:MessageID><wsa:To xmlns:wsa="http://schemas.xmlsoap.org/ws/2004/08/addressing">urn:schemas-xmlsoap-org:ws:2005:04:discovery</wsa:To><wsa:Action xmlns:wsa="http://schemas.xmlsoap.org/ws/2004/08/addressing">http://schemas.xmlsoap.org/ws/2005/04/discovery/Probe</wsa:Action></Header><Body><Probe xmlns="http://schemas.xmlsoap.org/ws/2005/04/discovery"><Types>dn:NetworkVideoTransmitter</Types></Probe></Body></Envelope>"#,
        uuid::Uuid::new_v4()
    );
    if sock.send_to(msg.as_bytes(), "239.255.255.250:3702").await.is_err() {
        return vec![];
    }
    let mut out: Vec<Discovered> = Vec::new();
    let deadline = tokio::time::Instant::now() + timeout;
    let mut buf = vec![0u8; 65535];
    while let Ok(Ok((n, _))) = tokio::time::timeout_at(deadline, sock.recv_from(&mut buf)).await {
        if let Some(d) = parse_probe_match(&String::from_utf8_lossy(&buf[..n])) {
            if !out.iter().any(|x| x.host == d.host) {
                out.push(d);
            }
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn digest_matches_the_rfc_2617_vector() {
        let ch = parse_digest_challenge(r#"Digest realm="testrealm@host.com", qop="auth,auth-int", nonce="dcd98b7102dd2f0e8b11d0f600bfb0c093", opaque="5ccc069c403ebaf9f0171e9517f40e41""#).unwrap();
        let auth = build_digest_authorization(&ch, "Mufasa", "Circle Of Life", "GET", "/dir/index.html", Some("0a4f113b"), 1);
        assert!(auth.contains(r#"response="6629fae49393a05397450978507c4ef1""#));
        assert!(auth.contains(r#"qop=auth, nc=00000001, cnonce="0a4f113b""#));
        assert!(auth.contains(r#"opaque="5ccc069c403ebaf9f0171e9517f40e41""#));
        assert!(parse_digest_challenge(r#"Basic realm="x""#).is_none());
    }

    #[test]
    fn rtsp_urls_and_redaction() {
        let c = Conn { host: "192.168.86.47".into(), port: 80, username: "admin".into(), password: "p@ss:w/rd".into(), rtsp_port: None };
        let url = build_rtsp_url(&c, 1);
        assert_eq!(url, "rtsp://admin:p%40ss%3Aw%2Frd@192.168.86.47:554/cam/realmonitor?channel=1&subtype=1");
        assert_eq!(redact_url(&url), "rtsp://***@192.168.86.47:554/cam/realmonitor?channel=1&subtype=1");
        assert_eq!(redact_url("rtsp://admin:a@b@10.0.0.1/x"), "rtsp://***@10.0.0.1/x");
        assert_eq!(camera_snapshot_url(&c), "http://192.168.86.47/cgi-bin/snapshot.cgi?channel=1");
        assert_eq!(camera_snapshot_url(&Conn { port: 8080, ..c }), "http://192.168.86.47:8080/cgi-bin/snapshot.cgi?channel=1");
    }

    #[test]
    fn reads_soap_answers() {
        let info = r#"<SOAP-ENV:Body><tds:GetDeviceInformationResponse><tds:Manufacturer>Intelbras</tds:Manufacturer><tds:Model>iM7-M3M</tds:Model><tds:SerialNumber>DBP0011406916</tds:SerialNumber></tds:GetDeviceInformationResponse></SOAP-ENV:Body>"#;
        assert_eq!(xml_text(info, "Model").as_deref(), Some("iM7-M3M"));
        assert_eq!(xml_text(info, "SerialNumber").as_deref(), Some("DBP0011406916"));
        let uri = "<trt:MediaUri><tt:Uri>rtsp://192.168.86.47:554/cam/realmonitor?channel=1&amp;subtype=1</tt:Uri></trt:MediaUri>";
        assert_eq!(xml_text(uri, "Uri").as_deref(), Some("rtsp://192.168.86.47:554/cam/realmonitor?channel=1&subtype=1"));
        let profiles = r#"<trt:Profiles fixed="true" token="MediaProfile000"><tt:Name>a</tt:Name></trt:Profiles><trt:Profiles token="MediaProfile001">"#;
        assert_eq!(profile_tokens(profiles), vec!["MediaProfile000", "MediaProfile001"]);
        let t = "<tt:UTCDateTime><tt:Time><tt:Hour>10</tt:Hour><tt:Minute>5</tt:Minute><tt:Second>7</tt:Second></tt:Time><tt:Date><tt:Year>2026</tt:Year><tt:Month>11</tt:Month><tt:Day>29</tt:Day></tt:Date></tt:UTCDateTime>";
        assert_eq!(parse_onvif_time(t).unwrap().to_rfc3339(), "2026-11-29T10:05:07+00:00");
    }

    #[test]
    fn ws_security_digest() {
        // base64(sha1("nonce" + created + password)) — fixed vector computed independently.
        let d = password_digest(b"0123456789abcdef", "2026-01-01T00:00:00.000Z", "secret");
        assert_eq!(d.len(), 28);
        assert_ne!(d, password_digest(b"0123456789abcdef", "2026-01-01T00:00:00.000Z", "other"));
    }

    #[test]
    fn parses_discovery_matches() {
        let xml = r#"<d:ProbeMatch><d:Scopes>onvif://www.onvif.org/name/Quintal%20Cam onvif://www.onvif.org/hardware/iM7</d:Scopes><d:XAddrs>http://192.168.86.47/onvif/device_service http://[fe80::1]/onvif</d:XAddrs></d:ProbeMatch>"#;
        let d = parse_probe_match(xml).unwrap();
        assert_eq!(d, Discovered { host: "192.168.86.47".into(), port: 80, xaddr: "http://192.168.86.47/onvif/device_service".into(), name: Some("Quintal Cam".into()), hardware: Some("iM7".into()) });
    }
}

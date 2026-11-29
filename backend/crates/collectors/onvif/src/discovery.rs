//! WS-Discovery on the local subnet (UDP multicast 239.255.255.250:3702).
//! Best effort: multicast never crosses a router or a Tailscale subnet route,
//! so this only finds cameras on the server's own network.

use std::time::Duration;

use crate::rtsp::DEFAULT_ONVIF_PORT;
use crate::xml;

#[derive(Debug, Clone, PartialEq)]
pub struct DiscoveredCamera {
    pub host: String,
    pub port: u16,
    pub xaddr: String,
    pub name: Option<String>,
    pub hardware: Option<String>,
}

pub fn probe_message(message_id: &str) -> String {
    format!(
        concat!(
            r#"<?xml version="1.0" encoding="UTF-8"?>"#,
            r#"<s:Envelope xmlns:s="http://www.w3.org/2003/05/soap-envelope" xmlns:a="http://schemas.xmlsoap.org/ws/2004/08/addressing">"#,
            r#"<s:Header><a:Action s:mustUnderstand="1">http://schemas.xmlsoap.org/ws/2005/04/discovery/Probe</a:Action>"#,
            r#"<a:MessageID>uuid:{}</a:MessageID><a:ReplyTo><a:Address>http://schemas.xmlsoap.org/ws/2004/08/addressing/role/anonymous</a:Address></a:ReplyTo>"#,
            r#"<a:To s:mustUnderstand="1">urn:schemas-xmlsoap-org:ws:2005:04:discovery</a:To></s:Header>"#,
            r#"<s:Body><Probe xmlns="http://schemas.xmlsoap.org/ws/2005/04/discovery"><d:Types xmlns:d="http://schemas.xmlsoap.org/ws/2005/04/discovery" xmlns:dp0="http://www.onvif.org/ver10/network/wsdl">dp0:NetworkVideoTransmitter</d:Types></Probe></s:Body></s:Envelope>"#
        ),
        message_id
    )
}

fn percent_decode(s: &str) -> String {
    let b = s.as_bytes();
    let mut out = vec![];
    let mut i = 0;
    while i < b.len() {
        if b[i] == b'%' && i + 2 < b.len() {
            if let Some(v) = std::str::from_utf8(&b[i + 1..i + 3]).ok().and_then(|h| u8::from_str_radix(h, 16).ok()) {
                out.push(v);
                i += 3;
                continue;
            }
        }
        out.push(b[i]);
        i += 1;
    }
    String::from_utf8_lossy(&out).into_owned()
}

/// One ProbeMatch answer → a camera (None when it has no usable address).
pub fn parse_probe_match(answer: &str) -> Option<DiscoveredCamera> {
    let m = xml::first(answer, "ProbeMatch")?;
    let xaddr = xml::text(m.inner, "XAddrs")?.split_whitespace().next()?.to_string();
    let u = url::Url::parse(&xaddr).ok()?;
    let scopes = xml::text(m.inner, "Scopes").unwrap_or_default();
    let pick = |k: &str| {
        let key = format!("/{k}/");
        scopes.split_whitespace().find(|s| s.contains(&key)).and_then(|s| s.split(&key).nth(1)).map(percent_decode)
    };
    Some(DiscoveredCamera {
        host: u.host_str()?.to_string(),
        port: u.port().unwrap_or(DEFAULT_ONVIF_PORT),
        xaddr,
        name: pick("name"),
        hardware: pick("hardware"),
    })
}

/// Sends a Probe and collects answers for `timeout`. Errors yield an empty list.
pub async fn discover(timeout: Duration) -> Vec<DiscoveredCamera> {
    let Ok(sock) = tokio::net::UdpSocket::bind("0.0.0.0:0").await else { return vec![] };
    let id = uuid_like();
    if sock.send_to(probe_message(&id).as_bytes(), "239.255.255.250:3702").await.is_err() {
        return vec![];
    }
    let mut out: Vec<DiscoveredCamera> = vec![];
    let deadline = tokio::time::Instant::now() + timeout;
    let mut buf = vec![0u8; 65535];
    loop {
        let Ok(Ok((n, _))) = tokio::time::timeout_at(deadline, sock.recv_from(&mut buf)).await else { break };
        let text = String::from_utf8_lossy(&buf[..n]);
        if let Some(c) = parse_probe_match(&text) {
            if !out.iter().any(|o| o.xaddr == c.xaddr) {
                out.push(c);
            }
        }
    }
    out
}

fn uuid_like() -> String {
    use rand::RngCore;
    let mut b = [0u8; 16];
    rand::thread_rng().fill_bytes(&mut b);
    let h = hex::encode(b);
    format!("{}-{}-{}-{}-{}", &h[..8], &h[8..12], &h[12..16], &h[16..20], &h[20..])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_a_probe_match() {
        let a = r#"<SOAP-ENV:Envelope><SOAP-ENV:Body><d:ProbeMatches><d:ProbeMatch><a:EndpointReference><a:Address>urn:uuid:x</a:Address></a:EndpointReference><d:Types>dn:NetworkVideoTransmitter</d:Types><d:Scopes>onvif://www.onvif.org/type/video_encoder onvif://www.onvif.org/name/Mibo%20iM7 onvif://www.onvif.org/hardware/iM7-M3M</d:Scopes><d:XAddrs>http://192.168.86.47/onvif/device_service http://[fe80::1]/onvif/device_service</d:XAddrs></d:ProbeMatch></d:ProbeMatches></SOAP-ENV:Body></SOAP-ENV:Envelope>"#;
        let c = parse_probe_match(a).unwrap();
        assert_eq!(c.host, "192.168.86.47");
        assert_eq!(c.port, 80);
        assert_eq!(c.xaddr, "http://192.168.86.47/onvif/device_service");
        assert_eq!(c.name.as_deref(), Some("Mibo iM7"));
        assert_eq!(c.hardware.as_deref(), Some("iM7-M3M"));
        assert!(parse_probe_match("<x/>").is_none());
        assert!(probe_message("abc").contains("uuid:abc"));
    }
}

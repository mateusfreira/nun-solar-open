//! Minimal HTTP Digest (RFC 2617, MD5, qop=auth) GET: enough for the camera
//! JPEG endpoint (`/cgi-bin/snapshot.cgi`) and the ONVIF snapshot URI.

use std::collections::HashMap;
use std::time::Duration;

use md5::{Digest, Md5};
use rand::RngCore;

fn md5_hex(s: &str) -> String {
    hex::encode(Md5::digest(s.as_bytes()))
}

/// Parses a `WWW-Authenticate: Digest …` header into lowercase keys.
pub fn parse_digest_challenge(header: &str) -> Option<HashMap<String, String>> {
    let t = header.trim_start();
    if t.len() < 7 || !t[..6].eq_ignore_ascii_case("digest") || !t[6..].starts_with(char::is_whitespace) {
        return None;
    }
    let s = t[6..].trim_start();
    let mut out = HashMap::new();
    let b = s.as_bytes();
    let mut i = 0;
    while i < b.len() {
        while i < b.len() && (b[i] == b',' || b[i].is_ascii_whitespace()) {
            i += 1;
        }
        let ks = i;
        while i < b.len() && (b[i].is_ascii_alphanumeric() || b[i] == b'_' || b[i] == b'-') {
            i += 1;
        }
        let key = s[ks..i].to_ascii_lowercase();
        if i >= b.len() || b[i] != b'=' {
            // skip garbage up to the next comma
            while i < b.len() && b[i] != b',' {
                i += 1;
            }
            continue;
        }
        i += 1;
        let value = if i < b.len() && b[i] == b'"' {
            i += 1;
            let vs = i;
            while i < b.len() && b[i] != b'"' {
                i += 1;
            }
            let v = s[vs..i].to_string();
            i += 1;
            v
        } else {
            let vs = i;
            while i < b.len() && b[i] != b',' && !b[i].is_ascii_whitespace() {
                i += 1;
            }
            s[vs..i].to_string()
        };
        if !key.is_empty() {
            out.insert(key, value);
        }
    }
    Some(out)
}

pub struct DigestParams<'a> {
    pub username: &'a str,
    pub password: &'a str,
    pub method: &'a str,
    pub uri: &'a str,
    pub cnonce: Option<&'a str>,
    pub nc: u32,
}

pub fn build_digest_authorization(ch: &HashMap<String, String>, p: &DigestParams<'_>) -> String {
    let get = |k: &str| ch.get(k).cloned().unwrap_or_default();
    let realm = get("realm");
    let nonce = get("nonce");
    let qop = if get("qop").split(',').map(str::trim).any(|q| q == "auth") { "auth" } else { "" };
    let cnonce = p.cnonce.map(str::to_string).unwrap_or_else(|| {
        let mut b = [0u8; 8];
        rand::thread_rng().fill_bytes(&mut b);
        hex::encode(b)
    });
    let nc = format!("{:08}", p.nc);
    let ha1 = md5_hex(&format!("{}:{}:{}", p.username, realm, p.password));
    let ha2 = md5_hex(&format!("{}:{}", p.method, p.uri));
    let response = if qop.is_empty() {
        md5_hex(&format!("{ha1}:{nonce}:{ha2}"))
    } else {
        md5_hex(&format!("{ha1}:{nonce}:{nc}:{cnonce}:{qop}:{ha2}"))
    };
    let mut parts = vec![
        format!("username=\"{}\"", p.username),
        format!("realm=\"{realm}\""),
        format!("nonce=\"{nonce}\""),
        format!("uri=\"{}\"", p.uri),
        format!("response=\"{response}\""),
    ];
    if let Some(o) = ch.get("opaque").filter(|o| !o.is_empty()) {
        parts.push(format!("opaque=\"{o}\""));
    }
    if let Some(a) = ch.get("algorithm").filter(|a| !a.is_empty()) {
        parts.push(format!("algorithm={a}"));
    }
    if !qop.is_empty() {
        parts.push(format!("qop={qop}"));
        parts.push(format!("nc={nc}"));
        parts.push(format!("cnonce=\"{cnonce}\""));
    }
    format!("Digest {}", parts.join(", "))
}

/// GET with Digest auth: tries once without credentials, answers a 401 Digest challenge.
pub async fn fetch_with_digest(
    http: &reqwest::Client,
    url: &str,
    username: &str,
    password: &str,
    timeout: Duration,
) -> anyhow::Result<reqwest::Response> {
    let first = http.get(url).timeout(timeout).send().await?;
    if first.status().as_u16() != 401 {
        return Ok(first);
    }
    let header = first.headers().get("www-authenticate").and_then(|v| v.to_str().ok()).unwrap_or("").to_string();
    drop(first);
    let u = url::Url::parse(url)?;
    let Some(ch) = parse_digest_challenge(&header) else {
        anyhow::bail!("HTTP 401 from {} without a Digest challenge", u.host_str().unwrap_or(""));
    };
    let uri = match u.query() {
        Some(q) => format!("{}?{}", u.path(), q),
        None => u.path().to_string(),
    };
    let auth = build_digest_authorization(&ch, &DigestParams { username, password, method: "GET", uri: &uri, cnonce: None, nc: 1 });
    Ok(http.get(url).header("authorization", auth).timeout(timeout).send().await?)
}

#[cfg(test)]
mod tests {
    use super::*;
    use tokio::io::{AsyncReadExt, AsyncWriteExt};

    #[test]
    fn parses_the_challenge_and_signs_the_request_rfc2617_vector() {
        let ch = parse_digest_challenge(
            "Digest realm=\"testrealm@host.com\", qop=\"auth,auth-int\", nonce=\"dcd98b7102dd2f0e8b11d0f600bfb0c093\", opaque=\"5ccc069c403ebaf9f0171e9517f40e41\"",
        )
        .unwrap();
        assert_eq!(ch["realm"], "testrealm@host.com");
        assert_eq!(ch["nonce"], "dcd98b7102dd2f0e8b11d0f600bfb0c093");
        let auth = build_digest_authorization(
            &ch,
            &DigestParams { username: "Mufasa", password: "Circle Of Life", method: "GET", uri: "/dir/index.html", cnonce: Some("0a4f113b"), nc: 1 },
        );
        assert!(auth.contains("response=\"6629fae49393a05397450978507c4ef1\""), "{auth}");
        assert!(auth.contains("qop=auth, nc=00000001, cnonce=\"0a4f113b\""));
        assert!(auth.contains("opaque=\"5ccc069c403ebaf9f0171e9517f40e41\""));
        assert!(parse_digest_challenge("Basic realm=\"x\"").is_none());
    }

    #[tokio::test]
    async fn retries_once_with_the_authorization_header_after_a_401() {
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = listener.local_addr().unwrap().port();
        let server = tokio::spawn(async move {
            let mut auths: Vec<Option<String>> = vec![];
            for i in 0..2 {
                let (mut s, _) = listener.accept().await.unwrap();
                let mut buf = vec![0u8; 4096];
                let n = s.read(&mut buf).await.unwrap();
                let req = String::from_utf8_lossy(&buf[..n]).to_string();
                auths.push(req.lines().find_map(|l| l.strip_prefix("authorization: ").map(str::to_string)));
                let resp = if i == 0 {
                    "HTTP/1.1 401 Unauthorized\r\nwww-authenticate: Digest realm=\"Login to 88EE\", nonce=\"abc\", qop=\"auth\"\r\ncontent-length: 0\r\nconnection: close\r\n\r\n".to_string()
                } else {
                    "HTTP/1.1 200 OK\r\ncontent-type: image/jpeg\r\ncontent-length: 3\r\nconnection: close\r\n\r\njpg".to_string()
                };
                s.write_all(resp.as_bytes()).await.unwrap();
            }
            auths
        });
        let http = reqwest::Client::new();
        let url = format!("http://127.0.0.1:{port}/cgi-bin/snapshot.cgi?channel=1");
        let res = fetch_with_digest(&http, &url, "admin", "pw", Duration::from_secs(5)).await.unwrap();
        assert_eq!(res.status().as_u16(), 200);
        let auths = server.await.unwrap();
        assert_eq!(auths.len(), 2);
        assert!(auths[0].is_none());
        let a = auths[1].clone().unwrap();
        assert!(a.starts_with("Digest username=\"admin\", realm=\"Login to 88EE\", nonce=\"abc\", uri=\"/cgi-bin/snapshot.cgi?channel=1\", response=\""), "{a}");
        let tail = a.split("response=\"").nth(1).unwrap();
        let (resp, rest) = tail.split_at(32);
        assert!(resp.chars().all(|c| c.is_ascii_hexdigit()));
        assert!(rest.starts_with("\", qop=auth, nc=00000001, cnonce=\""));
        assert_eq!(rest.trim_start_matches("\", qop=auth, nc=00000001, cnonce=\"").trim_end_matches('"').len(), 16);
    }
}

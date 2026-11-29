//! RTSP URL helpers for Intelbras Mibo (Dahua-style) cameras.

pub const DEFAULT_ONVIF_PORT: u16 = 80;
pub const DEFAULT_RTSP_PORT: u16 = 554;

/// `encodeURIComponent`.
pub fn encode_component(s: &str) -> String {
    let mut out = String::new();
    for b in s.bytes() {
        let c = b as char;
        if c.is_ascii_alphanumeric() || "-_.!~*'()".contains(c) {
            out.push(c);
        } else {
            out.push_str(&format!("%{b:02X}"));
        }
    }
    out
}

/// Dahua-style RTSP URL used by Intelbras Mibo cameras (iM3/iM4/iM5/iM7):
/// subtype 0 = main stream, 1 = sub stream.
pub fn build_rtsp_url(host: &str, username: &str, password: &str, rtsp_port: Option<u16>, subtype: u8) -> String {
    let user = encode_component(if username.is_empty() { "admin" } else { username });
    let pass = encode_component(password);
    let port = rtsp_port.unwrap_or(DEFAULT_RTSP_PORT);
    format!("rtsp://{user}:{pass}@{host}:{port}/cam/realmonitor?channel=1&subtype={subtype}")
}

/// Replaces the user:password part of any URL with `***` so it can be logged or shown.
/// Greedy up to the last '@' before the path: camera URIs may carry an unencoded '@' in the password.
pub fn redact_url(url: &str) -> String {
    let Some(scheme_end) = url.find("://") else { return url.to_string() };
    let scheme = &url[..scheme_end];
    let valid_scheme = scheme.chars().next().map_or(false, |c| c.is_ascii_alphabetic())
        && scheme.chars().all(|c| c.is_ascii_alphanumeric() || "+.-".contains(c));
    if !valid_scheme {
        return url.to_string();
    }
    let rest = &url[scheme_end + 3..];
    let authority_end = rest.find('/').unwrap_or(rest.len());
    let authority = &rest[..authority_end];
    match authority.rfind('@') {
        Some(at) => format!("{}://***@{}", scheme, &rest[at + 1..]),
        None => url.to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn builds_the_dahua_style_urls_for_main_and_sub_streams() {
        assert_eq!(
            build_rtsp_url("192.168.86.47", "admin", "p@ss word", None, 0),
            "rtsp://admin:p%40ss%20word@192.168.86.47:554/cam/realmonitor?channel=1&subtype=0"
        );
        assert_eq!(
            build_rtsp_url("192.168.86.47", "admin", "p@ss word", Some(8554), 1),
            "rtsp://admin:p%40ss%20word@192.168.86.47:8554/cam/realmonitor?channel=1&subtype=1"
        );
    }

    #[test]
    fn redacts_the_credentials_and_leaves_everything_else() {
        assert_eq!(
            redact_url("rtsp://admin:secret@192.168.86.47:554/cam/realmonitor?channel=1&subtype=0"),
            "rtsp://***@192.168.86.47:554/cam/realmonitor?channel=1&subtype=0"
        );
        assert_eq!(redact_url("http://192.168.86.47/cgi-bin/snapshot.cgi?channel=1"), "http://192.168.86.47/cgi-bin/snapshot.cgi?channel=1");
        assert!(!redact_url("rtsp://admin:s@cret@host/x").contains("cret"));
    }
}

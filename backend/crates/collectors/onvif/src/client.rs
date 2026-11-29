//! ONVIF SOAP client: WS-Security UsernameToken (password digest), device
//! information, capabilities, media profiles/URIs and the events pull point.
//! Service addresses announced by the camera keep the configured host and
//! port (cameras announce their own LAN address, which a NAT/route breaks).

use std::sync::Mutex;
use std::time::Duration;

use base64::Engine;
use rand::RngCore;
use sha1::{Digest, Sha1};

use crate::digest::{build_digest_authorization, parse_digest_challenge, DigestParams};
use crate::event_map::{notifications, Notification};
use crate::rtsp::DEFAULT_ONVIF_PORT;
use crate::xml;

const NS_DEVICE: &str = "http://www.onvif.org/ver10/device/wsdl";
const NS_MEDIA: &str = "http://www.onvif.org/ver10/media/wsdl";
const NS_EVENTS: &str = "http://www.onvif.org/ver10/events/wsdl";

#[derive(Debug, Clone, PartialEq)]
pub struct OnvifConn {
    pub host: String,
    pub port: u16,
    pub username: String,
    pub password: String,
}

#[derive(Debug, Clone, Default, PartialEq)]
pub struct DeviceInformation {
    pub manufacturer: String,
    pub model: String,
    pub firmware_version: String,
    pub serial_number: String,
    pub hardware_id: String,
}

#[derive(Default)]
struct State {
    /// camera clock − our clock, ms (the UsernameToken `Created` must match the camera's time).
    time_offset_ms: i64,
    media_url: Option<String>,
    events_url: Option<String>,
    profiles: Vec<String>,
}

pub struct OnvifClient {
    pub conn: OnvifConn,
    http: reqwest::Client,
    state: Mutex<State>,
}

/// `PasswordDigest = Base64(SHA-1(nonce + created + password))`.
pub fn password_digest(nonce: &[u8], created: &str, password: &str) -> String {
    let mut h = Sha1::new();
    h.update(nonce);
    h.update(created.as_bytes());
    h.update(password.as_bytes());
    base64::engine::general_purpose::STANDARD.encode(h.finalize())
}

pub fn security_header(username: &str, password: &str, nonce: &[u8], created: &str) -> String {
    let b64 = base64::engine::general_purpose::STANDARD;
    format!(
        concat!(
            r#"<Security s:mustUnderstand="1" xmlns="http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-secext-1.0.xsd">"#,
            r#"<UsernameToken><Username>{}</Username>"#,
            r#"<Password Type="http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-username-token-profile-1.0#PasswordDigest">{}</Password>"#,
            r#"<Nonce EncodingType="http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-soap-message-security-1.0#Base64Binary">{}</Nonce>"#,
            r#"<Created xmlns="http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-utility-1.0.xsd">{}</Created>"#,
            r#"</UsernameToken></Security>"#
        ),
        xml::escape(username),
        password_digest(nonce, created, password),
        b64.encode(nonce),
        created
    )
}

pub fn envelope(header: &str, body: &str) -> String {
    format!(
        concat!(
            r#"<?xml version="1.0" encoding="UTF-8"?>"#,
            r#"<s:Envelope xmlns:s="http://www.w3.org/2003/05/soap-envelope" xmlns:a="http://www.w3.org/2005/08/addressing">"#,
            r#"<s:Header>{}</s:Header><s:Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:xsd="http://www.w3.org/2001/XMLSchema">{}</s:Body></s:Envelope>"#
        ),
        header, body
    )
}

/// The SOAP fault text of an answer, if it is one.
pub fn fault(xml_text: &str) -> Option<String> {
    let f = xml::first(xml_text, "Fault")?;
    let reason = xml::text(f.inner, "Text").or_else(|| xml::text(f.inner, "faultstring"));
    let sub = xml::first(f.inner, "Subcode").and_then(|s| xml::text(s.inner, "Value"));
    Some(match (reason, sub) {
        (Some(r), Some(s)) => format!("{r} ({s})"),
        (Some(r), None) => r,
        (None, Some(s)) => s,
        (None, None) => "SOAP fault".into(),
    })
}

/// Keeps the configured host:port, takes path and query from the announced address.
pub fn preserve_address(announced: &str, host: &str, port: u16) -> String {
    match url::Url::parse(announced) {
        Ok(u) => {
            let q = u.query().map(|q| format!("?{q}")).unwrap_or_default();
            let hp = if port == 80 { host.to_string() } else { format!("{host}:{port}") };
            format!("http://{hp}{}{q}", u.path())
        }
        Err(_) => announced.to_string(),
    }
}

fn parse_utc_datetime(resp: &str) -> Option<i64> {
    let utc = xml::first(resp, "UTCDateTime")?;
    let n = |scope: &str, tag: &str| xml::text(scope, tag).and_then(|v| v.parse::<u32>().ok());
    let date = xml::first(utc.inner, "Date")?;
    let time = xml::first(utc.inner, "Time")?;
    let d = chrono::NaiveDate::from_ymd_opt(n(date.inner, "Year")? as i32, n(date.inner, "Month")?, n(date.inner, "Day")?)?;
    let t = d.and_hms_opt(n(time.inner, "Hour")?, n(time.inner, "Minute")?, n(time.inner, "Second")?)?;
    Some(t.and_utc().timestamp_millis())
}

impl OnvifClient {
    pub fn new(conn: OnvifConn) -> Self {
        // PullMessages blocks up to its own timeout (30 s): the HTTP deadline must be longer.
        let http = reqwest::Client::builder().timeout(Duration::from_secs(45)).build().expect("http client");
        OnvifClient { conn, http, state: Mutex::new(State::default()) }
    }

    pub fn device_url(&self) -> String {
        let p = self.conn.port;
        if p == DEFAULT_ONVIF_PORT {
            format!("http://{}/onvif/device_service", self.conn.host)
        } else {
            format!("http://{}:{p}/onvif/device_service", self.conn.host)
        }
    }

    fn created(&self) -> String {
        let off = self.state.lock().unwrap().time_offset_ms;
        let t = chrono::Utc::now() + chrono::Duration::milliseconds(off);
        t.format("%Y-%m-%dT%H:%M:%S%.3fZ").to_string()
    }

    fn header(&self, extra: &str) -> String {
        let mut nonce = [0u8; 16];
        rand::thread_rng().fill_bytes(&mut nonce);
        let sec = if self.conn.username.is_empty() { String::new() } else { security_header(&self.conn.username, &self.conn.password, &nonce, &self.created()) };
        format!("{extra}{sec}")
    }

    /// POSTs a SOAP request. HTTP Digest is answered when the camera asks for it.
    async fn call(&self, url: &str, action: &str, header: &str, body: &str, auth: bool, timeout: Duration) -> anyhow::Result<String> {
        let hdr = if auth { self.header(header) } else { header.to_string() };
        let env = envelope(&hdr, body);
        let ctype = format!("application/soap+xml; charset=utf-8; action=\"{action}\"");
        let send = |authz: Option<String>| {
            let mut r = self.http.post(url).header("content-type", ctype.clone()).body(env.clone()).timeout(timeout);
            if let Some(a) = authz {
                r = r.header("authorization", a);
            }
            r.send()
        };
        let mut res = send(None).await?;
        if res.status().as_u16() == 401 {
            let challenge = res.headers().get("www-authenticate").and_then(|v| v.to_str().ok()).and_then(parse_digest_challenge);
            if let Some(ch) = challenge {
                let u = url::Url::parse(url)?;
                let uri = u.path().to_string();
                let a = build_digest_authorization(
                    &ch,
                    &DigestParams { username: &self.conn.username, password: &self.conn.password, method: "POST", uri: &uri, cnonce: None, nc: 1 },
                );
                res = send(Some(a)).await?;
                if res.status().as_u16() == 401 {
                    anyhow::bail!("Digest authentication failed 401");
                }
            }
        }
        let status = res.status();
        let text = res.text().await?;
        if let Some(f) = fault(&text) {
            anyhow::bail!("ONVIF {}: {f}", action.rsplit('/').next().unwrap_or(action));
        }
        if !status.is_success() {
            anyhow::bail!("ONVIF {} HTTP {}", action.rsplit('/').next().unwrap_or(action), status.as_u16());
        }
        Ok(text)
    }

    /// Camera clock (unauthenticated): also sets the WS-Security time offset.
    pub async fn system_date_and_time(&self) -> anyhow::Result<i64> {
        let resp = self
            .call(&self.device_url(), &format!("{NS_DEVICE}/GetSystemDateAndTime"), "", &format!(r#"<GetSystemDateAndTime xmlns="{NS_DEVICE}"/>"#), false, Duration::from_secs(15))
            .await?;
        let cam = parse_utc_datetime(&resp).unwrap_or_else(nunsolar_core::now_ms);
        self.state.lock().unwrap().time_offset_ms = cam - nunsolar_core::now_ms();
        Ok(cam)
    }

    /// What the `onvif` library's `connect()` does: clock, capabilities, profiles.
    pub async fn connect(&self) -> anyhow::Result<()> {
        self.system_date_and_time().await?;
        let caps = self
            .call(
                &self.device_url(),
                &format!("{NS_DEVICE}/GetCapabilities"),
                "",
                &format!(r#"<GetCapabilities xmlns="{NS_DEVICE}"><Category>All</Category></GetCapabilities>"#),
                true,
                Duration::from_secs(15),
            )
            .await?;
        let xaddr = |svc: &str| xml::first(&caps, svc).and_then(|e| xml::text(e.inner, "XAddr")).filter(|x| !x.is_empty());
        let media = xaddr("Media").map(|x| preserve_address(&x, &self.conn.host, self.conn.port));
        let events = xaddr("Events").map(|x| preserve_address(&x, &self.conn.host, self.conn.port));
        {
            let mut st = self.state.lock().unwrap();
            st.media_url = media.clone();
            st.events_url = events;
        }
        if let Some(m) = media {
            let resp = self.call(&m, &format!("{NS_MEDIA}/GetProfiles"), "", &format!(r#"<GetProfiles xmlns="{NS_MEDIA}"/>"#), true, Duration::from_secs(15)).await?;
            let profiles: Vec<String> = xml::elements(&resp, "Profiles").iter().filter_map(|p| xml::attr(p.attrs, "token")).collect();
            self.state.lock().unwrap().profiles = profiles;
        }
        Ok(())
    }

    pub async fn device_information(&self) -> anyhow::Result<DeviceInformation> {
        let r = self
            .call(&self.device_url(), &format!("{NS_DEVICE}/GetDeviceInformation"), "", &format!(r#"<GetDeviceInformation xmlns="{NS_DEVICE}"/>"#), true, Duration::from_secs(15))
            .await?;
        let t = |k: &str| xml::text(&r, k).unwrap_or_default();
        Ok(DeviceInformation {
            manufacturer: t("Manufacturer"),
            model: t("Model"),
            firmware_version: t("FirmwareVersion"),
            serial_number: t("SerialNumber"),
            hardware_id: t("HardwareId"),
        })
    }

    fn profile_token(&self, sub: bool) -> Option<String> {
        let st = self.state.lock().unwrap();
        if st.profiles.is_empty() {
            return None;
        }
        let idx = if sub { 1.min(st.profiles.len() - 1) } else { 0 };
        st.profiles.get(idx).cloned()
    }

    fn media_url(&self) -> String {
        self.state.lock().unwrap().media_url.clone().unwrap_or_else(|| self.device_url())
    }

    /// RTSP URI of the main or sub profile.
    pub async fn stream_uri(&self, sub: bool) -> anyhow::Result<String> {
        let token = self.profile_token(sub).map(|t| format!("<ProfileToken>{}</ProfileToken>", xml::escape(&t))).unwrap_or_default();
        let body = format!(
            r#"<GetStreamUri xmlns="{NS_MEDIA}"><StreamSetup><Stream xmlns="http://www.onvif.org/ver10/schema">RTP-Unicast</Stream><Transport xmlns="http://www.onvif.org/ver10/schema"><Protocol>RTSP</Protocol></Transport></StreamSetup>{token}</GetStreamUri>"#
        );
        let r = self.call(&self.media_url(), &format!("{NS_MEDIA}/GetStreamUri"), "", &body, true, Duration::from_secs(15)).await?;
        xml::text(&r, "Uri").filter(|u| !u.is_empty()).ok_or_else(|| anyhow::anyhow!("camera returned no RTSP URI"))
    }

    pub async fn snapshot_uri(&self) -> Option<String> {
        let token = self.profile_token(false).map(|t| format!("<ProfileToken>{}</ProfileToken>", xml::escape(&t))).unwrap_or_default();
        let body = format!(r#"<GetSnapshotUri xmlns="{NS_MEDIA}">{token}</GetSnapshotUri>"#);
        let r = self.call(&self.media_url(), &format!("{NS_MEDIA}/GetSnapshotUri"), "", &body, true, Duration::from_secs(15)).await.ok()?;
        xml::text(&r, "Uri").filter(|u| !u.is_empty())
    }

    fn wsa(action: &str, to: &str) -> String {
        format!(r#"<a:Action>{action}</a:Action><a:To>{}</a:To>"#, xml::escape(to))
    }

    /// CreatePullPointSubscription → the subscription address.
    pub async fn create_pull_point(&self) -> anyhow::Result<String> {
        let url = self.state.lock().unwrap().events_url.clone().ok_or_else(|| anyhow::anyhow!("camera has no events service"))?;
        let action = format!("{NS_EVENTS}/EventPortType/CreatePullPointSubscriptionRequest");
        let body = format!(r#"<CreatePullPointSubscription xmlns="{NS_EVENTS}"><InitialTerminationTime>PT120S</InitialTerminationTime></CreatePullPointSubscription>"#);
        let r = self.call(&url, &action, &Self::wsa(&action, &url), &body, true, Duration::from_secs(15)).await?;
        let addr = xml::first(&r, "SubscriptionReference").and_then(|s| xml::text(s.inner, "Address")).ok_or_else(|| anyhow::anyhow!("no pull point address"))?;
        Ok(preserve_address(&addr, &self.conn.host, self.conn.port))
    }

    pub async fn pull_messages(&self, subscription: &str) -> anyhow::Result<Vec<Notification>> {
        let action = format!("{NS_EVENTS}/PullPointSubscription/PullMessagesRequest");
        let body = format!(r#"<PullMessages xmlns="{NS_EVENTS}"><Timeout>PT30S</Timeout><MessageLimit>10</MessageLimit></PullMessages>"#);
        let r = self.call(subscription, &action, &Self::wsa(&action, subscription), &body, true, Duration::from_secs(45)).await?;
        Ok(notifications(&r))
    }

    pub async fn renew(&self, subscription: &str) -> anyhow::Result<()> {
        let action = "http://docs.oasis-open.org/wsn/bw-2/SubscriptionManager/RenewRequest";
        let body = r#"<Renew xmlns="http://docs.oasis-open.org/wsn/b-2"><TerminationTime>PT120S</TerminationTime></Renew>"#;
        self.call(subscription, action, &Self::wsa(action, subscription), body, true, Duration::from_secs(15)).await.map(|_| ())
    }

    pub async fn unsubscribe(&self, subscription: &str) -> anyhow::Result<()> {
        let action = "http://docs.oasis-open.org/wsn/bw-2/SubscriptionManager/UnsubscribeRequest";
        let body = r#"<Unsubscribe xmlns="http://docs.oasis-open.org/wsn/b-2"/>"#;
        self.call(subscription, action, &Self::wsa(action, subscription), body, true, Duration::from_secs(5)).await.map(|_| ())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn password_digest_matches_the_ws_security_formula() {
        // Known vector: base64(sha1(nonce + created + password))
        let nonce = base64::engine::general_purpose::STANDARD.decode("LKqI6G/AikKCQrN0zqZFlg==").unwrap();
        assert_eq!(password_digest(&nonce, "2010-09-16T07:50:45Z", "userpassword"), "tuOSpGlFlIXsozq4HFNeeGeFLEI=");
    }

    #[test]
    fn faults_addresses_and_clock() {
        let f = r#"<s:Envelope><s:Body><s:Fault><s:Code><s:Value>s:Sender</s:Value><s:Subcode><s:Value>ter:NotAuthorized</s:Value></s:Subcode></s:Code><s:Reason><s:Text xml:lang="en">Sender not Authorized</s:Text></s:Reason></s:Fault></s:Body></s:Envelope>"#;
        assert_eq!(fault(f).unwrap(), "Sender not Authorized (ter:NotAuthorized)");
        assert_eq!(fault("<s:Body><x/></s:Body>"), None);
        assert_eq!(preserve_address("http://10.0.0.9:8080/onvif/event_service?x=1", "192.168.86.47", 80), "http://192.168.86.47/onvif/event_service?x=1");
        assert_eq!(preserve_address("http://10.0.0.9/onvif/media", "cam", 8000), "http://cam:8000/onvif/media");
        let t = r#"<tds:SystemDateAndTime><tt:UTCDateTime><tt:Time><tt:Hour>12</tt:Hour><tt:Minute>0</tt:Minute><tt:Second>5</tt:Second></tt:Time><tt:Date><tt:Year>2026</tt:Year><tt:Month>11</tt:Month><tt:Day>4</tt:Day></tt:Date></tt:UTCDateTime></tds:SystemDateAndTime>"#;
        assert_eq!(parse_utc_datetime(t), Some(chrono::DateTime::parse_from_rfc3339("2026-11-04T12:00:05Z").unwrap().timestamp_millis()));
    }
}

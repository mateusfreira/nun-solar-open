//! Tuya LAN discovery: devices broadcast a JSON announcement on UDP 6666
//! (plain, v3.1) and 6667 (AES-ECB with the well-known key md5("yGAdlopoPVldABfn")).

use std::collections::HashMap;
use std::net::{Ipv4Addr, SocketAddr};
use std::time::Duration;

use md5::{Digest, Md5};
use serde_json::Value;
use socket2::{Domain, Protocol, Socket, Type};
use tokio::net::UdpSocket;

use crate::protocol::{self, PREFIX};

pub const UDP_PORTS: [u16; 2] = [6666, 6667];

const HEADER_SIZE: usize = 20;
const TAIL_SIZE: usize = 8;

#[derive(Debug, Clone, PartialEq)]
pub struct ScannedTuyaDevice {
    pub gw_id: String,
    pub ip: String,
    pub version: String,
    pub product_key: String,
    pub encrypt: bool,
    pub active: i64,
}

pub fn udp_key() -> [u8; 16] {
    Md5::digest(b"yGAdlopoPVldABfn").into()
}

/// The JSON text of one announcement, or None.
pub fn decrypt_udp(data: &[u8]) -> Option<String> {
    if data.len() > HEADER_SIZE + TAIL_SIZE && data[..4] == PREFIX.to_be_bytes() {
        let payload = &data[HEADER_SIZE..data.len() - TAIL_SIZE];
        if payload.starts_with(b"{") {
            return Some(String::from_utf8_lossy(payload).into_owned());
        }
        let plain = protocol::aes_ecb_decrypt(&udp_key(), payload).ok()?;
        return Some(String::from_utf8_lossy(&plain).into_owned());
    }
    data.starts_with(b"{").then(|| String::from_utf8_lossy(data).into_owned())
}

pub fn parse_announcement(data: &[u8]) -> Option<ScannedTuyaDevice> {
    let v: Value = serde_json::from_str(&decrypt_udp(data)?).ok()?;
    let gw = v.get("gwId")?.as_str()?.to_string();
    let ip = v.get("ip")?.as_str()?.to_string();
    if gw.is_empty() || ip.is_empty() {
        return None;
    }
    Some(ScannedTuyaDevice {
        gw_id: gw,
        ip,
        version: v.get("version").and_then(Value::as_str).unwrap_or("3.3").to_string(),
        product_key: v.get("productKey").and_then(Value::as_str).unwrap_or("").to_string(),
        encrypt: v.get("encrypt").and_then(Value::as_bool).unwrap_or(true),
        active: v.get("active").and_then(Value::as_i64).unwrap_or(0),
    })
}

fn bind_reuse(port: u16) -> std::io::Result<UdpSocket> {
    let s = Socket::new(Domain::IPV4, Type::DGRAM, Some(Protocol::UDP))?;
    s.set_reuse_address(true)?;
    #[cfg(unix)]
    s.set_reuse_port(true).ok();
    s.set_broadcast(true).ok();
    s.set_nonblocking(true)?;
    s.bind(&SocketAddr::from((Ipv4Addr::UNSPECIFIED, port)).into())?;
    UdpSocket::from_std(s.into())
}

/// Listens on `ports` for `duration` and returns the devices heard, by gwId.
pub async fn scan_ports(ports: &[u16], duration: Duration) -> Vec<ScannedTuyaDevice> {
    let mut socks = vec![];
    for p in ports {
        match bind_reuse(*p) {
            Ok(s) => socks.push(s),
            Err(e) => tracing::warn!(port = p, "Tuya UDP scan socket error: {e}"),
        }
    }
    let mut found: HashMap<String, ScannedTuyaDevice> = HashMap::new();
    let deadline = tokio::time::Instant::now() + duration;
    let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel::<Vec<u8>>();
    let mut tasks = vec![];
    for s in socks {
        let tx = tx.clone();
        tasks.push(tokio::spawn(async move {
            let mut buf = vec![0u8; 2048];
            while let Ok((n, _)) = s.recv_from(&mut buf).await {
                if tx.send(buf[..n].to_vec()).is_err() {
                    return;
                }
            }
        }));
    }
    drop(tx);
    while let Ok(Some(msg)) = tokio::time::timeout_at(deadline, rx.recv()).await {
        if let Some(d) = parse_announcement(&msg) {
            found.insert(d.gw_id.clone(), d);
        }
    }
    for t in tasks {
        t.abort();
    }
    found.into_values().collect()
}

/// Listens on the Tuya broadcast ports.
pub async fn scan_local_devices(duration: Duration) -> Vec<ScannedTuyaDevice> {
    scan_ports(&UDP_PORTS, duration).await
}

#[cfg(test)]
mod tests {
    use super::*;

    fn framed(payload: &[u8]) -> Vec<u8> {
        let mut f = PREFIX.to_be_bytes().to_vec();
        f.extend([0u8; 16]);
        f.extend(payload);
        f.extend([0u8; 8]);
        f
    }

    #[test]
    fn udp_key_is_md5_of_the_well_known_string() {
        assert_eq!(hex::encode(udp_key()), "6c1ec8e2bb9bb59ab50b0daf649b410a");
    }

    #[test]
    fn parses_plain_encrypted_and_raw_announcements() {
        let json = br#"{"ip":"192.168.86.46","gwId":"eb04fa71","active":2,"encrypt":true,"productKey":"pk","version":"3.4"}"#;
        let a = parse_announcement(&framed(json)).unwrap();
        assert_eq!((a.gw_id.as_str(), a.ip.as_str(), a.version.as_str(), a.active), ("eb04fa71", "192.168.86.46", "3.4", 2));
        let enc = protocol::aes_ecb_encrypt(&udp_key(), json, true);
        assert_eq!(parse_announcement(&framed(&enc)).unwrap(), a);
        assert_eq!(parse_announcement(json).unwrap(), a);
        assert!(parse_announcement(b"garbage").is_none());
        assert_eq!(parse_announcement(&framed(br#"{"gwId":"x","ip":"1.2.3.4"}"#)).unwrap().version, "3.3");
    }

    #[tokio::test]
    async fn scans_announcements_sent_to_its_port() {
        let probe = std::net::UdpSocket::bind("127.0.0.1:0").unwrap();
        let port = {
            let tmp = std::net::UdpSocket::bind("0.0.0.0:0").unwrap();
            tmp.local_addr().unwrap().port()
        };
        let scan = tokio::spawn(async move { scan_ports(&[port], Duration::from_millis(400)).await });
        tokio::time::sleep(Duration::from_millis(100)).await;
        let enc = protocol::aes_ecb_encrypt(&udp_key(), br#"{"ip":"10.0.0.9","gwId":"abc"}"#, true);
        for _ in 0..3 {
            probe.send_to(&framed(&enc), ("127.0.0.1", port)).unwrap();
        }
        let found = scan.await.unwrap();
        assert_eq!(found.len(), 1);
        assert_eq!(found[0].ip, "10.0.0.9");
    }
}

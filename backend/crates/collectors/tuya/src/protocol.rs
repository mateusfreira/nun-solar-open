//! Tuya LAN protocol, 55AA framing (versions 3.3 and 3.4): AES-128-ECB with
//! PKCS#7 padding, CRC32 trailer (≤ 3.3) or HMAC-SHA256 trailer (3.4), the
//! "3.x" + 12-byte version header, and the 3.4 session-key negotiation.
//! Versions 3.1 (unencrypted queries, MD5-signed control) and 3.5 (6699
//! framing, AES-GCM) are not supported.

use aes::cipher::{generic_array::GenericArray, BlockDecrypt, BlockEncrypt, KeyInit};
use aes::Aes128;
use hmac::{Hmac, Mac};
use sha2::Sha256;

pub const PREFIX: u32 = 0x0000_55AA;
pub const SUFFIX: u32 = 0x0000_AA55;

pub mod cmd {
    pub const SESS_KEY_NEG_START: u32 = 3;
    pub const SESS_KEY_NEG_RESP: u32 = 4;
    pub const SESS_KEY_NEG_FINISH: u32 = 5;
    pub const CONTROL: u32 = 7;
    pub const STATUS: u32 = 8;
    pub const HEART_BEAT: u32 = 9;
    pub const DP_QUERY: u32 = 10;
    pub const CONTROL_NEW: u32 = 13;
    pub const DP_QUERY_NEW: u32 = 16;
    pub const DP_REFRESH: u32 = 18;
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Version {
    V31,
    V33,
    V34,
}

impl Version {
    pub fn parse(v: Option<&str>) -> anyhow::Result<Version> {
        match v.map(str::trim).unwrap_or("3.3") {
            "" | "3.2" | "3.3" => Ok(Version::V33),
            "3.4" => Ok(Version::V34),
            other => anyhow::bail!("Tuya protocol version {other} is not supported (3.3 and 3.4 are)"),
        }
    }
    pub fn tag(self) -> &'static [u8] {
        match self {
            Version::V31 => b"3.1",
            Version::V33 => b"3.3",
            Version::V34 => b"3.4",
        }
    }
}

// ── Crypto ───────────────────────────────────────────────────────────────

/// AES-128-ECB. `pad` adds PKCS#7 (messages); the 3.4 session key is derived without.
pub fn aes_ecb_encrypt(key: &[u8; 16], data: &[u8], pad: bool) -> Vec<u8> {
    let cipher = Aes128::new(GenericArray::from_slice(key));
    let mut buf = data.to_vec();
    if pad {
        let n = 16 - (buf.len() % 16);
        buf.extend(std::iter::repeat(n as u8).take(n));
    }
    for chunk in buf.chunks_mut(16) {
        if chunk.len() == 16 {
            cipher.encrypt_block(GenericArray::from_mut_slice(chunk));
        }
    }
    buf
}

/// AES-128-ECB decrypt and strip PKCS#7 padding.
pub fn aes_ecb_decrypt(key: &[u8; 16], data: &[u8]) -> anyhow::Result<Vec<u8>> {
    if data.is_empty() || data.len() % 16 != 0 {
        anyhow::bail!("ciphertext length {} is not a multiple of 16", data.len());
    }
    let cipher = Aes128::new(GenericArray::from_slice(key));
    let mut buf = data.to_vec();
    for chunk in buf.chunks_mut(16) {
        cipher.decrypt_block(GenericArray::from_mut_slice(chunk));
    }
    let n = *buf.last().unwrap() as usize;
    if n == 0 || n > 16 || n > buf.len() || !buf[buf.len() - n..].iter().all(|b| *b as usize == n) {
        anyhow::bail!("bad padding (wrong local key?)");
    }
    buf.truncate(buf.len() - n);
    Ok(buf)
}

pub fn hmac_sha256(key: &[u8], data: &[u8]) -> [u8; 32] {
    let mut m = <Hmac<Sha256> as Mac>::new_from_slice(key).expect("hmac key");
    m.update(data);
    m.finalize().into_bytes().into()
}

/// CRC-32 (IEEE, reflected), as zlib's crc32.
pub fn crc32(data: &[u8]) -> u32 {
    let mut crc = 0xFFFF_FFFFu32;
    for b in data {
        crc ^= *b as u32;
        for _ in 0..8 {
            crc = if crc & 1 != 0 { (crc >> 1) ^ 0xEDB8_8320 } else { crc >> 1 };
        }
    }
    !crc
}

pub fn key16(s: &str) -> anyhow::Result<[u8; 16]> {
    let b = s.as_bytes();
    if b.len() != 16 {
        anyhow::bail!("Tuya local key must be 16 characters (got {})", b.len());
    }
    let mut k = [0u8; 16];
    k.copy_from_slice(b);
    Ok(k)
}

/// The 3.4 session key: AES-ECB(localKey, localNonce XOR remoteNonce), unpadded.
pub fn session_key(local_key: &[u8; 16], local_nonce: &[u8; 16], remote_nonce: &[u8; 16]) -> [u8; 16] {
    let mut x = [0u8; 16];
    for i in 0..16 {
        x[i] = local_nonce[i] ^ remote_nonce[i];
    }
    let e = aes_ecb_encrypt(local_key, &x, false);
    let mut k = [0u8; 16];
    k.copy_from_slice(&e);
    k
}

// ── Framing ──────────────────────────────────────────────────────────────

/// Commands whose payload never carries the "3.x" version header.
fn no_version_header(version: Version, command: u32) -> bool {
    match version {
        Version::V34 => matches!(
            command,
            cmd::DP_QUERY | cmd::DP_QUERY_NEW | cmd::DP_REFRESH | cmd::HEART_BEAT | cmd::SESS_KEY_NEG_START | cmd::SESS_KEY_NEG_RESP | cmd::SESS_KEY_NEG_FINISH
        ),
        _ => matches!(command, cmd::DP_QUERY | cmd::DP_REFRESH | cmd::HEART_BEAT),
    }
}

/// Builds one frame from the client. `key` is the local key, or the 3.4 session key.
pub fn encode(version: Version, key: &[u8; 16], seq: u32, command: u32, payload: &[u8]) -> Vec<u8> {
    let body: Vec<u8> = match version {
        Version::V34 => {
            let mut plain = vec![];
            if !no_version_header(version, command) {
                plain.extend_from_slice(version.tag());
                plain.extend_from_slice(&[0u8; 12]);
            }
            plain.extend_from_slice(payload);
            aes_ecb_encrypt(key, &plain, true)
        }
        Version::V33 => {
            let enc = aes_ecb_encrypt(key, payload, true);
            if no_version_header(version, command) {
                enc
            } else {
                let mut b = version.tag().to_vec();
                b.extend_from_slice(&[0u8; 12]);
                b.extend(enc);
                b
            }
        }
        // 3.1: only CONTROL is encrypted (base64 + md5 signature); queries are plain JSON.
        Version::V31 => payload.to_vec(),
    };
    let tail = if version == Version::V34 { 32 + 4 } else { 4 + 4 };
    let mut out = Vec::with_capacity(16 + body.len() + tail);
    out.extend_from_slice(&PREFIX.to_be_bytes());
    out.extend_from_slice(&seq.to_be_bytes());
    out.extend_from_slice(&command.to_be_bytes());
    out.extend_from_slice(&((body.len() + tail) as u32).to_be_bytes());
    out.extend_from_slice(&body);
    if version == Version::V34 {
        let mac = hmac_sha256(key, &out);
        out.extend_from_slice(&mac);
    } else {
        let c = crc32(&out);
        out.extend_from_slice(&c.to_be_bytes());
    }
    out.extend_from_slice(&SUFFIX.to_be_bytes());
    out
}

/// One frame as received: command, return code (when present) and the raw payload.
#[derive(Debug, Clone, PartialEq)]
pub struct Frame {
    pub seq: u32,
    pub command: u32,
    pub retcode: Option<u32>,
    pub payload: Vec<u8>,
}

/// Splits one frame off the front of `buf`: (frame, bytes used), or None if incomplete.
pub fn decode_frame(buf: &[u8], version: Version) -> anyhow::Result<Option<(Frame, usize)>> {
    // Skip garbage before the prefix.
    let start = match buf.windows(4).position(|w| w == PREFIX.to_be_bytes()) {
        Some(p) => p,
        None => return Ok(None),
    };
    let b = &buf[start..];
    if b.len() < 16 {
        return Ok(None);
    }
    let seq = u32::from_be_bytes([b[4], b[5], b[6], b[7]]);
    let command = u32::from_be_bytes([b[8], b[9], b[10], b[11]]);
    let len = u32::from_be_bytes([b[12], b[13], b[14], b[15]]) as usize;
    if len > 64 * 1024 {
        anyhow::bail!("Tuya frame too large ({len} bytes)");
    }
    if b.len() < 16 + len {
        return Ok(None);
    }
    let tail = if version == Version::V34 { 36 } else { 8 };
    if len < tail {
        anyhow::bail!("Tuya frame length {len} shorter than its trailer");
    }
    let mut payload = &b[16..16 + len - tail];
    let mut retcode = None;
    if payload.len() >= 4 {
        let rc = u32::from_be_bytes([payload[0], payload[1], payload[2], payload[3]]);
        if rc & 0xFFFF_FF00 == 0 {
            retcode = Some(rc);
            payload = &payload[4..];
        }
    }
    Ok(Some((Frame { seq, command, retcode, payload: payload.to_vec() }, start + 16 + len)))
}

/// Decrypts a received payload to its text (usually JSON). Empty payloads give "".
pub fn decrypt_payload(version: Version, key: &[u8; 16], payload: &[u8]) -> anyhow::Result<String> {
    if payload.is_empty() {
        return Ok(String::new());
    }
    let strip = |p: &[u8]| -> Vec<u8> {
        if p.len() >= 15 && (p.starts_with(b"3.1") || p.starts_with(b"3.3") || p.starts_with(b"3.4") || p.starts_with(b"3.2")) {
            p[15..].to_vec()
        } else {
            p.to_vec()
        }
    };
    let plain = match version {
        Version::V34 => strip(&aes_ecb_decrypt(key, payload)?),
        _ => {
            if payload.starts_with(b"{") {
                payload.to_vec()
            } else {
                let p = strip(payload);
                if p.starts_with(b"{") {
                    p
                } else {
                    aes_ecb_decrypt(key, &p)?
                }
            }
        }
    };
    Ok(String::from_utf8_lossy(&plain).trim_matches(char::from(0)).to_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn crc32_matches_zlib() {
        assert_eq!(crc32(b"123456789"), 0xCBF4_3926);
        assert_eq!(crc32(b""), 0);
    }

    #[test]
    fn aes_ecb_round_trip_and_known_vector() {
        // FIPS-197 AES-128 vector.
        let key: [u8; 16] = hex::decode("000102030405060708090a0b0c0d0e0f").unwrap().try_into().unwrap();
        let pt = hex::decode("00112233445566778899aabbccddeeff").unwrap();
        assert_eq!(hex::encode(aes_ecb_encrypt(&key, &pt, false)), "69c4e0d86a7b0430d8cdb78070b4c55a");
        let k = key16("0123456789abcdef").unwrap();
        let c = aes_ecb_encrypt(&k, b"{\"dps\":{\"1\":true}}", true);
        assert_eq!(c.len(), 32);
        assert_eq!(aes_ecb_decrypt(&k, &c).unwrap(), b"{\"dps\":{\"1\":true}}");
        assert!(aes_ecb_decrypt(&key, &c).is_err(), "wrong key fails the padding check");
    }

    #[test]
    fn v33_frames_round_trip_with_crc() {
        let k = key16("0123456789abcdef").unwrap();
        let f = encode(Version::V33, &k, 7, cmd::CONTROL, b"{\"a\":1}");
        assert_eq!(&f[..4], &PREFIX.to_be_bytes());
        assert_eq!(&f[f.len() - 4..], &SUFFIX.to_be_bytes());
        let crc = u32::from_be_bytes(f[f.len() - 8..f.len() - 4].try_into().unwrap());
        assert_eq!(crc, crc32(&f[..f.len() - 8]));
        assert_eq!(&f[16..19], b"3.3", "CONTROL carries the version header");
        let (fr, used) = decode_frame(&f, Version::V33).unwrap().unwrap();
        assert_eq!((fr.seq, fr.command, used), (7, cmd::CONTROL, f.len()));
        assert_eq!(decrypt_payload(Version::V33, &k, &fr.payload).unwrap(), "{\"a\":1}");
        let q = encode(Version::V33, &k, 1, cmd::DP_QUERY, b"{}");
        assert_ne!(&q[16..19], b"3.3", "DP_QUERY has no version header");
        assert_eq!(decode_frame(&q[..20], Version::V33).unwrap(), None);
    }

    #[test]
    fn v34_frames_use_hmac_and_encrypted_header() {
        let k = key16("0123456789abcdef").unwrap();
        let f = encode(Version::V34, &k, 2, cmd::CONTROL_NEW, b"{\"x\":1}");
        let mac = &f[f.len() - 36..f.len() - 4];
        assert_eq!(mac, &hmac_sha256(&k, &f[..f.len() - 36]));
        let (fr, _) = decode_frame(&f, Version::V34).unwrap().unwrap();
        assert_eq!(decrypt_payload(Version::V34, &k, &fr.payload).unwrap(), "{\"x\":1}");
    }

    #[test]
    fn retcode_is_split_from_device_payloads() {
        let k = key16("0123456789abcdef").unwrap();
        let enc = aes_ecb_encrypt(&k, b"{\"dps\":{}}", true);
        let mut body = 0u32.to_be_bytes().to_vec();
        body.extend(&enc);
        let mut f = PREFIX.to_be_bytes().to_vec();
        f.extend(1u32.to_be_bytes());
        f.extend(cmd::DP_QUERY.to_be_bytes());
        f.extend(((body.len() + 8) as u32).to_be_bytes());
        f.extend(&body);
        let c = crc32(&f);
        f.extend(c.to_be_bytes());
        f.extend(SUFFIX.to_be_bytes());
        let (fr, _) = decode_frame(&f, Version::V33).unwrap().unwrap();
        assert_eq!(fr.retcode, Some(0));
        assert_eq!(decrypt_payload(Version::V33, &k, &fr.payload).unwrap(), "{\"dps\":{}}");
    }

    #[test]
    fn session_key_is_one_unpadded_block() {
        let k = key16("0123456789abcdef").unwrap();
        let s = session_key(&k, &[1u8; 16], &[3u8; 16]);
        assert_eq!(s.to_vec(), aes_ecb_encrypt(&k, &[2u8; 16], false));
    }

    #[test]
    fn versions() {
        assert_eq!(Version::parse(None).unwrap(), Version::V33);
        assert_eq!(Version::parse(Some("3.4")).unwrap(), Version::V34);
        assert!(Version::parse(Some("3.5")).is_err());
    }
}

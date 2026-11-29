//! CryptoJS-compatible AES (OpenSSL "Salted__" format, aes-256-cbc, MD5 KDF).
//! The SRNE cloud encrypts the mqttmanager/publishamessage params with
//! `CryptoJS.AES.encrypt(text, "srne888")`.

use aes::cipher::{BlockDecrypt, BlockEncrypt, KeyInit};
use aes::Aes256;
use base64::Engine;
use md5::{Digest, Md5};

const PASSPHRASE: &[u8] = b"srne888";

/// OpenSSL EVP_BytesToKey with MD5, one round: 32-byte key + 16-byte IV.
fn evp_kdf(salt: &[u8]) -> ([u8; 32], [u8; 16]) {
    let mut material = Vec::with_capacity(48);
    let mut prev: Vec<u8> = vec![];
    while material.len() < 48 {
        let mut h = Md5::new();
        h.update(&prev);
        h.update(PASSPHRASE);
        h.update(salt);
        prev = h.finalize().to_vec();
        material.extend_from_slice(&prev);
    }
    let mut key = [0u8; 32];
    let mut iv = [0u8; 16];
    key.copy_from_slice(&material[..32]);
    iv.copy_from_slice(&material[32..48]);
    (key, iv)
}

fn encrypt_with_salt(plaintext: &str, salt: [u8; 8]) -> String {
    let (key, iv) = evp_kdf(&salt);
    let cipher = Aes256::new(&key.into());
    let mut data = plaintext.as_bytes().to_vec();
    let pad = 16 - data.len() % 16;
    data.extend(std::iter::repeat(pad as u8).take(pad));
    let mut prev = iv;
    for chunk in data.chunks_mut(16) {
        for (b, p) in chunk.iter_mut().zip(prev.iter()) {
            *b ^= p;
        }
        let block = aes::Block::from_mut_slice(chunk);
        cipher.encrypt_block(block);
        prev.copy_from_slice(chunk);
    }
    let mut out = b"Salted__".to_vec();
    out.extend_from_slice(&salt);
    out.extend(data);
    base64::engine::general_purpose::STANDARD.encode(out)
}

pub fn aes_encrypt(plaintext: &str) -> String {
    encrypt_with_salt(plaintext, rand::random())
}

pub fn aes_decrypt(b64: &str) -> anyhow::Result<String> {
    let raw = base64::engine::general_purpose::STANDARD.decode(b64.trim())?;
    if raw.len() < 32 || &raw[..8] != b"Salted__" || (raw.len() - 16) % 16 != 0 {
        anyhow::bail!("not a CryptoJS Salted__ blob");
    }
    let (key, iv) = evp_kdf(&raw[8..16]);
    let cipher = Aes256::new(&key.into());
    let mut data = raw[16..].to_vec();
    let mut prev = iv;
    for chunk in data.chunks_mut(16) {
        let mut ct = [0u8; 16];
        ct.copy_from_slice(chunk);
        cipher.decrypt_block(aes::Block::from_mut_slice(chunk));
        for (b, p) in chunk.iter_mut().zip(prev.iter()) {
            *b ^= p;
        }
        prev = ct;
    }
    let pad = *data.last().unwrap_or(&0) as usize;
    if pad == 0 || pad > 16 || pad > data.len() || !data[data.len() - pad..].iter().all(|b| *b as usize == pad) {
        anyhow::bail!("bad padding");
    }
    data.truncate(data.len() - pad);
    Ok(String::from_utf8(data)?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn round_trips_through_encrypt_decrypt() {
        let msg = r#"{"serviceip":"asiawifi.srne.net","topic":"WIFI-874D4E14-R","payload":"x"}"#;
        let enc = aes_encrypt(msg);
        assert!(enc.starts_with("U2FsdGVkX1"), "base64 of Salted__");
        assert_eq!(aes_decrypt(&enc).unwrap(), msg);
    }

    #[test]
    fn decrypts_a_blob_produced_externally_in_the_openssl_format() {
        // openssl enc -aes-256-cbc -salt -md md5 -pass pass:srne888
        assert_eq!(aes_decrypt("U2FsdGVkX19geSzFRwQndEG3a+mkx7TUXLY+LMPbt7M=").unwrap(), "hello srne");
    }

    #[test]
    fn deterministic_with_a_fixed_salt() {
        let blob = "U2FsdGVkX19geSzFRwQndEG3a+mkx7TUXLY+LMPbt7M=";
        let raw = base64::engine::general_purpose::STANDARD.decode(blob).unwrap();
        let mut salt = [0u8; 8];
        salt.copy_from_slice(&raw[8..16]);
        assert_eq!(encrypt_with_salt("hello srne", salt), blob);
    }
}

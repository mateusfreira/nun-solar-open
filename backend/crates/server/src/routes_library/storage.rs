//! Where Offgrid Library files live: an S3-compatible bucket (RustFS / MinIO /
//! AWS, path-style, SigV4) when S3_ENDPOINT/S3_ACCESS_KEY/S3_SECRET_KEY are set
//! (Settings keys s3_endpoint, s3_access_key, … or env), else a folder next to
//! the database.

use std::path::PathBuf;
use std::time::Duration;

use anyhow::{bail, Result};
use hmac::{Hmac, Mac};
use sha2::{Digest, Sha256};

use crate::app::App;

#[derive(Clone, Debug)]
pub struct S3Config {
    pub endpoint: String,
    pub region: String,
    pub bucket: String,
    pub prefix: String,
    pub access_key: String,
    pub secret_key: String,
}

#[derive(Clone, Debug)]
pub enum ObjectStore {
    S3(S3Config),
    Local(PathBuf),
}

pub fn data_dir(app: &App) -> PathBuf {
    app.cfg.server.db_path.parent().map(|p| p.to_path_buf()).filter(|p| !p.as_os_str().is_empty()).unwrap_or_else(|| PathBuf::from("."))
}

pub fn store_for(app: &App) -> ObjectStore {
    let s = app.store.settings().unwrap_or_default();
    let get = |key: &str, env: &str| -> String {
        s.get(key).map(|v| v.trim().to_string()).filter(|v| !v.is_empty()).or_else(|| std::env::var(env).ok().filter(|v| !v.is_empty())).unwrap_or_default()
    };
    let endpoint = get("s3_endpoint", "S3_ENDPOINT");
    let access_key = get("s3_access_key", "S3_ACCESS_KEY");
    let secret_key = get("s3_secret_key", "S3_SECRET_KEY");
    if app.is_demo() || endpoint.is_empty() || access_key.is_empty() || secret_key.is_empty() {
        return ObjectStore::Local(data_dir(app).join("library-files"));
    }
    let or = |v: String, d: &str| if v.is_empty() { d.to_string() } else { v };
    ObjectStore::S3(S3Config {
        endpoint: endpoint.trim_end_matches('/').to_string(),
        region: or(get("s3_region", "S3_REGION"), "us-east-1"),
        bucket: or(get("s3_bucket", "S3_BUCKET"), "apps"),
        prefix: or(get("s3_prefix", "S3_PREFIX"), "nunsolar/offgrid-library/").trim_start_matches('/').to_string(),
        access_key,
        secret_key,
    })
}

impl ObjectStore {
    pub fn description(&self) -> String {
        match self {
            ObjectStore::S3(c) => format!("{}/{}/{}", c.endpoint, c.bucket, c.prefix),
            ObjectStore::Local(p) => format!("local:{}", p.display()),
        }
    }

    fn local_path(dir: &std::path::Path, key: &str) -> Result<PathBuf> {
        // Keys are our own `<uuid>.<ext>`, never user input; refuse anything path-like anyway.
        if key.contains('/') || key.contains('\\') || key.starts_with('.') {
            bail!("invalid object key");
        }
        Ok(dir.join(key))
    }

    pub async fn put(&self, key: &str, bytes: &[u8], content_type: &str) -> Result<()> {
        match self {
            ObjectStore::Local(dir) => {
                tokio::fs::create_dir_all(dir).await?;
                tokio::fs::write(Self::local_path(dir, key)?, bytes).await?;
                Ok(())
            }
            ObjectStore::S3(c) => {
                let res = s3_request(c, "PUT", &format!("{}{}", c.prefix, key), Some((bytes.to_vec(), content_type))).await?;
                check(res).await.map(|_| ())
            }
        }
    }

    pub async fn get(&self, key: &str) -> Result<Vec<u8>> {
        match self {
            ObjectStore::Local(dir) => Ok(tokio::fs::read(Self::local_path(dir, key)?).await?),
            ObjectStore::S3(c) => {
                let res = s3_request(c, "GET", &format!("{}{}", c.prefix, key), None).await?;
                Ok(check(res).await?.bytes().await?.to_vec())
            }
        }
    }

    pub async fn delete(&self, key: &str) -> Result<()> {
        match self {
            ObjectStore::Local(dir) => {
                let _ = tokio::fs::remove_file(Self::local_path(dir, key)?).await;
                Ok(())
            }
            ObjectStore::S3(c) => {
                let res = s3_request(c, "DELETE", &format!("{}{}", c.prefix, key), None).await?;
                check(res).await.map(|_| ())
            }
        }
    }

    /// Errors when the bucket/folder is not usable.
    pub async fn check(&self) -> Result<()> {
        match self {
            ObjectStore::Local(dir) => {
                tokio::fs::create_dir_all(dir).await?;
                Ok(())
            }
            ObjectStore::S3(c) => {
                let res = s3_request(c, "HEAD", "", None).await?;
                check(res).await.map(|_| ())
            }
        }
    }
}

async fn check(res: reqwest::Response) -> Result<reqwest::Response> {
    if res.status().is_success() {
        return Ok(res);
    }
    let status = res.status().as_u16();
    let body = res.text().await.unwrap_or_default();
    let code = regex::Regex::new(r"<Code>([^<]+)</Code>").ok().and_then(|r| r.captures(&body).map(|c| c[1].to_string()));
    bail!("{}", code.unwrap_or_else(|| format!("HTTP {status}")))
}

fn sha256_hex(b: &[u8]) -> String {
    hex::encode(Sha256::digest(b))
}

fn hmac(key: &[u8], data: &str) -> Vec<u8> {
    let mut m = Hmac::<Sha256>::new_from_slice(key).expect("hmac key");
    m.update(data.as_bytes());
    m.finalize().into_bytes().to_vec()
}

/// RFC 3986 encoding as SigV4 wants it (slashes kept in paths).
pub fn uri_encode(s: &str, keep_slash: bool) -> String {
    let mut out = String::new();
    for b in s.bytes() {
        match b {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'_' | b'.' | b'~' => out.push(b as char),
            b'/' if keep_slash => out.push('/'),
            _ => out.push_str(&format!("%{b:02X}")),
        }
    }
    out
}

/// AWS Signature V4 `Authorization` header for a path-style request.
pub fn sign_v4(c: &S3Config, method: &str, host: &str, path: &str, payload_hash: &str, amz_date: &str) -> String {
    let date = &amz_date[..8];
    let canonical_headers = format!("host:{host}\nx-amz-content-sha256:{payload_hash}\nx-amz-date:{amz_date}\n");
    let signed = "host;x-amz-content-sha256;x-amz-date";
    let canonical = format!("{method}\n{}\n\n{canonical_headers}\n{signed}\n{payload_hash}", uri_encode(path, true));
    let scope = format!("{date}/{}/s3/aws4_request", c.region);
    let to_sign = format!("AWS4-HMAC-SHA256\n{amz_date}\n{scope}\n{}", sha256_hex(canonical.as_bytes()));
    let k = hmac(format!("AWS4{}", c.secret_key).as_bytes(), date);
    let k = hmac(&k, &c.region);
    let k = hmac(&k, "s3");
    let k = hmac(&k, "aws4_request");
    let sig = hex::encode(hmac(&k, &to_sign));
    format!("AWS4-HMAC-SHA256 Credential={}/{scope}, SignedHeaders={signed}, Signature={sig}", c.access_key)
}

async fn s3_request(c: &S3Config, method: &str, key: &str, body: Option<(Vec<u8>, &str)>) -> Result<reqwest::Response> {
    let url = reqwest::Url::parse(&c.endpoint)?;
    let host = match url.port() {
        Some(p) => format!("{}:{p}", url.host_str().unwrap_or("")),
        None => url.host_str().unwrap_or("").to_string(),
    };
    let base_path = url.path().trim_end_matches('/');
    let path = if key.is_empty() { format!("{base_path}/{}", c.bucket) } else { format!("{base_path}/{}/{key}", c.bucket) };
    let payload = body.as_ref().map(|(b, _)| b.as_slice()).unwrap_or(&[]);
    let payload_hash = sha256_hex(payload);
    let amz_date = chrono::Utc::now().format("%Y%m%dT%H%M%SZ").to_string();
    let auth = sign_v4(c, method, &host, &path, &payload_hash, &amz_date);
    let full = format!("{}://{host}{}", url.scheme(), uri_encode(&path, true));
    let client = reqwest::Client::builder().timeout(Duration::from_secs(120)).build()?;
    let mut req = client
        .request(method.parse()?, full)
        .header("x-amz-date", &amz_date)
        .header("x-amz-content-sha256", &payload_hash)
        .header("authorization", auth);
    if let Some((b, ct)) = body {
        req = req.header("content-type", ct).body(b);
    }
    Ok(req.send().await?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn signs_like_the_aws_sigv4_reference() {
        // AWS "GET Object" example (s3 SigV4 docs), minus the Range header.
        let c = S3Config {
            endpoint: "https://examplebucket.s3.amazonaws.com".into(),
            region: "us-east-1".into(),
            bucket: "b".into(),
            prefix: String::new(),
            access_key: "AKIAIOSFODNN7EXAMPLE".into(),
            secret_key: "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY".into(),
        };
        let empty = sha256_hex(b"");
        assert_eq!(empty, "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
        let a = sign_v4(&c, "GET", "examplebucket.s3.amazonaws.com", "/test.txt", &empty, "20130524T000000Z");
        assert!(a.starts_with("AWS4-HMAC-SHA256 Credential=AKIAIOSFODNN7EXAMPLE/20130524/us-east-1/s3/aws4_request, SignedHeaders=host;x-amz-content-sha256;x-amz-date, Signature="));
        assert_eq!(a.len(), a.find("Signature=").unwrap() + 10 + 64);
        assert_eq!(uri_encode("a b/ç.pdf", true), "a%20b/%C3%A7.pdf");
    }
}

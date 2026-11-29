//! FSolar (Felicity Solar) cloud API client: login with the RSA-encrypted
//! password, plant list, real-time energy flow, per-inverter snapshots and
//! the day chart.

use std::future::Future;
use std::time::Duration;

use base64::Engine;
use serde_json::{json, Value};
use tokio::sync::Mutex;

pub const BASE_URL: &str = "https://shine-api.felicitysolar.com";

/// Modulus of the vendor's RSA public key (2048 bit, e = 65537), from its SPKI PEM.
const RSA_MODULUS_HEX: &str = "9c0244ebca635999ad4a0e9926cf4566e8095c2e9b05296e4d6ea626db4e2ce6a58eb744ad59cce4334df98173a41f69032b1312b8d8d5b9d256e130412c29b67a948e2ec2876a8c8f69fed1e0a9f29eafb5287bfed16bdae97c9c346d928b302c0340230b5493f1bce62a4ca666355bae362c89a710998692475d95b8db8f125365647985cfddf5c3d66fe011efb2f1145acc8a4ddcfb8e2fd6442520f14fe848c86cebedfcbbfb7c7583f4923f633378cb580aec2fd541d346ba2910c8d83ee56deb83d79c61ff48e6e2c043063f871788de56cdb04ade6ea29ed846c9f00c1c3480b4943073e774aad0c2fcf506a912ecb77c1faea6e72dc4b50b54309b37";

fn unhex(s: &str) -> Vec<u8> {
    (0..s.len()).step_by(2).map(|i| u8::from_str_radix(&s[i..i + 2], 16).unwrap_or(0)).collect()
}

/// base64(RSA-PKCS1v1.5(password)) as the login endpoint wants it.
pub fn encrypt_password(password: &str) -> anyhow::Result<String> {
    let c = crate::rsa::encrypt_pkcs1(&unhex(RSA_MODULUS_HEX), &[1, 0, 1], password.as_bytes())?;
    Ok(base64::engine::general_purpose::STANDARD.encode(c))
}

/// What the cloud collector reads (a trait so tests can stand in for the vendor).
pub trait CloudApi: Send + Sync + 'static {
    fn ensure_authenticated(&self) -> impl Future<Output = anyhow::Result<()>> + Send;
    fn get_energy_flow(&self, plant_id: &str) -> impl Future<Output = anyhow::Result<Value>> + Send;
    fn get_plant_device_sns(&self, plant_id: &str) -> impl Future<Output = anyhow::Result<Vec<String>>> + Send;
    fn get_device_snapshot(&self, device_sn: &str, date_str: &str) -> impl Future<Output = anyhow::Result<Value>> + Send;
}

/// What onboarding needs: sign in and list plants.
pub trait PlantApi: Send + Sync {
    fn login(&self) -> impl Future<Output = anyhow::Result<()>> + Send;
    fn get_plants(&self) -> impl Future<Output = anyhow::Result<Vec<Value>>> + Send;
}

pub struct FelicityCloudClient {
    http: reqwest::Client,
    base_url: String,
    user_name: String,
    password: String,
    token: Mutex<Option<String>>,
}

impl FelicityCloudClient {
    pub fn new(user_name: &str, password: &str, token: Option<String>) -> Self {
        // FSolar's certificate chain is sometimes incomplete (the original
        // turns verification off for these calls too).
        let http = reqwest::Client::builder()
            .timeout(Duration::from_secs(20))
            .danger_accept_invalid_certs(true)
            .build()
            .expect("http client");
        FelicityCloudClient {
            http,
            base_url: BASE_URL.into(),
            user_name: user_name.into(),
            password: password.into(),
            token: Mutex::new(token.filter(|t| !t.is_empty())),
        }
    }

    pub fn with_base_url(mut self, url: &str) -> Self {
        self.base_url = url.trim_end_matches('/').into();
        self
    }

    async fn send(&self, method: &str, path: &str, body: Option<&Value>, token: Option<&str>) -> anyhow::Result<Value> {
        let url = format!("{}{}", self.base_url, path);
        let mut req = self
            .http
            .request(method.parse().unwrap_or(reqwest::Method::GET), &url)
            .header("Content-Type", "application/json")
            .header("lang", "en_US")
            .header("source", "WEB");
        if let Some(t) = token {
            req = req.header("Authorization", t);
        }
        if let Some(b) = body {
            req = req.body(b.to_string());
        }
        let res = req.send().await?;
        let status = res.status();
        if !status.is_success() {
            anyhow::bail!("FSolar API HTTP {}: {}", status.as_u16(), status.canonical_reason().unwrap_or(""));
        }
        Ok(res.json::<Value>().await?)
    }

    async fn request(&self, method: &str, path: &str, body: Option<Value>) -> anyhow::Result<Value> {
        let token = self.token.lock().await.clone();
        let j = self.send(method, path, body.as_ref(), token.as_deref()).await?;
        let code = j.get("code").and_then(Value::as_i64).unwrap_or(-1);
        if code == 200 {
            return Ok(j.get("data").cloned().unwrap_or(Value::Null));
        }
        let msg = j.get("message").and_then(Value::as_str).unwrap_or("");
        // Expired/invalid token (401 or 998): sign in again and retry once.
        if (code == 401 || code == 998) && token.is_some() {
            tracing::info!(code, "FSolar token expired, re-authenticating");
            *self.token.lock().await = None;
            self.login_inner().await?;
            let token = self.token.lock().await.clone();
            let r = self.send(method, path, body.as_ref(), token.as_deref()).await?;
            let rc = r.get("code").and_then(Value::as_i64).unwrap_or(-1);
            if rc != 200 {
                anyhow::bail!("FSolar API error after re-login: {} {}", rc, r.get("message").and_then(Value::as_str).unwrap_or(""));
            }
            return Ok(r.get("data").cloned().unwrap_or(Value::Null));
        }
        anyhow::bail!("FSolar API error: {code} {msg}")
    }

    async fn login_inner(&self) -> anyhow::Result<()> {
        let body = json!({"userName": self.user_name, "password": encrypt_password(&self.password)?, "version": "1.0"});
        let data = Box::pin(self.request("POST", "/userlogin", Some(body))).await?;
        let token = data.get("token").and_then(Value::as_str).ok_or_else(|| anyhow::anyhow!("FSolar login answered without a token"))?;
        *self.token.lock().await = Some(token.to_string());
        tracing::info!(user = %self.user_name, "FSolar login successful");
        Ok(())
    }

    pub async fn token(&self) -> Option<String> {
        self.token.lock().await.clone()
    }

    async fn ensure(&self) -> anyhow::Result<()> {
        if self.token.lock().await.is_none() {
            self.login_inner().await?;
        }
        Ok(())
    }

    pub async fn plants(&self) -> anyhow::Result<Vec<Value>> {
        self.ensure().await?;
        let d = self
            .request("POST", "/plant/list_plant", Some(json!({"pageNum":1,"pageSize":50,"plantName":"","deviceSn":"","status":""})))
            .await?;
        Ok(d.get("dataList").and_then(Value::as_array).cloned().unwrap_or_default())
    }

    /// Day chart of a plant (5-minute samples), for history pages.
    pub async fn get_chart_data(&self, plant_id: &str, date_str: &str) -> anyhow::Result<Value> {
        self.ensure().await?;
        self.request(
            "POST",
            "/storageRealtimeData/chart_storageRealtimeData_mate",
            Some(json!({"plantId": plant_id, "chartScope": 1, "chartDrawingType": 0, "chartType": 1, "chartScopeType": 0,
                "timeDimension": "hour", "deviceSn": "", "dateStr": date_str, "field": []})),
        )
        .await
    }
}

/// Serial numbers of a plant's inverters, sorted (so "inverter 1" is stable).
pub fn plant_device_sns(plants: &[Value], plant_id: &str) -> Vec<String> {
    let plant = plants.iter().find(|p| id_str(p.get("id")) == plant_id);
    let mut sns: Vec<String> = plant
        .and_then(|p| p.get("plantDeviceList"))
        .and_then(Value::as_array)
        .map(|l| l.iter().filter_map(|d| d.get("deviceSn").and_then(Value::as_str)).filter(|s| !s.is_empty()).map(str::to_string).collect())
        .unwrap_or_default();
    sns.sort();
    sns
}

/// An id that may come as a string or a number.
pub fn id_str(v: Option<&Value>) -> String {
    match v {
        Some(Value::String(s)) => s.clone(),
        Some(Value::Null) | None => String::new(),
        Some(other) => other.to_string(),
    }
}

impl CloudApi for FelicityCloudClient {
    async fn ensure_authenticated(&self) -> anyhow::Result<()> {
        self.ensure().await
    }
    async fn get_energy_flow(&self, plant_id: &str) -> anyhow::Result<Value> {
        self.ensure().await?;
        self.request("GET", &format!("/device/get_energy_flow2?deviceSn=&plantId={plant_id}"), None).await
    }
    async fn get_plant_device_sns(&self, plant_id: &str) -> anyhow::Result<Vec<String>> {
        Ok(plant_device_sns(&self.plants().await?, plant_id))
    }
    async fn get_device_snapshot(&self, device_sn: &str, date_str: &str) -> anyhow::Result<Value> {
        self.ensure().await?;
        self.request(
            "POST",
            "/device/get_device_snapshot",
            Some(json!({"deviceSn": device_sn, "deviceType": "OC", "dateStr": date_str, "timestamp": nunsolar_collector_common::now_ms()})),
        )
        .await
    }
}

impl PlantApi for FelicityCloudClient {
    async fn login(&self) -> anyhow::Result<()> {
        self.login_inner().await
    }
    async fn get_plants(&self) -> anyhow::Result<Vec<Value>> {
        self.plants().await
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn password_is_encrypted_to_a_2048_bit_block() {
        let e = encrypt_password("secret").unwrap();
        let raw = base64::engine::general_purpose::STANDARD.decode(e).unwrap();
        assert_eq!(raw.len(), 256);
    }

    #[test]
    fn plant_inverters_are_sorted() {
        let plants = vec![json!({"id": "1001", "plantDeviceList": [{"deviceSn": "SN-B"}, {"deviceSn": "SN-A"}, {"deviceSn": ""}]}), json!({"id": 1002})];
        assert_eq!(plant_device_sns(&plants, "1001"), vec!["SN-A", "SN-B"]);
        assert!(plant_device_sns(&plants, "1002").is_empty());
        assert!(plant_device_sns(&plants, "9").is_empty());
    }

    #[tokio::test]
    async fn signs_in_again_when_the_token_expired() {
        use tokio::io::{AsyncReadExt, AsyncWriteExt};
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        tokio::spawn(async move {
            let answers = [
                json!({"code": 998, "message": "token invalid"}),
                json!({"code": 200, "message": "ok", "data": {"token": "fresh", "id": "u1"}}),
                json!({"code": 200, "message": "ok", "data": {"pvTotalPower": "900"}}),
            ];
            for a in answers {
                let (mut s, _) = l.accept().await.unwrap();
                let mut buf = vec![0u8; 8192];
                let _ = s.read(&mut buf).await.unwrap();
                let body = a.to_string();
                let resp = format!("HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{}", body.len(), body);
                s.write_all(resp.as_bytes()).await.unwrap();
            }
        });
        let c = FelicityCloudClient::new("ana", "pw", Some("stale".into())).with_base_url(&format!("http://127.0.0.1:{port}"));
        let flow = c.get_energy_flow("1001").await.unwrap();
        assert_eq!(flow["pvTotalPower"], "900");
        assert_eq!(c.token().await.as_deref(), Some("fresh"));
    }
}

//! Signed REST client for the EcoFlow IoT Open API.

use std::time::Duration;

use rand::Rng;
use serde::Deserialize;
use serde_json::{json, Map, Value};

use crate::commands::EcoFlowCommand;
use crate::sign::{build_sign_params, sign};

/// The default API host (EU), as the original's ECOFLOW_API_HOST default.
pub const DEFAULT_HOST: &str = "https://api-e.ecoflow.com";

/// Onboarding region → API host.
pub fn region_host(region: &str) -> &'static str {
    match region {
        "eu" => "https://api-e.ecoflow.com",
        "us" => "https://api-a.ecoflow.com",
        _ => "https://api.ecoflow.com",
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Keys {
    pub access_key: String,
    pub secret_key: String,
    pub host: String,
}

#[derive(Debug, Clone, Deserialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct ListedDevice {
    #[serde(default)]
    pub sn: String,
    #[serde(default)]
    pub device_name: Option<String>,
    #[serde(default)]
    pub online: Option<i64>,
    #[serde(default)]
    pub product_name: Option<String>,
}

#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct MqttCredentials {
    pub url: String,
    #[serde(deserialize_with = "port_any")]
    pub port: u16,
    pub certificate_account: String,
    pub certificate_password: String,
}

fn port_any<'de, D: serde::Deserializer<'de>>(d: D) -> Result<u16, D::Error> {
    let v = Value::deserialize(d)?;
    v.as_u64().map(|n| n as u16).or_else(|| v.as_str().and_then(|s| s.parse().ok())).ok_or_else(|| serde::de::Error::custom("port"))
}

/// The JSON body of a set-quota request: `{sn, moduleType, operateType, params}` (not nested).
pub fn set_quota_body(sn: &str, cmd: &EcoFlowCommand) -> Value {
    json!({"sn": sn, "moduleType": cmd.module_type, "operateType": cmd.operate_type, "params": cmd.params})
}

/// `code` of an answer as text (the API sends "0" but be lenient).
fn code_of(v: &Value) -> String {
    match v.get("code") {
        Some(Value::String(s)) => s.clone(),
        Some(Value::Number(n)) => n.to_string(),
        _ => String::new(),
    }
}

pub struct RestClient {
    pub keys: Keys,
    http: reqwest::Client,
}

impl RestClient {
    pub fn new(keys: Keys) -> Self {
        RestClient { keys, http: nunsolar_collector_common::http_client(Duration::from_secs(20)) }
    }

    fn auth(&self, params: &str, req: reqwest::RequestBuilder) -> reqwest::RequestBuilder {
        let timestamp = nunsolar_core::now_ms().to_string();
        let nonce: String = {
            let mut rng = rand::thread_rng();
            (0..6).map(|_| char::from(b"abcdefghijklmnopqrstuvwxyz0123456789"[rng.gen_range(0..36)])).collect()
        };
        let s = sign(params, &self.keys.access_key, &self.keys.secret_key, &nonce, &timestamp);
        req.header("accessKey", &self.keys.access_key).header("timestamp", timestamp).header("nonce", nonce).header("sign", s)
    }

    async fn get(&self, path_query: &str, params: &str, what: &str) -> anyhow::Result<Value> {
        let url = format!("{}{}", self.keys.host.trim_end_matches('/'), path_query);
        let res = self.auth(params, self.http.get(url)).send().await?;
        if !res.status().is_success() {
            anyhow::bail!("{what}: {} {}", res.status().as_u16(), res.status().canonical_reason().unwrap_or(""));
        }
        Ok(res.json().await?)
    }

    pub async fn list_devices(&self) -> anyhow::Result<Vec<ListedDevice>> {
        let data = self.get("/iot-open/sign/device/list", "", "EcoFlow API error").await?;
        let code = code_of(&data);
        if code != "0" {
            anyhow::bail!("EcoFlow API returned code {code}: {}", data.get("message").and_then(Value::as_str).unwrap_or("unknown error"));
        }
        let list = data.get("data").cloned().unwrap_or(Value::Array(vec![]));
        Ok(match list {
            Value::Array(a) => a.into_iter().filter_map(|d| serde_json::from_value(d).ok()).collect(),
            _ => vec![],
        })
    }

    /// `quota/all`: every property of the device (flat dotted keys).
    pub async fn get_device_properties(&self, sn: &str) -> anyhow::Result<Map<String, Value>> {
        let data = self.get(&format!("/iot-open/sign/device/quota/all?sn={sn}"), &format!("sn={sn}"), "EcoFlow API error").await?;
        let code = code_of(&data);
        if code != "0" {
            anyhow::bail!("EcoFlow API returned code {code}: {}", data.get("message").and_then(Value::as_str).unwrap_or("unknown error"));
        }
        Ok(data.get("data").and_then(Value::as_object).cloned().unwrap_or_default())
    }

    pub async fn set_quota(&self, sn: &str, cmd: &EcoFlowCommand) -> anyhow::Result<()> {
        let body = set_quota_body(sn, cmd);
        let params = build_sign_params(Some(&body));
        let url = format!("{}/iot-open/sign/device/quota", self.keys.host.trim_end_matches('/'));
        let res = self.auth(&params, self.http.put(url)).json(&body).send().await?;
        if !res.status().is_success() {
            anyhow::bail!("EcoFlow setQuota error: {} {}", res.status().as_u16(), res.status().canonical_reason().unwrap_or(""));
        }
        let data: Value = res.json().await?;
        let code = code_of(&data);
        if code != "0" {
            // 8512 covers "SN not bound to this account" and an unknown moduleType/operateType pair.
            let hint = if code == "8512" {
                format!(
                    " (sn={sn}, {}/{} — the serial is not bound to this EcoFlow account or the command does not exist on this device model)",
                    cmd.module_type, cmd.operate_type
                )
            } else {
                String::new()
            };
            anyhow::bail!(
                "EcoFlow setQuota returned code {code}: {}{hint}",
                data.get("message").and_then(Value::as_str).unwrap_or("unknown error")
            );
        }
        tracing::info!(sn, operate_type = %cmd.operate_type, "EcoFlow quota set successfully");
        Ok(())
    }

    pub async fn mqtt_credentials(&self) -> anyhow::Result<MqttCredentials> {
        let data = self.get("/iot-open/sign/certification", "", "EcoFlow MQTT credentials error").await?;
        Ok(serde_json::from_value(data.get("data").cloned().unwrap_or(Value::Null))?)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn set_quota_body_has_top_level_shape() {
        let c = EcoFlowCommand::new(1, "silentMode", json!({"enabled": 1}));
        assert_eq!(
            set_quota_body("EF00TESTSERIAL01", &c),
            json!({"sn":"EF00TESTSERIAL01","moduleType":1,"operateType":"silentMode","params":{"enabled":1}})
        );
    }

    #[test]
    fn region_hosts() {
        assert_eq!(region_host("global"), "https://api.ecoflow.com");
        assert_eq!(region_host("us"), "https://api-a.ecoflow.com");
        assert_eq!(region_host("eu"), "https://api-e.ecoflow.com");
        assert_eq!(region_host("mars"), "https://api.ecoflow.com");
    }

    #[test]
    fn mqtt_credentials_parse_string_port() {
        let c: MqttCredentials = serde_json::from_value(json!({"url":"mqtt-e.ecoflow.com","port":"8883","certificateAccount":"open-x","certificatePassword":"p","protocol":"mqtts"})).unwrap();
        assert_eq!((c.port, c.certificate_account.as_str()), (8883, "open-x"));
    }
}

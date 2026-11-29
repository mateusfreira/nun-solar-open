//! Onboarding: verify the developer keys by listing the account's power
//! stations, then save them (only when they changed). One device per serial.

use std::collections::BTreeMap;
use std::future::Future;
use std::time::Duration;

use nunsolar_collector_common::{map_error, mask_key, with_timeout, ConnError, Device, Host};
use serde_json::{json, Value};

use crate::collector::saved_keys;
use crate::rest::{region_host, Keys, ListedDevice};

#[derive(Debug, Clone, PartialEq)]
pub struct FoundItem {
    pub external_id: String,
    pub name: String,
    pub model: Option<String>,
    pub detail: Option<String>,
    pub online: Option<bool>,
    pub existing: Option<Device>,
    pub connection_info: Value,
}

/// Connected = keys saved; the label is the masked access key.
pub fn state(host: &dyn Host) -> (bool, Option<String>) {
    match saved_keys(&host.settings()) {
        Some(k) => (true, Some(mask_key(&k.access_key))),
        None => (false, None),
    }
}

fn map_list_error(e: &anyhow::Error, secret: &str) -> ConnError {
    let msg = format!("{e}");
    if let Some(rest) = msg.strip_prefix("EcoFlow API error: ") {
        if rest.starts_with("401") || rest.starts_with("403") {
            return ConnError::new("bad_credentials", "EcoFlow did not accept these keys. Check the Access Key, the Secret Key and the region.")
                .field("accessKey");
        }
        if rest.chars().next().map_or(false, |c| c.is_ascii_digit()) {
            return ConnError::new("unreachable", format!("EcoFlow's server answered with an error (HTTP {rest}). Try again in a moment."));
        }
    }
    if let Some(rest) = msg.strip_prefix("EcoFlow API returned ") {
        return ConnError::new(
            "bad_credentials",
            nunsolar_collector_common::scrub(&format!("EcoFlow refused the request ({rest}). Check the Access Key, the Secret Key and the region."), &[secret]),
        )
        .field("accessKey");
    }
    map_error(e, "EcoFlow", &[secret])
}

/// `creds` = (accessKey, secretKey, region) as typed, or None to reuse the saved keys.
pub async fn connect<F, Fut>(
    host: &dyn Host,
    creds: Option<(String, String, String)>,
    devices: &[Device],
    timeout: Duration,
    list: F,
) -> Result<(String, Vec<FoundItem>), ConnError>
where
    F: FnOnce(Keys) -> Fut,
    Fut: Future<Output = anyhow::Result<Vec<ListedDevice>>>,
{
    let before = saved_keys(&host.settings());
    let typed = creds.is_some();
    let keys = match creds {
        Some((a, s, region)) => Keys { access_key: a, secret_key: s, host: region_host(&region).to_string() },
        None => before.clone().ok_or_else(|| ConnError::new("not_configured", "No EcoFlow keys are saved yet. Send the Access Key and Secret Key."))?,
    };
    let secret = keys.secret_key.clone();
    let listed = with_timeout(timeout, list(keys.clone())).await.map_err(|e| map_list_error(&e, &secret))?;

    if typed && before.as_ref() != Some(&keys) {
        let mut s = BTreeMap::new();
        s.insert("ecoflow_access_key".to_string(), keys.access_key.clone());
        s.insert("ecoflow_secret_key".to_string(), keys.secret_key.clone());
        s.insert("ecoflow_host".to_string(), keys.host.clone());
        host.set_settings(s);
    }

    let existing: Vec<&Device> = devices.iter().filter(|d| d.kind == "ecoflow_delta").collect();
    let items = listed
        .into_iter()
        .filter(|d| !d.sn.is_empty())
        .map(|d| {
            let added = existing.iter().find(|x| x.conn_str("serialNumber") == Some(d.sn.as_str())).map(|x| (*x).clone());
            let nonempty = |s: &Option<String>| s.clone().filter(|x| !x.is_empty());
            FoundItem {
                name: added
                    .as_ref()
                    .map(|a| a.name.clone())
                    .or_else(|| nonempty(&d.device_name))
                    .or_else(|| nonempty(&d.product_name))
                    .unwrap_or_else(|| d.sn.clone()),
                model: nonempty(&d.product_name),
                detail: Some(format!("Serial {}", d.sn)),
                online: Some(d.online == Some(1)),
                connection_info: json!({"type": "ecoflow_api", "serialNumber": d.sn}),
                external_id: d.sn,
                existing: added,
            }
        })
        .collect();
    Ok((mask_key(&keys.access_key), items))
}

#[cfg(test)]
mod tests {
    use super::*;
    use nunsolar_collector_common::MemHost;

    fn listed() -> Vec<ListedDevice> {
        vec![ListedDevice { sn: "R331ZEB4".into(), device_name: Some("Delta".into()), online: Some(1), product_name: Some("DELTA 2".into()) }]
    }
    fn typed(region: &str) -> Option<(String, String, String)> {
        Some(("ECOKEY1234".into(), "eco-secret".into(), region.into()))
    }
    fn dev(id: &str, sn: &str) -> Device {
        Device { id: id.into(), name: "Old".into(), kind: "ecoflow_delta".into(), connection_info: json!({"type":"ecoflow_api","serialNumber":sn}), enabled: true, last_seen: None, metadata: None }
    }
    const T: Duration = Duration::from_secs(5);

    #[tokio::test]
    async fn offers_the_global_host() {
        let h = MemHost::with_settings(&[]);
        let mut seen = None;
        connect(&*h, typed("global"), &[], T, |k| {
            seen = Some(k);
            async { Ok(listed()) }
        })
        .await
        .unwrap();
        assert_eq!(seen.unwrap().host, "https://api.ecoflow.com");
        assert_eq!(h.settings()["ecoflow_host"], "https://api.ecoflow.com");
    }

    #[tokio::test]
    async fn lists_the_account_then_saves_the_keys() {
        let h = MemHost::with_settings(&[]);
        let devices = vec![dev("old", "OTHER")];
        let mut seen = None;
        let (label, items) = connect(&*h, typed("us"), &devices, T, |k| {
            seen = Some(k);
            async { Ok(listed()) }
        })
        .await
        .unwrap();
        assert_eq!(seen.unwrap(), Keys { access_key: "ECOKEY1234".into(), secret_key: "eco-secret".into(), host: "https://api-a.ecoflow.com".into() });
        assert_eq!(label, "EC…34");
        let f = &items[0];
        assert_eq!((f.external_id.as_str(), f.name.as_str(), f.model.as_deref(), f.online, f.existing.is_some()), ("R331ZEB4", "Delta", Some("DELTA 2"), Some(true), false));
        assert_eq!(f.connection_info, json!({"type":"ecoflow_api","serialNumber":"R331ZEB4"}));
        let s = h.settings();
        assert_eq!((s["ecoflow_access_key"].as_str(), s["ecoflow_secret_key"].as_str(), s["ecoflow_host"].as_str()), ("ECOKEY1234", "eco-secret", "https://api-a.ecoflow.com"));
        assert_eq!(state(&*h), (true, Some("EC…34".into())));
        // Without credentials the saved keys are used.
        let mut seen = None;
        connect(&*h, None, &devices, T, |k| {
            seen = Some(k);
            async { Ok(listed()) }
        })
        .await
        .unwrap();
        assert_eq!(seen.unwrap().host, "https://api-a.ecoflow.com");
        // A device already added is recognised by its serial.
        let (_, items) = connect(&*h, None, &[dev("x", "R331ZEB4")], T, |_| async { Ok(listed()) }).await.unwrap();
        assert_eq!((items[0].name.as_str(), items[0].existing.as_ref().map(|d| d.id.as_str())), ("Old", Some("x")));
    }

    #[tokio::test]
    async fn saves_nothing_when_refused_or_down() {
        let h = MemHost::with_settings(&[]);
        let fail = |m: &'static str| move |_k: Keys| async move { Err::<Vec<ListedDevice>, _>(anyhow::anyhow!(m)) };
        let e = connect(&*h, typed("us"), &[], T, fail("EcoFlow API returned code 8521: signature is wrong")).await.unwrap_err();
        assert_eq!((e.code, e.field.as_deref()), ("bad_credentials", Some("accessKey")));
        let e = connect(&*h, typed("us"), &[], T, fail("EcoFlow API error: 401 Unauthorized")).await.unwrap_err();
        assert_eq!(e.code, "bad_credentials");
        let e = connect(&*h, typed("us"), &[], T, fail("EcoFlow API error: 503 Service Unavailable")).await.unwrap_err();
        assert_eq!(e.code, "unreachable");
        let e = connect(&*h, typed("us"), &[], T, |_| async {
            Err::<Vec<ListedDevice>, _>(anyhow::Error::new(std::io::Error::new(std::io::ErrorKind::ConnectionRefused, "x")))
        })
        .await
        .unwrap_err();
        assert_eq!(e.code, "unreachable");
        let e = connect(&*h, typed("us"), &[], Duration::from_millis(20), |_| std::future::pending()).await.unwrap_err();
        assert_eq!(e.code, "timeout");
        let e = connect(&*h, None, &[], T, |_| async { Ok(listed()) }).await.unwrap_err();
        assert_eq!(e.code, "not_configured");
        assert!(h.settings().is_empty());
    }
}

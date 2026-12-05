//! Onboarding: list the account's air conditioners, then save the sign-in
//! (only when it changed). One device per AC.

use std::collections::BTreeMap;
use std::future::Future;
use std::time::Duration;

use nunsolar_collector_common::{map_error, scrub, with_timeout, ConnError, Device, Host};
use serde_json::{json, Value};

use crate::client::{saved_account, TclDevice};

#[derive(Debug, Clone, PartialEq)]
pub struct FoundItem {
    pub external_id: String,
    pub name: String,
    pub detail: Option<String>,
    pub online: Option<bool>,
    pub existing: Option<Device>,
    pub connection_info: Value,
}

pub fn state(host: &dyn Host) -> (bool, Option<String>) {
    match saved_account(&host.settings()) {
        Some((u, _)) => (true, Some(u)),
        None => (false, None),
    }
}

fn map_list_error(e: &anyhow::Error, password: &str) -> ConnError {
    let msg = format!("{e}");
    if let Some(rest) = msg.strip_prefix("TCL login failed") {
        let rest = rest.trim_start_matches(':').trim_start();
        return ConnError::new(
            "bad_credentials",
            scrub(&format!("TCL did not accept this sign-in ({rest}). Use the email and password of the TCL Home app."), &[password]),
        )
        .field("password");
    }
    map_error(e, "TCL Home", &[password])
}

/// `creds` = (username, password) as typed, or None to reuse the saved sign-in.
pub async fn connect<F, Fut>(
    host: &dyn Host,
    creds: Option<(String, String)>,
    devices: &[Device],
    timeout: Duration,
    list: F,
) -> Result<(String, Vec<FoundItem>), ConnError>
where
    F: FnOnce(String, String) -> Fut,
    Fut: Future<Output = anyhow::Result<Vec<TclDevice>>>,
{
    let before = saved_account(&host.settings());
    let typed = creds.is_some();
    let (user, pass) = match creds {
        Some(c) => c,
        None => before.clone().ok_or_else(|| ConnError::new("not_configured", "No TCL Home account is saved yet. Send the email and password."))?,
    };
    let listed = with_timeout(timeout, list(user.clone(), pass.clone())).await.map_err(|e| map_list_error(&e, &pass))?;

    if typed && before.as_ref() != Some(&(user.clone(), pass.clone())) {
        let mut s = BTreeMap::new();
        s.insert("tcl_username".to_string(), user.clone());
        s.insert("tcl_password".to_string(), pass.clone());
        host.set_settings(s);
    }

    let existing: Vec<&Device> = devices.iter().filter(|d| d.kind == "tcl_ac").collect();
    let items = listed
        .into_iter()
        .filter(|d| !d.device_id.is_empty())
        .map(|d| {
            let added = existing.iter().find(|x| x.conn_str("deviceId") == Some(d.device_id.as_str())).map(|x| (*x).clone());
            let mut ci = json!({"type": "tcl_cloud", "deviceId": d.device_id});
            if let Some(pk) = d.product_key.as_ref().filter(|p| !p.is_empty()) {
                ci["productKey"] = json!(pk);
            }
            FoundItem {
                name: added.as_ref().map(|a| a.name.clone()).unwrap_or_else(|| {
                    let n = d.name.trim();
                    if n.is_empty() { "TCL air conditioner".into() } else { n.to_string() }
                }),
                detail: d.category.clone().filter(|c| !c.is_empty()),
                online: Some(d.is_online),
                connection_info: ci,
                external_id: d.device_id,
                existing: added,
            }
        })
        .collect();
    Ok((user, items))
}

#[cfg(test)]
mod tests {
    use super::*;
    use nunsolar_collector_common::MemHost;

    const T: Duration = Duration::from_secs(5);

    fn list() -> Vec<TclDevice> {
        vec![TclDevice { device_id: "tcl-test-ac-1".into(), name: "Bedroom".into(), category: Some("AC".into()), product_key: Some("pk1".into()), is_online: true }]
    }
    fn account() -> Option<(String, String)> {
        Some(("ana@example.com".into(), "tcl-pass".into()))
    }

    #[tokio::test]
    async fn lists_the_account_and_saves_the_sign_in() {
        let h = MemHost::with_settings(&[]);
        let other = Device { id: "ac1".into(), name: "Old".into(), kind: "tcl_ac".into(), connection_info: json!({"type":"tcl_cloud","deviceId":"OTHER"}), enabled: true, last_seen: None, metadata: None };
        let (label, items) = connect(&*h, account(), &[other], T, |_, _| async { Ok(list()) }).await.unwrap();
        assert_eq!(label, "ana@example.com");
        let f = &items[0];
        assert_eq!((f.external_id.as_str(), f.name.as_str(), f.online, f.existing.is_some()), ("tcl-test-ac-1", "Bedroom", Some(true), false));
        assert_eq!(f.connection_info, json!({"type":"tcl_cloud","deviceId":"tcl-test-ac-1","productKey":"pk1"}));
        let s = h.settings();
        assert_eq!((s["tcl_username"].as_str(), s["tcl_password"].as_str()), ("ana@example.com", "tcl-pass"));
        assert_eq!(state(&*h), (true, Some("ana@example.com".into())));
        // Reconnect without credentials: the saved sign-in.
        let mut seen = None;
        connect(&*h, None, &[], T, |u, p| {
            seen = Some((u, p));
            async { Ok(list()) }
        })
        .await
        .unwrap();
        assert_eq!(seen, account());
    }

    #[tokio::test]
    async fn saves_nothing_when_refused_or_unreachable() {
        let h = MemHost::with_settings(&[]);
        let fail = |m: &'static str| move |_: String, _: String| async move { Err::<Vec<TclDevice>, _>(anyhow::anyhow!(m)) };
        let e = connect(&*h, account(), &[], T, fail("TCL login failed: account or password error")).await.unwrap_err();
        assert_eq!((e.code, e.field.as_deref()), ("bad_credentials", Some("password")));
        assert!(e.message.contains("account or password error"));
        let e = connect(&*h, account(), &[], T, fail("TCL refresh_tokens failed: {\"code\":500}")).await.unwrap_err();
        assert_eq!(e.code, "failed");
        let e = connect(&*h, account(), &[], T, |_, _| async {
            Err::<Vec<TclDevice>, _>(anyhow::Error::new(std::io::Error::new(std::io::ErrorKind::ConnectionReset, "x")))
        })
        .await
        .unwrap_err();
        assert_eq!(e.code, "unreachable");
        let e = connect(&*h, account(), &[], Duration::from_millis(20), |_, _| std::future::pending()).await.unwrap_err();
        assert_eq!(e.code, "timeout");
        let e = connect(&*h, None, &[], T, |_, _| async { Ok(list()) }).await.unwrap_err();
        assert_eq!(e.code, "not_configured");
        assert!(h.settings().is_empty());
    }
}

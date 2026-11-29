//! Onboarding: sign in to the FSolar account and offer its plants (the
//! collector reads a whole plant and finds its inverters itself). The sign-in
//! is stored on the device, like the manual form does; no setting is written
//! (felicity_cloud_plant_id would make a deleted device come back).

use std::time::Duration;

use nunsolar_collector_common::{map_error, scrub, with_timeout, ConnError, Device};
use serde_json::{json, Value};

use crate::cloud::{id_str, PlantApi};

const WHO: &str = "Felicity Solar";

#[derive(Debug, Clone, PartialEq)]
pub struct Account {
    pub user_name: String,
    pub password: String,
}

fn is_fsolar(d: &Device) -> bool {
    d.kind == "felicity_inverter" && d.connection_type() == "fsolar_cloud"
}

/// The account already in use: an FSolar device that carries its own sign-in.
pub fn saved_account(devices: &[Device]) -> Option<Account> {
    devices.iter().filter(|d| is_fsolar(d)).find_map(|d| {
        let u = d.conn_str("cloudUserName").filter(|s| !s.is_empty())?;
        let p = d.conn_str("cloudPassword").filter(|s| !s.is_empty())?;
        Some(Account { user_name: u.into(), password: p.into() })
    })
}

#[derive(Debug, Clone)]
pub struct PlantFound {
    pub external_id: String,
    pub name: String,
    pub detail: Option<String>,
    pub existing: Option<Device>,
    pub connection_info: Value,
}

/// The server failed (`FSolar API HTTP <status>`).
fn server_down(msg: &str) -> Option<ConnError> {
    msg.starts_with("FSolar API HTTP ").then(|| {
        ConnError::new(
            "unreachable",
            format!("Felicity Solar's server answered with an error ({}). Try again in a moment.", msg.trim_start_matches("FSolar API ")),
        )
    })
}

fn login_error(err: &anyhow::Error, secrets: &[&str]) -> ConnError {
    let msg = err.to_string();
    if let Some(e) = server_down(&msg) {
        return e;
    }
    // Around the login call, a refusal means the sign-in was not accepted.
    if let Some(rest) = msg.strip_prefix("FSolar API error:") {
        return ConnError::new(
            "bad_credentials",
            scrub(&format!("Felicity Solar did not accept this sign-in ({}). Check the email and password of your FSolar account.", rest.trim()), secrets),
        )
        .field("password");
    }
    map_error(err, WHO, secrets)
}

fn list_error(err: &anyhow::Error, secrets: &[&str]) -> ConnError {
    server_down(&err.to_string()).unwrap_or_else(|| map_error(err, WHO, secrets))
}

/// Signs in and lists the account's plants, marking those already added.
pub async fn discover<C: PlantApi>(client: &C, account: &Account, devices: &[Device], timeout: Duration) -> Result<Vec<PlantFound>, ConnError> {
    let secrets = [account.password.as_str()];
    with_timeout(timeout, client.login()).await.map_err(|e| login_error(&e, &secrets))?;
    let plants = with_timeout(timeout, client.get_plants()).await.map_err(|e| list_error(&e, &secrets))?;
    let existing: Vec<&Device> = devices.iter().filter(|d| is_fsolar(d)).collect();
    Ok(plants
        .iter()
        .map(|plant| {
            let id = id_str(plant.get("id"));
            let added = existing.iter().find(|d| id_str(d.connection_info.get("cloudStationId")) == id).map(|d| (*d).clone());
            let inverters = plant.get("plantDeviceList").and_then(Value::as_array).map_or(0, Vec::len);
            let plant_name = scrub(plant.get("plantName").and_then(Value::as_str).unwrap_or("").trim(), &[]);
            PlantFound {
                name: added.as_ref().map(|d| d.name.clone()).unwrap_or_else(|| if plant_name.is_empty() { format!("Plant {id}") } else { plant_name }),
                detail: (inverters > 0).then(|| format!("{inverters} inverter{}", if inverters == 1 { "" } else { "s" })),
                existing: added,
                connection_info: json!({
                    "type": "fsolar_cloud", "slaveId": 1, "cloudUserName": account.user_name,
                    "cloudPassword": account.password, "cloudStationId": id,
                }),
                external_id: id,
            }
        })
        .collect())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};

    struct Fake {
        login: fn() -> anyhow::Result<()>,
        plants: fn() -> anyhow::Result<Vec<Value>>,
        hang: bool,
        calls: AtomicUsize,
    }

    impl PlantApi for Fake {
        async fn login(&self) -> anyhow::Result<()> {
            self.calls.fetch_add(1, Ordering::SeqCst);
            if self.hang {
                std::future::pending::<()>().await;
            }
            (self.login)()
        }
        async fn get_plants(&self) -> anyhow::Result<Vec<Value>> {
            (self.plants)()
        }
    }

    fn plants() -> anyhow::Result<Vec<Value>> {
        Ok(vec![
            json!({"id": "1001", "plantName": "Casa", "plantDeviceList": [{"deviceSn": "A"}, {"deviceSn": "B"}]}),
            json!({"id": "1002", "plantName": "", "plantDeviceList": []}),
        ])
    }

    fn fake(login: fn() -> anyhow::Result<()>) -> Fake {
        Fake { login, plants, hang: false, calls: AtomicUsize::new(0) }
    }

    fn account() -> Account {
        Account { user_name: "ana@example.com".into(), password: "fsolar-pass".into() }
    }

    const T: Duration = Duration::from_secs(5);

    #[tokio::test]
    async fn signs_in_and_offers_plants() {
        let f = fake(|| Ok(()));
        let r = discover(&f, &account(), &[], T).await.unwrap();
        assert_eq!(f.calls.load(Ordering::SeqCst), 1);
        let rows: Vec<_> = r.iter().map(|p| (p.external_id.as_str(), p.name.as_str(), p.detail.clone(), p.existing.is_some())).collect();
        assert_eq!(rows, vec![("1001", "Casa", Some("2 inverters".to_string()), false), ("1002", "Plant 1002", None, false)]);
        assert_eq!(
            r[0].connection_info,
            json!({"type":"fsolar_cloud","slaveId":1,"cloudUserName":"ana@example.com","cloudPassword":"fsolar-pass","cloudStationId":"1001"})
        );
    }

    #[tokio::test]
    async fn maps_refused_sign_in_failing_server_unreachable_and_hung() {
        let e = discover(&fake(|| anyhow::bail!("FSolar API error: 500 Wrong password fsolar-pass")), &account(), &[], T).await.unwrap_err();
        assert_eq!((e.code, e.field.as_deref()), ("bad_credentials", Some("password")));
        assert!(!e.message.contains("fsolar-pass"));
        let e = discover(&fake(|| anyhow::bail!("FSolar API HTTP 502: Bad Gateway")), &account(), &[], T).await.unwrap_err();
        assert_eq!(e.code, "unreachable");
        let e = discover(
            &fake(|| Err(anyhow::Error::new(std::io::Error::new(std::io::ErrorKind::ConnectionRefused, "refused")))),
            &account(),
            &[],
            T,
        )
        .await
        .unwrap_err();
        assert_eq!(e.code, "unreachable");
        let hung = Fake { hang: true, ..fake(|| Ok(())) };
        let e = discover(&hung, &account(), &[], Duration::from_millis(20)).await.unwrap_err();
        assert_eq!(e.code, "timeout");
    }

    #[tokio::test]
    async fn listing_failure_is_not_blamed_on_the_password() {
        let f = Fake { plants: || anyhow::bail!("FSolar API error: 999 internal"), ..fake(|| Ok(())) };
        assert_eq!(discover(&f, &account(), &[], T).await.unwrap_err().code, "failed");
    }

    #[tokio::test]
    async fn saved_sign_in_and_already_added_plants() {
        let stored: Device = serde_json::from_value(json!({"id":"inv","name":"My plant","type":"felicity_inverter","enabled":true,
            "connectionInfo":{"type":"fsolar_cloud","slaveId":1,"cloudUserName":"ana@example.com","cloudPassword":"fsolar-pass","cloudStationId":"1001"}}))
        .unwrap();
        let devices = vec![stored];
        assert_eq!(saved_account(&devices), Some(account()));
        assert_eq!(saved_account(&[]), None);
        let r = discover(&fake(|| Ok(())), &account(), &devices, T).await.unwrap();
        assert_eq!((r[0].name.as_str(), r[0].existing.as_ref().map(|d| d.id.as_str())), ("My plant", Some("inv")));
        assert!(r[1].existing.is_none());
    }
}

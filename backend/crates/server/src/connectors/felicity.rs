//! Wiring of the Felicity connector: FSolar cloud plants, Modbus and Solarman
//! collectors, and the onboarding adapter (plants as devices).

use std::collections::HashMap;
use std::sync::Arc;

use futures_util::future::BoxFuture;
use nunsolar_collector_common::{HostRef, ONBOARDING_TIMEOUT};
use nunsolar_core::Device;
use nunsolar_felicity::onboarding::{discover, saved_account, Account};
use nunsolar_felicity::FelicityCloudClient;

use super::util::{self, Found};
use crate::collectors::Collector;
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

pub fn collector(d: &Device, host: &HostRef) -> Result<Box<dyn Collector>, String> {
    let plan = nunsolar_felicity::plan(d, &host.settings(), &host.timezone())?;
    let id = d.id.clone();
    Ok(util::collector(move |sink| nunsolar_felicity::run(plan, id, sink)))
}

pub fn adapter(host: HostRef) -> Arc<dyn Adapter> {
    Arc::new(FelicityAdapter { host })
}

struct FelicityAdapter {
    host: HostRef,
}

impl Adapter for FelicityAdapter {
    fn id(&self) -> &'static str {
        "felicity"
    }

    fn state(&self) -> ProviderState {
        let saved = saved_account(&self.host.devices());
        ProviderState { available: true, unavailable_reason: None, connected: saved.is_some(), account_label: saved.map(|a| a.user_name) }
    }

    fn connect<'a>(&'a self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move {
            let account = match creds {
                Some(c) => Account {
                    user_name: c.get("username").cloned().unwrap_or_default(),
                    password: c.get("password").cloned().unwrap_or_default(),
                },
                None => saved_account(&devices).ok_or_else(|| {
                    OnboardingError::new("not_configured", "No Felicity Solar account is saved yet. Send the email and password.")
                })?,
            };
            let client = FelicityCloudClient::new(&account.user_name, &account.password, None);
            let plants = discover(&client, &account, &devices, ONBOARDING_TIMEOUT).await.map_err(util::onboarding_error)?;
            let devices = plants
                .into_iter()
                .map(|p| {
                    let mut f = Found::new(p.external_id, p.name, "felicity_inverter", p.connection_info);
                    f.detail = p.detail;
                    f.existing = p.existing;
                    f.into_found()
                })
                .collect();
            Ok(AdapterResult { account_label: account.user_name, devices, warnings: vec![] })
        })
    }

    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>> {
        Box::pin(async move { util::add_from_payload(items) })
    }
}

//! Bluetooth label printer. The browser prints to it directly (Web Bluetooth);
//! the server never talks to it, so there is nothing to verify and no
//! collector: the device row only remembers its Bluetooth name and model.

use std::collections::HashMap;
use std::sync::Arc;

use futures_util::future::BoxFuture;
use nunsolar_core::Device;
use serde_json::json;

use super::util::{self, Found};
use crate::onboarding::{Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

pub struct LabelPrinter;

pub fn adapter() -> Arc<dyn Adapter> {
    Arc::new(LabelPrinter)
}

impl Adapter for LabelPrinter {
    fn id(&self) -> &'static str {
        "label_printer"
    }
    fn state(&self) -> ProviderState {
        ProviderState { available: true, unavailable_reason: None, connected: false, account_label: None }
    }
    fn connect<'a>(&'a self, creds: Option<HashMap<String, String>>, devices: Vec<Device>) -> BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move {
            let c = creds.ok_or_else(|| OnboardingError::new("invalid_input", "Send the Bluetooth name of the printer.").field("name"))?;
            let name = c.get("name").cloned().unwrap_or_default();
            let model = c.get("model").filter(|m| !m.is_empty()).cloned().unwrap_or_else(|| "WP9525".into());
            let existing = devices.into_iter().find(|d| d.kind == "label_printer" && d.conn_str("name") == Some(name.as_str()));
            let mut f = Found::new(&name, format!("Label printer {model}"), "label_printer", json!({"type": "ble", "name": name, "model": model}));
            f.model = Some(model.clone());
            f.detail = Some(name.clone());
            f.existing = existing;
            Ok(AdapterResult { account_label: name, devices: vec![f.into_found()], warnings: vec![] })
        })
    }
    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>> {
        Box::pin(async move { util::add_from_payload(items) })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn offers_the_named_printer_and_builds_its_row() {
        let mut c = HashMap::new();
        c.insert("name".to_string(), "WP9525-ABCD".to_string());
        c.insert("model".to_string(), String::new());
        let r = LabelPrinter.connect(Some(c), vec![]).await.unwrap();
        assert_eq!(r.account_label, "WP9525-ABCD");
        let f = r.devices[0].clone();
        assert_eq!((f.name.as_str(), f.model.as_deref(), f.already_added), ("Label printer WP9525", Some("WP9525"), false));
        let (d, extras) = LabelPrinter.add(vec![(f, "Kitchen labels".into())]).await.remove(0).unwrap();
        assert_eq!(d.connection_info, json!({"type":"ble","name":"WP9525-ABCD","model":"WP9525"}));
        assert!(extras.is_empty());
        assert!(LabelPrinter.connect(None, vec![]).await.is_err());
    }
}

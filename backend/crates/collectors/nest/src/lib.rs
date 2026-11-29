//! Google Nest connector: OAuth refresh, SDM REST, the shared Pub/Sub pull
//! listener, event mapping, the camera collector and event media.

pub mod collector;
pub mod event_map;
pub mod media;
pub mod oauth;
pub mod pubsub;
pub mod sdm;

use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};

pub use collector::{run, Config, OnCameraEvent};
pub use event_map::{label_for, metric_for, CLIP_PREVIEW_EVENT};
pub use media::fetch_event_media;
pub use pubsub::{EventSource, NestPubSubConfig, NestPubSubListener};
pub use sdm::{NestSdmClient, NestSdmConfig, PersistToken};

/// The process-wide Nest client and Pub/Sub listener (one per account, shared
/// by every camera), rebuilt when the account settings change.
pub struct Shared {
    pub client: Arc<NestSdmClient>,
    pub listener: Option<NestPubSubListener>,
}

struct Holder {
    key: String,
    client: Arc<NestSdmClient>,
    listener: Option<NestPubSubListener>,
}

static HOLDER: Mutex<Option<Holder>> = Mutex::new(None);

fn get(s: &BTreeMap<String, String>, k: &str) -> String {
    s.get(k).cloned().unwrap_or_default()
}

/// The shared client (and listener, when a Pub/Sub topic is set) for the
/// current settings; None when the Google account is not connected.
/// `persist` stores a rotated refresh token (the `nest_refresh_token` setting).
pub fn shared(settings: &BTreeMap<String, String>, persist: PersistToken) -> Option<Shared> {
    let cfg = NestSdmConfig {
        client_id: get(settings, "nest_client_id"),
        client_secret: get(settings, "nest_client_secret"),
        device_access_project_id: get(settings, "nest_project_id"),
        refresh_token: get(settings, "nest_refresh_token"),
    };
    let mut h = HOLDER.lock().unwrap();
    if cfg.client_id.is_empty() || cfg.client_secret.is_empty() || cfg.device_access_project_id.is_empty() || cfg.refresh_token.is_empty() {
        if let Some(old) = h.take() {
            if let Some(l) = old.listener {
                l.stop();
            }
        }
        return None;
    }
    let gcp = get(settings, "nest_gcp_project_id");
    let topic = get(settings, "nest_pubsub_topic");
    // The refresh token is not part of the key: it can rotate under us.
    let key = [cfg.client_id.as_str(), &cfg.client_secret, &cfg.device_access_project_id, &gcp, &topic].join("\u{1}");
    match h.as_ref() {
        Some(x) if x.key == key => x.client.set_refresh_token(&cfg.refresh_token),
        _ => {
            if let Some(old) = h.take() {
                if let Some(l) = old.listener {
                    l.stop();
                }
            }
            let client = Arc::new(NestSdmClient::new(cfg, Some(persist)));
            let listener = (!gcp.is_empty() && !topic.is_empty())
                .then(|| NestPubSubListener::new(client.clone(), NestPubSubConfig { gcp_project_id: gcp, pubsub_topic: topic, subscription_name: None }));
            *h = Some(Holder { key, client, listener });
        }
    }
    h.as_ref().map(|x| Shared { client: x.client.clone(), listener: x.listener.clone() })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn shared_client_follows_settings() {
        let mut s = BTreeMap::new();
        let persist: PersistToken = Arc::new(|_| {});
        assert!(shared(&s, persist.clone()).is_none());
        for (k, v) in [("nest_client_id", "c"), ("nest_client_secret", "s"), ("nest_project_id", "p"), ("nest_refresh_token", "r1")] {
            s.insert(k.to_string(), v.to_string());
        }
        let a = shared(&s, persist.clone()).unwrap();
        assert!(a.listener.is_none(), "no topic, no listener");
        s.insert("nest_refresh_token".into(), "r2".into());
        let b = shared(&s, persist.clone()).unwrap();
        assert!(Arc::ptr_eq(&a.client, &b.client), "same account keeps its client");
        assert_eq!(b.client.config().refresh_token, "r2");
        s.insert("nest_gcp_project_id".into(), "g".into());
        s.insert("nest_pubsub_topic".into(), "projects/g/topics/t".into());
        let c = shared(&s, persist).unwrap();
        assert!(!Arc::ptr_eq(&a.client, &c.client));
        assert!(c.listener.is_some());
    }
}

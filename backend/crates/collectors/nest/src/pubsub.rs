//! One shared Pub/Sub pull loop dispatching SDM events to per-device
//! handlers. Starts with the first registered handler, stops with the last.

use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use base64::Engine;
use serde_json::{json, Value};

use crate::sdm::NestSdmClient;

pub const PUBSUB_BASE: &str = "https://pubsub.googleapis.com/v1";
const INITIAL_BACKOFF: Duration = Duration::from_secs(5);
const MAX_BACKOFF: Duration = Duration::from_secs(300);

/// An SDM event as published: `{eventId, timestamp, resourceUpdate: {name, events, traits}, …}`.
pub type SdmEventPayload = Value;
pub type SdmEventHandler = Arc<dyn Fn(SdmEventPayload) + Send + Sync>;

#[derive(Debug, Clone)]
pub struct NestPubSubConfig {
    pub gcp_project_id: String,
    /// Full topic name: projects/<gcp>/topics/<name>
    pub pubsub_topic: String,
    pub subscription_name: Option<String>,
}

/// Where collectors register for their camera's events (tests use a fake).
pub trait EventSource: Send + Sync {
    fn register(&self, sdm_device_name: &str, handler: SdmEventHandler);
    fn unregister(&self, sdm_device_name: &str);
}

struct Inner {
    client: Arc<NestSdmClient>,
    config: NestPubSubConfig,
    handlers: Mutex<HashMap<String, SdmEventHandler>>,
    running: AtomicBool,
    generation: Mutex<u64>,
    pub base: String,
}

#[derive(Clone)]
pub struct NestPubSubListener {
    inner: Arc<Inner>,
}

impl NestPubSubListener {
    pub fn new(client: Arc<NestSdmClient>, config: NestPubSubConfig) -> Self {
        Self::with_base(client, config, PUBSUB_BASE)
    }

    pub fn with_base(client: Arc<NestSdmClient>, config: NestPubSubConfig, base: &str) -> Self {
        NestPubSubListener {
            inner: Arc::new(Inner {
                client,
                config,
                handlers: Mutex::new(HashMap::new()),
                running: AtomicBool::new(false),
                generation: Mutex::new(0),
                base: base.trim_end_matches('/').to_string(),
            }),
        }
    }

    pub fn is_running(&self) -> bool {
        self.inner.running.load(Ordering::SeqCst)
    }

    pub fn stop(&self) {
        self.inner.handlers.lock().unwrap().clear();
        self.inner.running.store(false, Ordering::SeqCst);
    }

    pub fn subscription_path(&self) -> String {
        let name = self.inner.config.subscription_name.clone().unwrap_or_else(|| "nunsolar-nest-events".into());
        format!("projects/{}/subscriptions/{name}", self.inner.config.gcp_project_id)
    }

    /// Decodes a base64 Pub/Sub payload and routes it to the device's handler.
    pub fn dispatch(&self, base64_data: &str) {
        let Ok(bytes) = base64::engine::general_purpose::STANDARD.decode(base64_data.trim()) else {
            tracing::warn!("Nest Pub/Sub message was not valid base64, skipping");
            return;
        };
        let Ok(payload) = serde_json::from_slice::<Value>(&bytes) else {
            tracing::warn!("Nest Pub/Sub message was not valid JSON, skipping");
            return;
        };
        let ru = payload.get("resourceUpdate");
        let Some(name) = ru.and_then(|r| r.get("name")).and_then(Value::as_str) else { return };
        if ru.and_then(|r| r.get("events")).map_or(true, Value::is_null) {
            return; // trait / relation updates
        }
        let handler = self.inner.handlers.lock().unwrap().get(name).cloned();
        if let Some(h) = handler {
            h(payload);
        }
    }

    async fn ensure_subscription(&self, ensured: &mut bool) -> anyhow::Result<()> {
        if *ensured {
            return Ok(());
        }
        let url = format!("{}/{}", self.inner.base, self.subscription_path());
        let body = json!({"topic": self.inner.config.pubsub_topic, "ackDeadlineSeconds": 60, "messageRetentionDuration": "600s"});
        let res = self.inner.client.authed(reqwest::Method::PUT, &url, Some(body)).await?;
        let status = res.status().as_u16();
        if res.status().is_success() || status == 409 {
            *ensured = true;
            tracing::info!(subscription = %self.subscription_path(), "Nest Pub/Sub subscription ready");
            return Ok(());
        }
        let text: String = res.text().await.unwrap_or_default().chars().take(300).collect();
        anyhow::bail!("Failed to create Pub/Sub subscription ({status}): {text}")
    }

    async fn pull_once(&self, ensured: &mut bool) -> anyhow::Result<()> {
        self.ensure_subscription(ensured).await?;
        let sub = format!("{}/{}", self.inner.base, self.subscription_path());
        let res = self.inner.client.authed(reqwest::Method::POST, &format!("{sub}:pull"), Some(json!({"maxMessages": 10, "returnImmediately": false}))).await?;
        if !res.status().is_success() {
            anyhow::bail!("Pub/Sub pull failed ({})", res.status().as_u16());
        }
        let body: Value = res.json().await?;
        let msgs = body.get("receivedMessages").and_then(Value::as_array).cloned().unwrap_or_default();
        if msgs.is_empty() {
            return Ok(());
        }
        for m in &msgs {
            if let Some(d) = m.get("message").and_then(|x| x.get("data")).and_then(Value::as_str) {
                self.dispatch(d);
            }
        }
        // Ack everything (even unhandled devices) to avoid redelivery buildup.
        let ids: Vec<&Value> = msgs.iter().filter_map(|m| m.get("ackId")).collect();
        let _ = self.inner.client.authed(reqwest::Method::POST, &format!("{sub}:acknowledge"), Some(json!({"ackIds": ids}))).await?;
        Ok(())
    }

    fn start(&self) {
        let gen = {
            let mut g = self.inner.generation.lock().unwrap();
            *g += 1;
            *g
        };
        let me = self.clone();
        tokio::spawn(async move {
            tracing::info!("Nest Pub/Sub listener starting");
            let mut backoff = INITIAL_BACKOFF;
            let mut ensured = false;
            let alive = |me: &NestPubSubListener| me.is_running() && *me.inner.generation.lock().unwrap() == gen;
            while alive(&me) {
                match me.pull_once(&mut ensured).await {
                    Ok(()) => backoff = INITIAL_BACKOFF,
                    Err(e) => {
                        if !alive(&me) {
                            break;
                        }
                        tracing::warn!("Nest Pub/Sub pull error, backing off {backoff:?}: {e:#}");
                        tokio::time::sleep(backoff).await;
                        backoff = (backoff * 2).min(MAX_BACKOFF);
                    }
                }
            }
            tracing::info!("Nest Pub/Sub listener stopped");
        });
    }
}

impl EventSource for NestPubSubListener {
    fn register(&self, sdm_device_name: &str, handler: SdmEventHandler) {
        self.inner.handlers.lock().unwrap().insert(sdm_device_name.to_string(), handler);
        if !self.inner.running.swap(true, Ordering::SeqCst) {
            self.start();
        }
    }
    fn unregister(&self, sdm_device_name: &str) {
        let mut h = self.inner.handlers.lock().unwrap();
        h.remove(sdm_device_name);
        if h.is_empty() {
            self.inner.running.store(false, Ordering::SeqCst);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::sdm::NestSdmConfig;

    fn listener() -> NestPubSubListener {
        // Endpoints nobody answers: the pull loop only backs off, dispatch() is exercised in isolation.
        let client = Arc::new(NestSdmClient::with_endpoints(
            NestSdmConfig { client_id: "c".into(), client_secret: "s".into(), device_access_project_id: "p".into(), refresh_token: "r".into() },
            None,
            "http://127.0.0.1:9/token",
            "http://127.0.0.1:9",
        ));
        NestPubSubListener::with_base(
            client,
            NestPubSubConfig { gcp_project_id: "gcp-p".into(), pubsub_topic: "projects/gcp-p/topics/nest".into(), subscription_name: None },
            "http://127.0.0.1:9",
        )
    }

    fn encode(v: Value) -> String {
        base64::engine::general_purpose::STANDARD.encode(v.to_string())
    }

    fn collect(l: &NestPubSubListener, name: &str) -> Arc<Mutex<Vec<Value>>> {
        let got: Arc<Mutex<Vec<Value>>> = Arc::default();
        let g2 = got.clone();
        l.register(name, Arc::new(move |p| g2.lock().unwrap().push(p)));
        got
    }

    #[tokio::test]
    async fn routes_a_decoded_event_to_the_matching_device_handler() {
        let l = listener();
        let got = collect(&l, "enterprises/p/devices/d1");
        l.dispatch(&encode(json!({"eventId":"ev-1","timestamp":"2026-01-01T00:00:00Z",
            "resourceUpdate":{"name":"enterprises/p/devices/d1","events":{"sdm.devices.events.CameraMotion.Motion":{"eventId":"e"}}}})));
        let g = got.lock().unwrap();
        assert_eq!(g.len(), 1);
        assert_eq!(g[0]["eventId"], "ev-1");
        l.stop();
    }

    #[tokio::test]
    async fn ignores_trait_only_updates_and_unknown_devices() {
        let l = listener();
        let got = collect(&l, "enterprises/p/devices/d1");
        l.dispatch(&encode(json!({"eventId":"ev-2","timestamp":"2026-01-01T00:00:00Z","resourceUpdate":{"name":"enterprises/p/devices/d1","traits":{"x":{}}}})));
        l.dispatch(&encode(json!({"eventId":"ev-3","timestamp":"2026-01-01T00:00:00Z",
            "resourceUpdate":{"name":"enterprises/p/devices/other","events":{"sdm.devices.events.CameraMotion.Motion":{}}}})));
        assert!(got.lock().unwrap().is_empty());
        l.stop();
    }

    #[tokio::test]
    async fn survives_malformed_payloads() {
        let l = listener();
        l.register("enterprises/p/devices/d1", Arc::new(|_| {}));
        l.dispatch("not-base64-json!!!");
        l.dispatch(&base64::engine::general_purpose::STANDARD.encode("{not json"));
        l.stop();
    }

    #[tokio::test]
    async fn starts_with_the_first_handler_and_stops_with_the_last() {
        let l = listener();
        assert!(!l.is_running());
        l.register("a", Arc::new(|_| {}));
        assert!(l.is_running());
        l.register("b", Arc::new(|_| {}));
        l.unregister("a");
        assert!(l.is_running());
        l.unregister("b");
        assert!(!l.is_running());
        assert_eq!(l.subscription_path(), "projects/gcp-p/subscriptions/nunsolar-nest-events");
    }
}

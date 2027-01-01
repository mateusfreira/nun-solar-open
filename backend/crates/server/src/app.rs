//! One NunSolar instance: storage, live publisher, collectors, rule engine.
//! The main server is one; the "Getting started" demo runs a second,
//! completely separate one (own database, simulated home, no credentials).

use std::collections::HashMap;
use std::sync::atomic::{AtomicI64, Ordering};
use std::sync::{Arc, Mutex, Weak};
use std::time::Duration;

use futures_util::future::BoxFuture;
use nunsolar_core::{event_type, now_ms, Device, EventLog, ReadingBatch};
use nunsolar_live::Publisher;
use nunsolar_rules::{self as rules, ActionResult, Executor, Latest, RuleContext};
use nunsolar_store::Store;
use serde_json::Value;
use tokio::sync::mpsc;

use crate::collectors::{CollectorManager, Factory};
use crate::config::Config;
use crate::demo::{self, DemoRuntime};
use crate::onboarding::{Adapter, Sessions, Unavailable, PROVIDER_IDS};

pub struct App {
    pub store: Store,
    pub live: Publisher,
    pub collectors: CollectorManager,
    pub demo: Option<Arc<DemoRuntime>>,
    pub adapters: HashMap<&'static str, Arc<dyn Adapter>>,
    pub sessions: Sessions,
    pub cfg: Config,
    pub start_time: i64,
    devices_rev: AtomicI64,
    /// State owned by feature modules (cast, library, cameras…), one value per type.
    pub ext: Extensions,
    /// Last on/off a rule commanded per device (suppresses re-sends while polls lag).
    last_commanded: Mutex<HashMap<String, (bool, i64)>>,
    http: reqwest::Client,
}

/// One shared value per type, created on first use.
#[derive(Default)]
pub struct Extensions {
    map: Mutex<HashMap<std::any::TypeId, Arc<dyn std::any::Any + Send + Sync>>>,
}

impl Extensions {
    pub fn get<T: Default + Send + Sync + 'static>(&self) -> Arc<T> {
        let mut m = self.map.lock().unwrap_or_else(|p| p.into_inner());
        let v = m.entry(std::any::TypeId::of::<T>()).or_insert_with(|| Arc::new(T::default()) as Arc<dyn std::any::Any + Send + Sync>).clone();
        v.downcast::<T>().expect("extension type")
    }
}

pub fn to_latest(all: &nunsolar_store::LatestAll) -> Latest {
    all.iter()
        .map(|(d, m)| (d.clone(), m.iter().map(|(k, r)| (k.clone(), (r.value, r.timestamp))).collect()))
        .collect()
}

impl App {
    /// Builds the instance and starts its background loops (ingest, rules, retention).
    pub fn start(cfg: Config, store: Store, live: Publisher, demo: Option<Arc<DemoRuntime>>) -> Arc<App> {
        let (tx, mut rx) = mpsc::unbounded_channel::<ReadingBatch>();
        let host = crate::connectors::host(&store, &live, &cfg.server.timezone);
        let factory: Factory = match &demo {
            Some(rt) => rt.factory(),
            None => crate::connectors::factory(host.clone()),
        };
        let adapters: HashMap<&'static str, Arc<dyn Adapter>> = match &demo {
            Some(rt) => demo::adapters(rt).into_iter().map(|a| (a.id(), a)).collect(),
            None => crate::connectors::adapters(host)
                .into_iter()
                .chain(PROVIDER_IDS.iter().map(|id| Arc::new(Unavailable(id)) as Arc<dyn Adapter>))
                .fold(HashMap::new(), |mut m, a| {
                    m.entry(a.id()).or_insert(a);
                    m
                }),
        };
        let app = Arc::new(App {
            store,
            live,
            collectors: CollectorManager::new(factory, tx),
            demo,
            adapters,
            sessions: Sessions::new(),
            cfg,
            start_time: now_ms(),
            devices_rev: AtomicI64::new(now_ms()),
            ext: Extensions::default(),
            last_commanded: Mutex::new(HashMap::new()),
            http: reqwest::Client::builder().timeout(Duration::from_secs(20)).build().expect("http client"),
        });

        let weak = Arc::downgrade(&app);
        tokio::spawn(async move {
            while let Some(batch) = rx.recv().await {
                let Some(app) = weak.upgrade() else { return };
                app.on_reading(batch);
            }
        });
        if !app.cfg.server.read_only {
            tokio::spawn(rule_loop(Arc::downgrade(&app)));
            tokio::spawn(retention_loop(Arc::downgrade(&app)));
        }
        app
    }

    pub fn is_demo(&self) -> bool {
        self.demo.is_some()
    }

    /// Stores a batch, publishes it live, and records that the device spoke.
    pub fn on_reading(&self, batch: ReadingBatch) {
        if !batch.is_valid() {
            tracing::warn!(device = %batch.device_id, "dropping invalid reading batch");
            return;
        }
        if let Err(e) = self.store.insert_batch(&batch) {
            tracing::error!("storing readings failed: {e:#}");
            return;
        }
        self.live.publish_readings(&batch);
        let _ = self.store.update_last_seen(&batch.device_id, batch.timestamp);
        self.collectors.note_reading(&batch.device_id, batch.timestamp);
        // Battery banks are estimated from the batteries in them that report.
        for derived in crate::connectors::derived_batches(self, &batch) {
            self.on_reading(derived);
        }
    }

    pub fn emit_event(&self, e: EventLog) {
        match self.store.insert_event(&e) {
            Ok(saved) => self.live.publish_event(&saved),
            Err(err) => tracing::error!("storing event failed: {err:#}"),
        }
    }

    /// Browsers re-fetch /api/devices when this changes.
    pub fn devices_changed(&self) {
        let rev = self.devices_rev.fetch_add(1, Ordering::SeqCst) + 1;
        self.live.bump_devices(rev);
    }

    pub fn timezone(&self) -> String {
        self.store.setting("timezone").ok().flatten().filter(|t| !t.is_empty()).unwrap_or_else(|| self.cfg.server.timezone.clone())
    }

    pub fn start_all_collectors(&self) {
        if self.cfg.server.read_only {
            return;
        }
        for d in self.store.devices().unwrap_or_default() {
            self.collectors.start(&d);
        }
    }

    pub fn device_name(&self, id: &str) -> Option<String> {
        self.store.device(id).ok().flatten().map(|d| d.name)
    }

    /// Sends commands to a device. In demo mode the simulated home answers.
    pub async fn device_command(&self, device: &Device, commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
        if self.cfg.server.read_only {
            return Err((403, "This is a read-only copy: device commands are disabled".into()));
        }
        if let Some(rt) = &self.demo {
            return rt.apply_command(device, commands).map_err(|e| (400, e));
        }
        crate::connectors::command(self, device, commands).await
    }

    async fn telegram(&self, text: &str, chat_override: Option<&str>) -> anyhow::Result<()> {
        let s = self.store.settings()?;
        let token = s.get("telegram_bot_token").filter(|t| !t.is_empty()).ok_or_else(|| anyhow::anyhow!("Telegram bot token not configured"))?;
        let chat = chat_override
            .filter(|c| !c.is_empty())
            .map(str::to_string)
            .or_else(|| s.get("telegram_chat_id").filter(|c| !c.is_empty()).cloned())
            .ok_or_else(|| anyhow::anyhow!("No chat ID configured"))?;
        if self.is_demo() {
            tracing::info!("demo: Telegram message not sent: {text}");
            return Ok(());
        }
        send_telegram(&self.http, token, &chat, text).await
    }

    pub async fn telegram_test(&self) -> Result<(), (u16, String)> {
        let s = self.store.settings().unwrap_or_default();
        if s.get("telegram_bot_token").map_or(true, |t| t.is_empty()) {
            return Err((400, "Telegram bot token not configured".into()));
        }
        if s.get("telegram_chat_id").map_or(true, |t| t.is_empty()) {
            return Err((400, "Telegram chat ID not configured".into()));
        }
        self.telegram("NunSolar test notification — Telegram integration is working!", None).await.map_err(|e| {
            let m = e.to_string();
            (502, if m.starts_with("Telegram API error") { m } else { format!("Failed to reach Telegram: {m}") })
        })
    }

    pub fn executor(self: &Arc<Self>) -> AppExecutor {
        AppExecutor { app: Arc::downgrade(self) }
    }
}

pub async fn send_telegram(http: &reqwest::Client, token: &str, chat: &str, text: &str) -> anyhow::Result<()> {
    let base = std::env::var("TELEGRAM_API_BASE").unwrap_or_else(|_| "https://api.telegram.org".into());
    let res = http.post(format!("{base}/bot{token}/sendMessage")).json(&serde_json::json!({"chat_id": chat, "text": text})).send().await?;
    if !res.status().is_success() {
        let status = res.status().as_u16();
        let body = res.text().await.unwrap_or_default();
        anyhow::bail!("Telegram API error: {status} {body}");
    }
    Ok(())
}

const COMMAND_ECHO_MS: i64 = 10 * 60 * 1000;

pub struct AppExecutor {
    app: Weak<App>,
}

impl Executor for AppExecutor {
    fn execute<'a>(&'a self, action: &'a Value, ctx: Option<&'a RuleContext>) -> BoxFuture<'a, anyhow::Result<ActionResult>> {
        Box::pin(async move {
            let app = self.app.upgrade().ok_or_else(|| anyhow::anyhow!("server stopping"))?;
            let kind = action.get("type").and_then(Value::as_str).unwrap_or("");
            let target = action.get("targetDeviceId").and_then(Value::as_str);
            let payload = action.get("payload").cloned().unwrap_or(Value::Null);
            let device_of = |id: Option<&str>, what: &str| -> anyhow::Result<Device> {
                let id = id.ok_or_else(|| anyhow::anyhow!("No target device ID for {what}"))?;
                app.store.device(id)?.ok_or_else(|| anyhow::anyhow!("Device {id} not found"))
            };
            match kind {
                "tuya_set_state" | "tcl_set_state" => {
                    let device = device_of(target, kind)?;
                    let cmds = rules::commands_of(&payload)
                        .ok_or_else(|| anyhow::anyhow!("Invalid {kind} payload: expected \"commands\" array or \"code\"+\"value\""))?;
                    let desired = cmds.iter().find(|(c, _)| c == "switch_1" || c == "switch").and_then(|(_, v)| rules::normalize_bool(v));
                    if kind == "tuya_set_state" {
                        if let Some(want) = desired {
                            let echo = app.last_commanded.lock().unwrap().get(&device.id).copied();
                            let in_state = match echo {
                                Some((v, at)) if now_ms() - at < COMMAND_ECHO_MS => v == want,
                                _ => app
                                    .store
                                    .latest_by_device(&device.id)?
                                    .iter()
                                    .find(|r| r.metric_name == "switch_state")
                                    .map_or(false, |r| (r.value == 1.0) == want),
                            };
                            if in_state {
                                return Ok(ActionResult::Skipped);
                            }
                        }
                    }
                    let mut res = app.device_command(&device, &cmds).await;
                    if res.is_err() && kind == "tuya_set_state" {
                        tokio::time::sleep(Duration::from_millis(800)).await;
                        res = app.device_command(&device, &cmds).await;
                    }
                    res.map_err(|(_, e)| anyhow::anyhow!(e))?;
                    if let Some(want) = desired {
                        app.last_commanded.lock().unwrap().insert(device.id.clone(), (want, now_ms()));
                    }
                    Ok(ActionResult::Executed)
                }
                "bambu_command" => {
                    let device = device_of(target, kind)?;
                    let command = payload.get("command").and_then(Value::as_str).filter(|c| !c.is_empty());
                    let command = command.ok_or_else(|| anyhow::anyhow!("Invalid bambu_command payload: expected \"command\""))?;
                    let (code, value) = match command {
                        "light_on" => ("light", Value::Bool(true)),
                        "light_off" => ("light", Value::Bool(false)),
                        c => (c, Value::Bool(true)),
                    };
                    app.device_command(&device, &[(code.to_string(), value)]).await.map_err(|(_, e)| anyhow::anyhow!(e))?;
                    Ok(ActionResult::Executed)
                }
                "log_event" => {
                    let msg = payload.get("message").and_then(Value::as_str).unwrap_or("");
                    tracing::info!(action = "log_event", "{}", rules::render_template(msg, ctx));
                    Ok(ActionResult::Executed)
                }
                "webhook" => {
                    let url = payload.get("url").and_then(Value::as_str).ok_or_else(|| anyhow::anyhow!("Webhook has no url"))?;
                    if app.is_demo() {
                        return Ok(ActionResult::Executed);
                    }
                    let method = payload.get("method").and_then(Value::as_str).unwrap_or("POST");
                    let mut req = app.http.request(method.parse().unwrap_or(reqwest::Method::POST), url);
                    if let Some(b) = payload.get("body").filter(|b| !b.is_null()) {
                        req = req.json(b);
                    }
                    let res = req.send().await?;
                    if !res.status().is_success() {
                        anyhow::bail!("Webhook failed: {} {}", res.status().as_u16(), res.status().canonical_reason().unwrap_or(""));
                    }
                    Ok(ActionResult::Executed)
                }
                "ecoflow_set_quota" => {
                    let cfg = action.get("config").cloned().unwrap_or(Value::Null);
                    let id = cfg.get("deviceId").and_then(Value::as_str).ok_or_else(|| anyhow::anyhow!("No device ID for ecoflow_set_quota"))?;
                    if app.is_demo() {
                        return Ok(ActionResult::Executed);
                    }
                    crate::connectors::ecoflow_set_quota(&app, id, &cfg).await?;
                    Ok(ActionResult::Executed)
                }
                "telegram_message" => {
                    let msg = payload.get("message").and_then(Value::as_str).filter(|m| !m.is_empty());
                    let msg = msg.ok_or_else(|| anyhow::anyhow!("No message for telegram_message"))?;
                    let chat = payload.get("chatId").and_then(Value::as_str);
                    app.telegram(&rules::render_template(msg, ctx), chat).await?;
                    Ok(ActionResult::Executed)
                }
                other => anyhow::bail!("unknown action type \"{other}\""),
            }
        })
    }
}

async fn rule_loop(weak: Weak<App>) {
    let interval = match weak.upgrade() {
        Some(a) => a.cfg.server.rule_eval_interval_ms.max(500),
        None => return,
    };
    let mut previous: Option<Latest> = None;
    let mut pending = rules::PendingRetries::default();
    loop {
        tokio::time::sleep(Duration::from_millis(interval)).await;
        let Some(app) = weak.upgrade() else { return };
        if let Err(e) = rule_tick(&app, &mut previous, &mut pending).await {
            tracing::error!("rule evaluation error: {e:#}");
        }
    }
}

async fn rule_tick(app: &Arc<App>, previous: &mut Option<Latest>, pending: &mut rules::PendingRetries) -> anyhow::Result<()> {
    let latest = to_latest(&app.store.latest_all(None)?);
    let prev = previous.replace(latest.clone());
    let rules_on: Vec<_> = app.store.rules()?.into_iter().filter(|r| r.enabled).collect();
    if rules_on.is_empty() {
        return Ok(());
    }
    let now = now_ms();
    let tz = app.timezone();
    let firing: Vec<_> = rules_on
        .iter()
        .filter(|r| !(r.last_triggered.map_or(false, |t| now - t < r.cooldown_ms)))
        .filter(|r| rules::evaluate(&r.condition, &latest, prev.as_ref(), &tz, now))
        .collect();
    if firing.is_empty() {
        return Ok(());
    }
    let conflicted = rules::conflicted_devices(&firing);
    let warned = Mutex::new(std::collections::HashSet::new());
    let executor = app.executor();
    for rule in firing {
        tracing::info!(rule = %rule.name, "rule triggered");
        app.store.set_rule_last_triggered(&rule.id, now)?;
        let mut context = rules::condition_context(&rule.condition, &latest, prev.as_ref());
        if let Some(c) = context.as_mut() {
            if let Some(id) = &c.device_id {
                c.device = Some(app.device_name(id).unwrap_or_else(|| id.clone()));
            }
        }
        let emit = |e: EventLog| app.emit_event(e);
        let is_conflicted = |a: &Value| -> bool {
            let Some((dev, _)) = rules::switch_target_of(a) else { return false };
            if !conflicted.contains(&dev) {
                return false;
            }
            if warned.lock().unwrap().insert(dev.clone()) {
                let mut e = EventLog::new(
                    event_type::ACTION_FAILED,
                    format!("Conflicting rules want device {dev} both ON and OFF this cycle — command skipped (fix the rules)"),
                    now,
                );
                e.metadata = Some(serde_json::json!({"deviceId": dev}));
                app.emit_event(e);
            }
            true
        };
        // A retry of the same firing (within its cooldown) skips the steps already done.
        let skip = pending.skip_for(rule, now);
        let run = rules::run_rule_actions(
            rule,
            &executor,
            rules::RunOptions {
                is_conflicted: Some(&is_conflicted),
                emit: Some(&emit),
                now,
                context,
                skip_steps: skip.as_ref(),
            },
        )
        .await;
        pending.record(rule, now, skip.as_ref(), &run);
        if run.any_failed {
            let retry = rule.retry_after_ms.unwrap_or(rules::DEFAULT_RETRY_AFTER_MS);
            if retry < rule.cooldown_ms {
                app.store.set_rule_last_triggered(&rule.id, now + retry - rule.cooldown_ms)?;
            }
        }
    }
    Ok(())
}

async fn retention_loop(weak: Weak<App>) {
    loop {
        let Some(app) = weak.upgrade() else { return };
        let days = app.cfg.server.data_retention_days.max(1);
        if let Err(e) = app.store.cleanup_readings(days * 86_400_000) {
            tracing::warn!("retention cleanup failed: {e:#}");
        }
        drop(app);
        tokio::time::sleep(Duration::from_secs(24 * 3600)).await;
    }
}

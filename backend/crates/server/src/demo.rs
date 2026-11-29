//! Demo mode runtime: the simulated home, the collectors that report from it,
//! and the onboarding adapters that "find" its devices. Nothing in here opens
//! a socket to a device.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};
use std::time::Duration;

use nunsolar_core::{now_ms, Device, ReadingBatch};
use nunsolar_demo::catalogue::{self, DemoFound};
use nunsolar_demo::home::{role_for, DemoHome};
use serde_json::{json, Value};
use tokio::sync::Notify;

use crate::collectors::{Collector, Factory, Sink};
use crate::config::DemoConfig;
use crate::onboarding::{descriptor, Adapter, AdapterResult, FoundDevice, OnboardingError, ProviderState};

#[derive(Debug, Clone)]
pub struct DemoAccount {
    pub label: String,
    pub extra: HashMap<String, String>,
}

pub struct DemoRuntime {
    pub home: Arc<Mutex<DemoHome>>,
    pub accounts: Mutex<HashMap<String, DemoAccount>>,
    emit_now: Arc<Notify>,
    cfg: DemoConfig,
}

impl DemoRuntime {
    pub fn new(cfg: DemoConfig) -> Arc<Self> {
        Arc::new(DemoRuntime {
            home: Arc::new(Mutex::new(DemoHome::new(now_ms(), cfg.real_clock))),
            accounts: Mutex::new(HashMap::new()),
            emit_now: Arc::new(Notify::new()),
            cfg,
        })
    }

    pub async fn delay(&self) {
        if self.cfg.delay_ms > 0 {
            tokio::time::sleep(Duration::from_millis(self.cfg.delay_ms)).await;
        }
    }

    /// Every device that reports anything gets a simulated collector.
    pub fn factory(self: &Arc<Self>) -> Factory {
        let rt = self.clone();
        Arc::new(move |d: &Device| {
            role_for(&d.kind, &d.name)?;
            Some(Box::new(SimulatedCollector { device: d.clone(), rt: rt.clone() }) as Box<dyn Collector>)
        })
    }

    /// A dashboard / rule command applied to the simulated device.
    pub fn apply_command(&self, device: &Device, commands: &[(String, Value)]) -> Result<Value, String> {
        let ok = self.home.lock().unwrap().apply_command(&device.id, commands);
        if !ok {
            return Err(format!("Commands not supported for this device in demo mode: {}", device.kind));
        }
        // Report right away so the screen follows the click.
        self.emit_now.notify_waiters();
        let cmds: Vec<Value> = commands.iter().map(|(c, v)| json!({"code": c, "value": v})).collect();
        Ok(json!({"success": true, "deviceId": device.id, "commands": cmds, "via": "demo"}))
    }

    /// The device rows of the whole simulated home.
    pub fn full_home_devices(&self) -> Vec<Device> {
        let mut by_id: Vec<Device> = vec![];
        for (_, f) in catalogue::full_home() {
            let (d, extras) = catalogue::build_devices(&f, &f.name.clone(), &mut || uuid::Uuid::new_v4().to_string());
            for x in std::iter::once(d).chain(extras) {
                by_id.retain(|e| e.id != x.id);
                by_id.push(x);
            }
        }
        by_id
    }

    /// Forget sign-ins and put the simulated home back to its opening numbers.
    pub fn reset(&self) {
        self.accounts.lock().unwrap().clear();
        self.home.lock().unwrap().reset();
    }
}

struct SimulatedCollector {
    device: Device,
    rt: Arc<DemoRuntime>,
}

/// Detaches the device from the simulation when its collector task ends.
struct Attached {
    home: Arc<Mutex<DemoHome>>,
    id: String,
}
impl Drop for Attached {
    fn drop(&mut self) {
        self.home.lock().unwrap().detach(&self.id);
    }
}

impl Collector for SimulatedCollector {
    fn run(self: Box<Self>, sink: Sink) -> futures_util::future::BoxFuture<'static, anyhow::Result<()>> {
        Box::pin(async move {
            let d = self.device;
            let rt = self.rt;
            rt.home.lock().unwrap().attach(&d.id, &d.name, &d.kind, d.metadata.as_ref());
            let _guard = Attached { home: rt.home.clone(), id: d.id.clone() };
            tokio::time::sleep(Duration::from_millis(rt.cfg.first_reading_ms)).await;
            loop {
                let now = now_ms();
                let readings = rt.home.lock().unwrap().readings_for(&d.id, now);
                if !readings.is_empty() {
                    let _ = sink.send(ReadingBatch { device_id: d.id.clone(), timestamp: now, readings });
                }
                tokio::select! {
                    _ = tokio::time::sleep(Duration::from_millis(rt.cfg.interval_ms)) => {}
                    _ = rt.emit_now.notified() => {}
                }
            }
        })
    }
}

// ── Onboarding adapters ─────────────────────────────────────────────────

fn mask(key: &str) -> String {
    let chars: Vec<char> = key.chars().collect();
    if chars.len() <= 4 {
        "••••".into()
    } else {
        format!("{}…{}", chars[..2].iter().collect::<String>(), chars[chars.len() - 2..].iter().collect::<String>())
    }
}

/// Demo accepts any credentials, except a secret typed as "wrong" (to show the error path).
fn refuse_wrong_secret(provider: &str, creds: &HashMap<String, String>) -> Result<(), OnboardingError> {
    let Some(d) = descriptor(provider) else { return Ok(()) };
    for f in d.fields.iter().filter(|f| f.kind == "secret") {
        if creds.get(f.key).map_or(false, |v| v.trim().eq_ignore_ascii_case("wrong")) {
            return Err(OnboardingError::new(
                "bad_credentials",
                format!("{} did not accept these credentials. Check them and try again.", d.brand),
            )
            .field(f.key));
        }
    }
    Ok(())
}

pub struct DemoAdapter {
    pub id: &'static str,
    pub rt: Arc<DemoRuntime>,
}

impl DemoAdapter {
    fn to_found(&self, item: DemoFound, devices: &[Device]) -> FoundDevice {
        let existing = devices
            .iter()
            .find(|d| d.metadata.as_ref().and_then(|m| m.get("demoId")).and_then(Value::as_str) == Some(item.demo_id.as_str()));
        FoundDevice {
            name: existing.map(|e| e.name.clone()).unwrap_or_else(|| item.name.clone()),
            kind: item.kind.clone(),
            model: item.model.clone(),
            detail: item.detail.clone(),
            online: item.online,
            mode: item.mode.map(str::to_string),
            already_added: existing.is_some(),
            existing_device_id: existing.map(|e| e.id.clone()),
            payload: item,
        }
    }

    fn list(&self, account: &DemoAccount) -> Vec<DemoFound> {
        match self.id {
            "felicity" => vec![catalogue::felicity()],
            "ecoflow" => vec![catalogue::ecoflow()],
            "srne" => vec![catalogue::srne(account.extra.get("clientId").map(String::as_str).unwrap_or("WIFI-DEMO0001"))],
            "tuya" => catalogue::tuya_list(),
            "tcl" => catalogue::tcl_list(),
            _ => vec![],
        }
    }

    fn account_label(&self, c: &HashMap<String, String>) -> DemoAccount {
        let g = |k: &str| c.get(k).map(|v| v.trim().to_string()).unwrap_or_default();
        let mut extra = HashMap::new();
        let label = match self.id {
            "ecoflow" | "tuya" => mask(&g("accessKey")),
            "srne" => {
                extra.insert("clientId".to_string(), g("clientId"));
                g("username")
            }
            _ => g("username"),
        };
        DemoAccount { label, extra }
    }
}

impl Adapter for DemoAdapter {
    fn id(&self) -> &'static str {
        self.id
    }

    fn state(&self) -> ProviderState {
        let saved = self.rt.accounts.lock().unwrap().get(self.id).cloned();
        let remembers = matches!(self.id, "felicity" | "ecoflow" | "srne" | "tuya" | "tcl");
        ProviderState {
            available: true,
            unavailable_reason: None,
            connected: remembers && saved.is_some(),
            account_label: if remembers { saved.map(|s| s.label) } else { None },
        }
    }

    fn connect<'a>(
        &'a self,
        creds: Option<HashMap<String, String>>,
        devices: Vec<Device>,
    ) -> futures_util::future::BoxFuture<'a, Result<AdapterResult, OnboardingError>> {
        Box::pin(async move {
            self.rt.delay().await;
            let g = |c: &HashMap<String, String>, k: &str| c.get(k).map(|v| v.trim().to_string()).unwrap_or_default();
            match self.id {
                "felicity" | "ecoflow" | "srne" | "tuya" | "tcl" => {
                    let mut saved = self.rt.accounts.lock().unwrap().get(self.id).cloned();
                    if let Some(c) = &creds {
                        refuse_wrong_secret(self.id, c)?;
                        let acc = self.account_label(c);
                        self.rt.accounts.lock().unwrap().insert(self.id.to_string(), acc.clone());
                        saved = Some(acc);
                    }
                    let Some(acc) = saved else {
                        return Err(OnboardingError::new(
                            "not_configured",
                            "No account is connected for this connector yet. Send the credentials.",
                        ));
                    };
                    let items = self.list(&acc);
                    let cloud = items.iter().filter(|i| i.mode == Some("cloud")).count();
                    let warnings = if self.id == "tuya" && cloud > 0 {
                        vec![json!({"code":"tuya_cloud_devices","message": format!(
                            "{cloud} device{} not on this network and will be read through the Tuya cloud (about 288 calls per device per day).",
                            if cloud == 1 { " is" } else { "s are" })})]
                    } else {
                        vec![]
                    };
                    Ok(AdapterResult {
                        account_label: acc.label,
                        devices: items.into_iter().map(|i| self.to_found(i, &devices)).collect(),
                        warnings,
                    })
                }
                "jbd" => Ok(AdapterResult {
                    account_label: "Bluetooth".into(),
                    devices: catalogue::bms_list().into_iter().map(|i| self.to_found(i, &devices)).collect(),
                    warnings: vec![],
                }),
                "nest" => Err(OnboardingError::new(
                    "not_configured",
                    "Google Nest is not connected yet. Connect your Google account in Settings → Google Nest, then come back to add its cameras.",
                )),
                single => {
                    let Some(c) = creds else {
                        return Err(OnboardingError::new("invalid_input", "Send the details of the device to connect."));
                    };
                    refuse_wrong_secret(self.id, &c)?;
                    let (label, item) = match single {
                        "intelbras" => {
                            let host = g(&c, "host");
                            let port = g(&c, "port").parse().unwrap_or(80);
                            let user = Some(g(&c, "username")).filter(|u| !u.is_empty()).unwrap_or_else(|| "admin".into());
                            (host.clone(), catalogue::camera(&host, port, &user))
                        }
                        "bambu" => {
                            let host = g(&c, "host");
                            (host.clone(), catalogue::printer(&host, &g(&c, "serial").to_uppercase()))
                        }
                        "byd" => {
                            let url = g(&c, "bridgeUrl");
                            let host = url.split("://").nth(1).map(|r| r.split('/').next().unwrap_or(r).to_string()).unwrap_or(url);
                            (host, catalogue::car())
                        }
                        _ => {
                            let name = g(&c, "name");
                            (name.clone(), catalogue::label_printer(&name, &g(&c, "model")))
                        }
                    };
                    Ok(AdapterResult { account_label: label, devices: vec![self.to_found(item, &devices)], warnings: vec![] })
                }
            }
        })
    }

    fn scan<'a>(&'a self, devices: Vec<Device>) -> Option<futures_util::future::BoxFuture<'a, Result<Vec<Value>, OnboardingError>>> {
        if self.id != "intelbras" {
            return None;
        }
        Some(Box::pin(async move {
            self.rt.delay().await;
            let known: Vec<String> = devices
                .iter()
                .filter(|d| d.kind == "intelbras_camera")
                .filter_map(|d| d.conn_str("host").map(str::to_string))
                .collect();
            Ok(catalogue::CAMERAS
                .iter()
                .map(|(h, n)| json!({"host": h, "name": n, "alreadyAdded": known.iter().any(|k| k == h)}))
                .collect())
        }))
    }

    fn add<'a>(&'a self, items: Vec<(FoundDevice, String)>) -> futures_util::future::BoxFuture<'a, Vec<Result<(Device, Vec<Device>), OnboardingError>>> {
        Box::pin(async move {
            self.rt.delay().await;
            items
                .into_iter()
                .map(|(f, name)| Ok(catalogue::build_devices(&f.payload, &name, &mut || uuid::Uuid::new_v4().to_string())))
                .collect()
        })
    }
}

pub fn adapters(rt: &Arc<DemoRuntime>) -> Vec<Arc<dyn Adapter>> {
    crate::onboarding::PROVIDER_IDS
        .iter()
        .map(|id| Arc::new(DemoAdapter { id, rt: rt.clone() }) as Arc<dyn Adapter>)
        .collect()
}

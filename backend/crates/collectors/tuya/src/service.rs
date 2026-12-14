//! What the server wires: the shared cloud client (rebuilt when the keys in
//! settings change, call count persisted in settings), per-device LAN clients
//! (shared by the collector and commands), collector construction, command
//! routing (LAN first, cloud fallback) and LAN rediscovery.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;

use nunsolar_collector_common::{parse_int_prefix, poll_secs, Device, Host, HostRef};
use serde_json::{json, Value};
use tokio::sync::Notify;

use crate::collector::{OnIpStale, TuyaCollector, TuyaFallback};
use crate::local::{LocalOptions, TuyaLocalClient};
use crate::scanner::{scan_local_devices, ScannedTuyaDevice};
use crate::cloud::TuyaCloudUsage;
use crate::{DpStatus, TuyaClient, TuyaCloudClient, UsageStore, CLOUD_POLL_FLOOR_MS, DEFAULT_BASE_URL, DEFAULT_TUYA_DAILY_BUDGET};

pub const DAY_KEY: &str = "tuya_cloud_usage_day";
pub const COUNT_KEY: &str = "tuya_cloud_usage_count";

/// The persisted daily call counter every cloud client shares.
pub struct HostUsageStore(pub HostRef);

impl UsageStore for HostUsageStore {
    fn load(&self) -> Option<(String, u32)> {
        let s = self.0.settings();
        let day = s.get(DAY_KEY).filter(|d| !d.is_empty())?.clone();
        let count = s.get(COUNT_KEY).and_then(|c| parse_int_prefix(c))?;
        Some((day, count.max(0) as u32))
    }
    fn save(&self, day: &str, count: u32) {
        let mut m = BTreeMap::new();
        m.insert(DAY_KEY.to_string(), day.to_string());
        m.insert(COUNT_KEY.to_string(), count.to_string());
        self.0.set_settings(m);
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CloudKeys {
    pub access_key: String,
    pub secret_key: String,
    pub base_url: String,
}

pub fn saved_keys(settings: &BTreeMap<String, String>) -> Option<CloudKeys> {
    let ak = settings.get("tuya_access_key").filter(|v| !v.is_empty())?.clone();
    Some(CloudKeys {
        access_key: ak,
        secret_key: settings.get("tuya_secret_key").cloned().unwrap_or_default(),
        base_url: settings.get("tuya_base_url").filter(|v| !v.is_empty()).cloned().unwrap_or_else(|| DEFAULT_BASE_URL.to_string()),
    })
}

pub fn daily_budget(settings: &BTreeMap<String, String>) -> u32 {
    settings.get("tuya_cloud_daily_budget").and_then(|v| parse_int_prefix(v)).filter(|n| *n > 0).map_or(DEFAULT_TUYA_DAILY_BUDGET, |n| n as u32)
}

/// `tuya_poll_interval` (default 60 s).
pub fn poll_interval(settings: &BTreeMap<String, String>) -> Duration {
    poll_secs(settings, "tuya_poll_interval", 60)
}

/// The cloud is never polled faster than every 5 minutes.
pub fn cloud_interval(settings: &BTreeMap<String, String>) -> Duration {
    poll_interval(settings).max(Duration::from_millis(CLOUD_POLL_FLOOR_MS))
}

type CloudSlot = Option<((CloudKeys, u32), Arc<TuyaCloudClient>)>;

fn cloud_slot() -> &'static Mutex<CloudSlot> {
    static S: OnceLock<Mutex<CloudSlot>> = OnceLock::new();
    S.get_or_init(|| Mutex::new(None))
}

/// The live cloud client for the keys in settings (None without keys).
pub fn cloud_client(host: &HostRef) -> Option<Arc<TuyaCloudClient>> {
    let s = host.settings();
    let keys = saved_keys(&s)?;
    let budget = daily_budget(&s);
    let mut slot = cloud_slot().lock().unwrap();
    if let Some((k, c)) = slot.as_ref() {
        if *k == (keys.clone(), budget) {
            return Some(c.clone());
        }
    }
    let c = Arc::new(TuyaCloudClient::http(&keys.access_key, &keys.secret_key, &keys.base_url, budget, Some(Arc::new(HostUsageStore(host.clone())))));
    *slot = Some(((keys, budget), c.clone()));
    Some(c)
}

/// Today's cloud spend as `/api/tuya-bridge` reports it (`cloudUsage`): null without cloud keys.
pub fn cloud_usage(host: &HostRef) -> Value {
    cloud_client(host).map_or(Value::Null, |c| usage_json(&c.usage()))
}

/// `cloudUsage` on the wire: camelCase, pause times as ISO-8601 UTC (what a browser parses).
pub fn usage_json(u: &TuyaCloudUsage) -> Value {
    let iso = |ms: i64| chrono::DateTime::from_timestamp_millis(ms).map(|d| d.to_rfc3339_opts(chrono::SecondsFormat::Millis, true));
    json!({
        "day": u.day,
        "calls": u.calls,
        "budget": u.budget,
        "commandReserve": u.command_reserve,
        "pausedUntil": u.paused_until.and_then(iso),
        "readsPausedUntil": u.reads_paused_until.and_then(iso),
    })
}

/// A throwaway client for keys being tried (onboarding), counted against the same budget.
pub fn candidate_client(host: &HostRef, keys: &CloudKeys) -> TuyaCloudClient {
    TuyaCloudClient::http(&keys.access_key, &keys.secret_key, &keys.base_url, daily_budget(&host.settings()), Some(Arc::new(HostUsageStore(host.clone()))))
}

/// LAN client options from a `tuya_local` device row (None without key or address).
pub fn local_options(d: &Device) -> Option<LocalOptions> {
    let ci = &d.connection_info;
    let s = |k: &str| ci.get(k).and_then(Value::as_str).filter(|v| !v.is_empty()).map(str::to_string);
    let local_key = s("localKey")?;
    let ip = s("ip")?;
    let dp_mapping = ci.get("dpMapping").and_then(Value::as_object).map(|m| {
        m.iter().filter_map(|(k, v)| v.as_str().map(|v| (k.clone(), v.to_string()))).collect::<BTreeMap<_, _>>()
    });
    Some(LocalOptions {
        device_id: s("deviceId").unwrap_or_default(),
        local_key,
        ip,
        port: ci.get("port").and_then(Value::as_u64).map(|p| p as u16),
        protocol_version: ci.get("protocolVersion").map(|v| v.as_str().map(str::to_string).unwrap_or_else(|| v.to_string())),
        dp_mapping,
        device_type: Some(d.kind.clone()),
        device_name: Some(d.name.clone()),
    })
}

type LocalMap = HashMap<String, (String, Arc<TuyaLocalClient>)>;

fn locals() -> &'static Mutex<LocalMap> {
    static S: OnceLock<Mutex<LocalMap>> = OnceLock::new();
    S.get_or_init(|| Mutex::new(HashMap::new()))
}

/// The LAN client of a device, shared by its collector and commands; rebuilt
/// when the row's connection details change. Ok(None) when it has no key/address.
pub fn local_client(d: &Device) -> Result<Option<Arc<TuyaLocalClient>>, String> {
    let Some(opts) = local_options(d) else { return Ok(None) };
    let fp = format!("{}|{}", d.connection_info, d.name);
    let mut m = locals().lock().unwrap();
    if let Some((f, c)) = m.get(&d.id) {
        if *f == fp {
            return Ok(Some(c.clone()));
        }
    }
    let c = Arc::new(TuyaLocalClient::new(opts).map_err(|e| format!("{e:#}"))?);
    m.insert(d.id.clone(), (fp, c.clone()));
    Ok(Some(c))
}

fn restarts() -> &'static Mutex<HashMap<String, Arc<Notify>>> {
    static S: OnceLock<Mutex<HashMap<String, Arc<Notify>>>> = OnceLock::new();
    S.get_or_init(|| Mutex::new(HashMap::new()))
}

/// Notified when rediscovery changed this device's address.
pub fn restart_handle(device_id: &str) -> Arc<Notify> {
    restarts().lock().unwrap().entry(device_id.to_string()).or_insert_with(|| Arc::new(Notify::new())).clone()
}

fn is_cloud(d: &Device) -> bool {
    d.connection_type() == "tuya_cloud"
}

/// The collector for a Tuya device, or why it cannot be read.
pub fn build_collector(d: &Device, host: &HostRef) -> Result<TuyaCollector, String> {
    let s = host.settings();
    let tuya_id = d.conn_str("deviceId").unwrap_or("").to_string();
    let dp_mapping = local_options(d).and_then(|o| o.dp_mapping).or_else(|| {
        d.connection_info.get("dpMapping").and_then(Value::as_object).map(|m| m.iter().filter_map(|(k, v)| v.as_str().map(|v| (k.clone(), v.to_string()))).collect())
    });
    let cloud = cloud_client(host);
    if is_cloud(d) {
        let c = cloud.ok_or_else(|| "The Tuya cloud keys are not configured, so a device read through the cloud cannot be read. Connect Tuya first.".to_string())?;
        return Ok(TuyaCollector::new(&d.id, &tuya_id, dp_mapping, cloud_interval(&s), c, None).with_cloud_mode());
    }
    let local = local_client(d)?.ok_or_else(|| "The local key or the network address of this Tuya device is missing.".to_string())?;
    let fallback = cloud.map(|c| TuyaFallback { client: c as Arc<dyn TuyaClient>, poll_interval: cloud_interval(&s) });
    let h = host.clone();
    let on_stale: OnIpStale = Arc::new(move |dev, tuya| {
        let h = h.clone();
        Box::pin(async move { rediscover(&h, &dev, &tuya).await })
    });
    Ok(TuyaCollector::new(&d.id, &tuya_id, dp_mapping, poll_interval(&s), local, fallback).with_rediscovery(on_stale, restart_handle(&d.id)))
}

/// Updates the rows of registered Tuya devices heard at a new address.
/// Returns the ids of the devices that changed (their collectors are told to restart).
pub fn apply_scan(host: &dyn Host, scanned: &[ScannedTuyaDevice]) -> Vec<String> {
    let mut changed = vec![];
    for s in scanned {
        let devices = host.devices();
        let Some(mut d) = devices.into_iter().find(|d| d.kind.starts_with("tuya_") && d.conn_str("deviceId") == Some(s.gw_id.as_str())) else {
            continue;
        };
        if d.conn_str("ip") == Some(s.ip.as_str()) {
            continue;
        }
        tracing::info!(device = %d.id, old = ?d.conn_str("ip"), new = %s.ip, "Tuya device IP changed, updating");
        if let Some(obj) = d.connection_info.as_object_mut() {
            obj.insert("ip".into(), json!(s.ip));
            if !s.version.is_empty() {
                obj.insert("protocolVersion".into(), json!(s.version));
            }
        }
        host.update_device(&d);
        restart_handle(&d.id).notify_one();
        changed.push(d.id.clone());
    }
    changed
}

struct Rediscovery {
    in_flight: HashSet<String>,
    last_at: Option<std::time::Instant>,
}

fn rediscovery() -> &'static Mutex<Rediscovery> {
    static S: OnceLock<Mutex<Rediscovery>> = OnceLock::new();
    S.get_or_init(|| Mutex::new(Rediscovery { in_flight: HashSet::new(), last_at: None }))
}

const REDISCOVERY_COOLDOWN: Duration = Duration::from_secs(60);

/// LAN auto-rediscovery after a device became unreachable: at most one scan a
/// minute overall, one at a time per device.
pub async fn rediscover(host: &HostRef, device_id: &str, tuya_id: &str) {
    {
        let mut r = rediscovery().lock().unwrap();
        if r.in_flight.contains(tuya_id) || r.last_at.map_or(false, |t| t.elapsed() < REDISCOVERY_COOLDOWN) {
            return;
        }
        r.in_flight.insert(tuya_id.to_string());
        r.last_at = Some(std::time::Instant::now());
    }
    tracing::info!(device = %device_id, tuya = %tuya_id, "Tuya device unreachable — starting LAN auto-rediscovery");
    let scanned = scan_local_devices(Duration::from_secs(6)).await;
    let changed = apply_scan(host.as_ref(), &scanned);
    tracing::info!(found = scanned.len(), changed = changed.len(), "Tuya LAN scan complete");
    rediscovery().lock().unwrap().in_flight.remove(tuya_id);
}

/// Sends commands: cloud-mode devices through the cloud; local devices through
/// the LAN, falling back to the cloud when the LAN does not answer. Same
/// answers as the original route.
pub async fn send_command(host: &HostRef, d: &Device, commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
    let cmds: Vec<DpStatus> = commands.iter().map(|(c, v)| DpStatus { code: c.clone(), value: v.clone() }).collect();
    let tuya_id = d.conn_str("deviceId").unwrap_or("").to_string();
    let cloud = cloud_client(host).map(|c| c as Arc<dyn TuyaClient>);
    let local = if is_cloud(d) { None } else { local_client(d).ok().flatten().map(|c| c as Arc<dyn TuyaClient>) };
    let via = route_command(is_cloud(d), &tuya_id, &cmds, local, cloud).await?;
    let list: Vec<Value> = cmds.iter().map(|c| json!({"code": c.code, "value": c.value})).collect();
    Ok(json!({"success": true, "deviceId": d.id, "commands": list, "via": via}))
}

/// The routing of `sendTuyaCommand`; errors as (status, route message).
pub async fn route_command(
    cloud_mode: bool,
    tuya_id: &str,
    cmds: &[DpStatus],
    local: Option<Arc<dyn TuyaClient>>,
    cloud: Option<Arc<dyn TuyaClient>>,
) -> Result<&'static str, (u16, String)> {
    let failed = |m: String| (502, format!("Command failed: {m}"));
    if cloud_mode {
        let c = cloud.ok_or_else(|| (400, "Tuya cloud client not configured — set TUYA_ACCESS_ID/KEY to control cloud devices".to_string()))?;
        c.set_device_state(tuya_id, cmds).await.map_err(|e| failed(format!("{e:#}")))?;
        return Ok("cloud");
    }
    let mut local_err: Option<String> = None;
    if let Some(l) = &local {
        match l.set_device_state(tuya_id, cmds).await {
            Ok(()) => return Ok("local"),
            Err(e) => local_err = Some(format!("{e:#}")),
        }
    }
    if let Some(c) = &cloud {
        tracing::warn!(tuya = %tuya_id, err = local_err.as_deref().unwrap_or("no local client"), "Tuya local command failed — sending it through the cloud instead");
        return match c.set_device_state(tuya_id, cmds).await {
            Ok(()) => Ok("cloud"),
            Err(e) => Err(failed(match &local_err {
                Some(l) => format!("{l}; cloud fallback also failed: {e:#}"),
                None => format!("cloud fallback failed: {e:#}"),
            })),
        };
    }
    match local_err {
        Some(l) => Err(failed(l)),
        None => Err((400, "Tuya local client not available — only local connections are supported for commands".into())),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use futures_util::future::BoxFuture;
    use nunsolar_collector_common::MemHost;
    use std::sync::atomic::{AtomicU32, Ordering};

    struct Setter {
        ok: bool,
        calls: AtomicU32,
        msg: &'static str,
    }
    impl TuyaClient for Setter {
        fn get_device_status<'a>(&'a self, _: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<DpStatus>>> {
            Box::pin(async { Ok(vec![]) })
        }
        fn set_device_state<'a>(&'a self, _: &'a str, _: &'a [DpStatus]) -> BoxFuture<'a, anyhow::Result<()>> {
            self.calls.fetch_add(1, Ordering::SeqCst);
            let (ok, msg) = (self.ok, self.msg);
            Box::pin(async move {
                if ok {
                    Ok(())
                } else {
                    anyhow::bail!(msg)
                }
            })
        }
    }
    fn setter(ok: bool, msg: &'static str) -> Arc<Setter> {
        Arc::new(Setter { ok, calls: AtomicU32::new(0), msg })
    }
    fn on() -> Vec<DpStatus> {
        vec![DpStatus::new("switch_1", json!(true))]
    }

    #[tokio::test]
    async fn command_routing() {
        // Cloud-mode devices always use the cloud.
        let cloud = setter(true, "");
        assert_eq!(route_command(true, "t", &on(), None, Some(cloud.clone())).await.unwrap(), "cloud");
        let e = route_command(true, "t", &on(), None, None).await.unwrap_err();
        assert_eq!(e.0, 400);
        // Local first.
        let local = setter(true, "");
        assert_eq!(route_command(false, "t", &on(), Some(local.clone()), Some(cloud.clone())).await.unwrap(), "local");
        assert_eq!(cloud.calls.load(Ordering::SeqCst), 1);
        // LAN does not answer → cloud.
        let dead = setter(false, "Tuya local connection timeout");
        assert_eq!(route_command(false, "t", &on(), Some(dead.clone()), Some(cloud.clone())).await.unwrap(), "cloud");
        // Both fail.
        let cloud_down = setter(false, "Tuya command error: device offline");
        let e = route_command(false, "t", &on(), Some(dead.clone()), Some(cloud_down)).await.unwrap_err();
        assert_eq!(e, (502, "Command failed: Tuya local connection timeout; cloud fallback also failed: Tuya command error: device offline".into()));
        // No cloud: the LAN error, or "not available".
        let e = route_command(false, "t", &on(), Some(dead), None).await.unwrap_err();
        assert_eq!(e, (502, "Command failed: Tuya local connection timeout".into()));
        assert_eq!(route_command(false, "t", &on(), None, None).await.unwrap_err().0, 400);
    }

    fn device(id: &str, ci: Value) -> Device {
        serde_json::from_value(json!({"id": id, "name": "Plug", "type": "tuya_plug", "connectionInfo": ci, "enabled": true})).unwrap()
    }

    #[test]
    fn rediscovery_updates_moved_devices_and_signals_their_collectors() {
        let host = MemHost::with_settings(&[]);
        host.update_device(&device("p1", json!({"type":"tuya_local","deviceId":"gw1","localKey":"0123456789abcdef","ip":"192.168.1.5"})));
        host.update_device(&device("p2", json!({"type":"tuya_local","deviceId":"gw2","localKey":"0123456789abcdef","ip":"192.168.1.6"})));
        let restart = restart_handle("p1");
        let scanned = vec![
            ScannedTuyaDevice { gw_id: "gw1".into(), ip: "192.168.1.50".into(), version: "3.4".into(), product_key: String::new(), encrypt: true, active: 2 },
            ScannedTuyaDevice { gw_id: "gw2".into(), ip: "192.168.1.6".into(), version: "3.3".into(), product_key: String::new(), encrypt: true, active: 2 },
            ScannedTuyaDevice { gw_id: "other".into(), ip: "10.0.0.1".into(), version: "3.3".into(), product_key: String::new(), encrypt: true, active: 2 },
        ];
        assert_eq!(apply_scan(host.as_ref(), &scanned), vec!["p1".to_string()]);
        let p1 = host.device("p1").unwrap();
        assert_eq!((p1.conn_str("ip"), p1.conn_str("protocolVersion")), (Some("192.168.1.50"), Some("3.4")));
        let notified = futures_util::FutureExt::now_or_never(restart.notified());
        assert!(notified.is_some(), "collector told to restart");
    }

    #[test]
    fn settings_and_collector_preconditions() {
        let host: HostRef = MemHost::with_settings(&[("tuya_poll_interval", "30"), ("tuya_cloud_daily_budget", "abc")]);
        let s = host.settings();
        assert_eq!(poll_interval(&s), Duration::from_secs(30));
        assert_eq!(cloud_interval(&s), Duration::from_secs(300));
        assert_eq!(daily_budget(&s), 500);
        assert!(saved_keys(&s).is_none());
        let e = build_collector(&device("c", json!({"type":"tuya_cloud","deviceId":"x"})), &host).err().unwrap();
        assert!(e.contains("cloud keys are not configured"));
        let e = build_collector(&device("l", json!({"type":"tuya_local","deviceId":"x"})), &host).err().unwrap();
        assert!(e.contains("local key or the network address"));
        assert!(build_collector(&device("ok", json!({"type":"tuya_local","deviceId":"x","localKey":"0123456789abcdef","ip":"10.0.0.2","port":7001})), &host).is_ok());
    }

    #[test]
    fn cloud_usage_is_reported_as_the_bridge_route_sends_it() {
        let midnight = chrono::DateTime::parse_from_rfc3339("2026-12-15T00:00:00Z").unwrap().timestamp_millis();
        let u = TuyaCloudUsage { day: "2026-12-14".into(), calls: 452, budget: 500, command_reserve: 50, paused_until: None, reads_paused_until: Some(midnight) };
        assert_eq!(
            usage_json(&u),
            json!({"day": "2026-12-14", "calls": 452, "budget": 500, "commandReserve": 50, "pausedUntil": null, "readsPausedUntil": "2026-12-15T00:00:00.000Z"})
        );
        // No cloud keys: nothing to report.
        let host: HostRef = MemHost::with_settings(&[]);
        assert_eq!(cloud_usage(&host), Value::Null);
        // With keys: today's persisted count against the budget, a tenth of it kept for commands.
        let today = chrono::Utc::now().format("%Y-%m-%d").to_string();
        let host: HostRef =
            MemHost::with_settings(&[("tuya_access_key", "usage-ak"), ("tuya_secret_key", "sk"), ("tuya_cloud_daily_budget", "200"), (DAY_KEY, today.as_str()), (COUNT_KEY, "30")]);
        let v = cloud_usage(&host);
        assert_eq!((&v["day"], &v["calls"], &v["budget"], &v["commandReserve"]), (&json!(today), &json!(30), &json!(200), &json!(20)));
        assert_eq!((&v["pausedUntil"], &v["readsPausedUntil"]), (&Value::Null, &Value::Null));
    }

    #[test]
    fn usage_is_persisted_in_settings() {
        let host: HostRef = MemHost::with_settings(&[]);
        let store = HostUsageStore(host.clone());
        assert!(store.load().is_none());
        store.save("2026-11-29", 12);
        assert_eq!(store.load(), Some(("2026-11-29".into(), 12)));
        assert_eq!(host.settings()[COUNT_KEY], "12");
    }

    #[test]
    fn local_clients_are_shared_and_rebuilt_on_change() {
        let mut d = device("shared", json!({"type":"tuya_local","deviceId":"x","localKey":"0123456789abcdef","ip":"10.0.0.2"}));
        let a = local_client(&d).unwrap().unwrap();
        let b = local_client(&d).unwrap().unwrap();
        assert!(Arc::ptr_eq(&a, &b));
        d.connection_info["ip"] = json!("10.0.0.3");
        let c = local_client(&d).unwrap().unwrap();
        assert!(!Arc::ptr_eq(&a, &c));
        assert_eq!(c.options().ip, "10.0.0.3");
        d.connection_info["localKey"] = json!("short");
        assert!(local_client(&d).is_err());
    }
}

//! Confirmation tokens for risky actions, local-time periods, the Tier 3
//! prompt, and the local-model slot budget.

use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use chrono::{Datelike, NaiveDate, TimeZone};
use chrono_tz::Tz;
use nunsolar_core::{now_ms, Device};
use rand::RngCore;
use serde_json::{json, Map, Value};
use tokio::sync::{Notify, OwnedSemaphorePermit, Semaphore};

/* ── confirmations ───────────────────────────────────────────────────── */

struct Pending {
    tool: String,
    args: Map<String, Value>,
    user: Option<String>,
    expires_at: i64,
}

/// Risky assistant actions are not executed on the first call: the tool answers
/// { needsConfirm, summary, confirmToken } and the client re-calls with the token.
/// Tokens are single-use, short-lived and bound to the exact tool + args (and user).
pub struct ConfirmStore {
    pending: Mutex<HashMap<String, Pending>>,
    ttl_ms: i64,
}

impl Default for ConfirmStore {
    fn default() -> Self {
        ConfirmStore { pending: Mutex::new(HashMap::new()), ttl_ms: 2 * 60_000 }
    }
}

fn base64url(bytes: &[u8]) -> String {
    const A: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";
    let mut out = String::new();
    for chunk in bytes.chunks(3) {
        let b = [chunk[0], *chunk.get(1).unwrap_or(&0), *chunk.get(2).unwrap_or(&0)];
        let n = (u32::from(b[0]) << 16) | (u32::from(b[1]) << 8) | u32::from(b[2]);
        let chars = chunk.len() + 1;
        for i in 0..chars {
            out.push(A[((n >> (18 - 6 * i)) & 63) as usize] as char);
        }
    }
    out
}

impl ConfirmStore {
    pub fn issue(&self, tool: &str, args: Map<String, Value>, user: Option<&str>) -> String {
        let now = now_ms();
        let mut bytes = [0u8; 12];
        rand::thread_rng().fill_bytes(&mut bytes);
        let token = base64url(&bytes);
        let mut p = self.pending.lock().unwrap_or_else(|e| e.into_inner());
        p.retain(|_, v| v.expires_at >= now);
        p.insert(token.clone(), Pending { tool: tool.into(), args, user: user.map(str::to_string), expires_at: now + self.ttl_ms });
        token
    }

    /// The args the token was issued for, once; None when unknown, expired, used or for another tool/user.
    pub fn consume(&self, token: &str, tool: &str, user: Option<&str>) -> Option<Map<String, Value>> {
        let p = self.pending.lock().unwrap_or_else(|e| e.into_inner()).remove(token)?;
        if p.expires_at < now_ms() || p.tool != tool || p.user.as_deref() != user {
            return None;
        }
        Some(p.args)
    }
}

/* ── time ────────────────────────────────────────────────────────────── */

pub fn tz_of(tz: &str) -> Tz {
    tz.parse().unwrap_or(chrono_tz::America::Sao_Paulo)
}

/// Midnight of the local day containing `t` in `tz`.
pub fn start_of_day(t: i64, tz: &str) -> i64 {
    let z = tz_of(tz);
    let d = z.timestamp_millis_opt(t).single().map(|d| d.date_naive()).unwrap_or_default();
    midnight(d, z)
}

fn midnight(d: NaiveDate, z: Tz) -> i64 {
    let naive = d.and_hms_opt(0, 0, 0).unwrap_or_default();
    z.from_local_datetime(&naive).earliest().map(|x| x.timestamp_millis()).unwrap_or_else(|| naive.and_utc().timestamp_millis())
}

/// YYYY-MM-DD of instant `t` in `tz`.
pub fn local_date(t: i64, tz: &str) -> String {
    let z = tz_of(tz);
    let d = z.timestamp_millis_opt(t).single().map(|d| d.date_naive()).unwrap_or_default();
    format!("{:04}-{:02}-{:02}", d.year(), d.month(), d.day())
}

/// Hour of day (0-23) of `t` in `tz`.
pub fn local_hour(t: i64, tz: &str) -> usize {
    use chrono::Timelike;
    tz_of(tz).timestamp_millis_opt(t).single().map(|d| d.hour() as usize).unwrap_or(0)
}

/// Local wall-clock string "YYYY-MM-DD HH:mm(:ss)" or with a T → instant.
pub fn parse_local(s: &str, tz: &str) -> Option<i64> {
    let s = s.replace(' ', "T");
    let naive = chrono::NaiveDateTime::parse_from_str(&s, "%Y-%m-%dT%H:%M:%S").or_else(|_| chrono::NaiveDateTime::parse_from_str(&s, "%Y-%m-%dT%H:%M")).ok()?;
    tz_of(tz).from_local_datetime(&naive).earliest().map(|d| d.timestamp_millis())
}

/// [from, to] for a spoken period. "overnight" = 20:00 yesterday → 07:00 today (or now, if earlier).
pub fn period_range(label: &str, now: i64, tz: &str) -> Value {
    let today = start_of_day(now, tz);
    const H: i64 = 3_600_000;
    let (from, to, label) = match label {
        "yesterday" => (start_of_day(today - H, tz), today, "yesterday"),
        "overnight" => (today - 4 * H, now.min(today + 7 * H), "overnight"),
        "24h" => (now - 24 * H, now, "24h"),
        "7d" => (now - 7 * 24 * H, now, "7d"),
        "now" => (now - 15 * 60_000, now, "now"),
        _ => (today, now, "today"),
    };
    json!({"from": from, "to": to, "label": label})
}

/* ── Tier 3 prompt ───────────────────────────────────────────────────── */

pub const SYSTEM_RULES: &str = "You are Nun, offline assistant of a solar home and small farm in Brazil.
Always call a tool before answering about live values; never ask the user for data a tool can give.
Battery duration: battery_runtime. \"Good time to run X?\": energy_advice. Never compute energy yourself; never treat the house load as one device's power.
Tool results start with \"answer\": prefer quoting it. Reply in at most 2 sentences, no markdown, only numbers from tool results.";

fn tool(name: &str, description: &str, params: &[&str], required: &[&str]) -> Value {
    let props: Map<String, Value> = params.iter().map(|p| (p.to_string(), json!({"type": "string"}))).collect();
    json!({"type": "function", "function": {"name": name, "description": description, "parameters": {"type": "object", "properties": props, "required": required}}})
}

/// Tool schemas, terse: options in the description, every parameter a plain string.
pub fn tool_defs() -> Vec<Value> {
    vec![
        tool("get_state", "Live status. scope=all|energy|climate|alerts|events|topic|device; topic=battery|solar|consumption|inverter_temp|water_level|car|ac|printer|weather", &["scope", "topic", "device"], &["scope"]),
        tool("battery_runtime", "Battery hours left, optionally with a device/appliance on", &["device", "appliance"], &[]),
        tool("energy_advice", "Good time to run a device/appliance now?", &["device", "appliance"], &[]),
        tool("device_command", "action=on|off|set_temp|mode|lock|unlock|pause|resume|stop", &["device", "action", "value"], &["device", "action"]),
        tool("query_history", "stat=max|min|avg|energy of topic over period=today|yesterday|overnight|7d", &["topic", "stat", "period"], &["topic", "stat"]),
        tool("library", "Manuals: fault codes", &["query", "code"], &["query"]),
        tool("rules", "op=list|explain|enable|disable|trigger", &["op", "rule"], &["op"]),
        tool("sisteminha", "Farm. op=summary|query|tasks|alerts; item=fish|hens|feed", &["op", "item"], &["op"]),
        tool("cameras", "op=count(eggs)|events|snapshot", &["op", "camera"], &["op"]),
    ]
}

/// Tools only Claude gets (the local model's prompt stays under its token budget).
pub fn extra_tool_defs() -> Vec<Value> {
    vec![tool("telegram_send", "Send text and/or a camera photo to Telegram (user confirms)", &["text", "camera"], &[])]
}

/// Device names the model may use, grouped by kind ("ac: Ar Quarto; plug: Ac lab, Freezer").
pub fn device_list(devices: &[Device]) -> String {
    let kind = |t: &str| -> Option<&'static str> {
        Some(match t {
            "tcl_ac" => "ac",
            "tuya_plug" => "plug",
            "tuya_switch" => "switch",
            "tuya_sensor" => "sensor",
            "byd_car" => "car",
            "bambu_printer" => "printer",
            "felicity_inverter" => "inverter",
            "srne_controller" => "charger",
            "ecoflow_delta" => "power station",
            "intelbras_camera" | "onvif_camera" | "nest_camera" => "camera",
            "lifepo4_battery" | "jbd_bms" => "battery",
            "unipower_bms" => "battery bank",
            "battery_bank" => "battery bank",
            _ => return None,
        })
    };
    let mut groups: Vec<(&'static str, Vec<String>)> = vec![];
    for d in devices.iter().filter(|d| d.enabled) {
        let Some(k) = kind(&d.kind) else { continue };
        match groups.iter_mut().find(|(g, _)| *g == k) {
            Some((_, names)) => names.push(d.name.clone()),
            None => groups.push((k, vec![d.name.clone()])),
        }
    }
    groups.iter().map(|(k, names)| format!("{k}: {}", names.iter().take(12).cloned().collect::<Vec<_>>().join(", "))).collect::<Vec<_>>().join("; ")
}

pub fn build_system_prompt(devices: &[Device], live: &str, hint: Option<&str>, lang_pt: bool) -> String {
    format!(
        "{SYSTEM_RULES}\nDevices — {}.\nNow: {}.{}\nReply only in {}.",
        device_list(devices),
        if live.is_empty() { "no live data" } else { live },
        hint.map(|h| format!("\nHint: {h}")).unwrap_or_default(),
        if lang_pt { "Brazilian Portuguese" } else { "English" }
    )
}

#[allow(dead_code)]
/// Rough token count (≈3.6 chars/token).
pub fn estimate_tokens(text: &str) -> usize {
    (text.chars().count() as f64 / 3.6).ceil() as usize
}

#[allow(dead_code)]
pub fn prompt_tokens(system: &str) -> usize {
    estimate_tokens(system) + estimate_tokens(&serde_json::to_string(&tool_defs()).unwrap_or_default())
}

/* ── local model slots ───────────────────────────────────────────────── */

/// The local model runs one request at a time: one runs, one may wait, the rest
/// wait a little in line and then get a "busy" answer.
pub struct Slots {
    sem: Arc<Semaphore>,
    #[allow(dead_code)]
    max: usize,
}

impl Default for Slots {
    fn default() -> Self {
        Slots::new(2)
    }
}

impl Slots {
    pub fn new(max: usize) -> Self {
        Slots { sem: Arc::new(Semaphore::new(max)), max }
    }
    pub fn try_acquire(&self) -> Option<OwnedSemaphorePermit> {
        self.sem.clone().try_acquire_owned().ok()
    }
    /// Wait up to `wait` for a slot (first come, first served). None on timeout or abort.
    pub async fn acquire(&self, wait: Duration, abort: &Abort) -> Option<OwnedSemaphorePermit> {
        if let Some(p) = self.try_acquire() {
            return Some(p);
        }
        if wait.is_zero() || abort.is_aborted() {
            return None;
        }
        tokio::select! {
            r = tokio::time::timeout(wait, self.sem.clone().acquire_owned()) => r.ok().and_then(Result::ok),
            _ = abort.cancelled() => None,
        }
    }
    #[allow(dead_code)]
    pub fn in_flight(&self) -> usize {
        self.max - self.sem.available_permits()
    }
}

/* ── abort ───────────────────────────────────────────────────────────── */

/// Cancels one turn (barge-in, a new question, the window closed).
#[derive(Default)]
pub struct Abort {
    flag: AtomicBool,
    notify: Notify,
}

impl Abort {
    pub fn abort(&self) {
        self.flag.store(true, Ordering::SeqCst);
        self.notify.notify_waiters();
    }
    pub fn is_aborted(&self) -> bool {
        self.flag.load(Ordering::SeqCst)
    }
    pub async fn cancelled(&self) {
        loop {
            let n = self.notify.notified();
            if self.is_aborted() {
                return;
            }
            n.await;
            if self.is_aborted() {
                return;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn periods_follow_the_local_day() {
        // 2026-11-07 19:50 in São Paulo (UTC-3).
        let now = chrono::DateTime::parse_from_rfc3339("2026-11-07T19:50:00-03:00").unwrap().timestamp_millis();
        let midnight = chrono::DateTime::parse_from_rfc3339("2026-11-07T00:00:00-03:00").unwrap().timestamp_millis();
        assert_eq!(start_of_day(now, "America/Sao_Paulo"), midnight);
        let y = period_range("yesterday", now, "America/Sao_Paulo");
        assert_eq!(y["from"], json!(midnight - 24 * 3_600_000));
        assert_eq!(y["to"], json!(midnight));
        assert_eq!(local_date(now, "America/Sao_Paulo"), "2026-11-07");
    }

    #[test]
    fn confirm_tokens_are_single_use_and_bound() {
        let c = ConfirmStore::default();
        let tok = c.issue("device_command", Map::new(), Some("u1"));
        assert!(c.consume(&tok, "device_command", Some("u2")).is_none());
        let tok = c.issue("device_command", Map::new(), Some("u1"));
        assert!(c.consume(&tok, "rules", Some("u1")).is_none());
        let tok = c.issue("device_command", Map::new(), None);
        assert!(c.consume(&tok, "device_command", None).is_some());
        assert!(c.consume(&tok, "device_command", None).is_none());
        assert_eq!(tok.len(), 16);
    }
}

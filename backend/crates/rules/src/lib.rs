//! Rules: condition evaluation, message templates, and the step runner shared
//! by the scheduled engine and the manual /trigger route (so failure
//! semantics cannot drift between them).
//!
//! Conditions and actions are the JSON the dashboard stores:
//! * threshold `{deviceId, metricName, operator, value}`
//! * compound `{logic: AND|OR, conditions: [...]}`
//! * `{type: time, after: "HH:MM", before: "HH:MM"}` (in the configured timezone)
//! * `{type: stale, deviceId, metricName?, staleMinutes}`
//! * `{type: change, deviceId, metricName, direction: up|down|any, minDelta?}`

use std::collections::{BTreeMap, HashMap, HashSet};

use chrono::{TimeZone, Timelike};
use futures_util::future::BoxFuture;
use nunsolar_core::{event_type, EventLog, Rule};
use serde_json::{json, Value};

/// Latest value per device and metric: (value, timestamp ms).
pub type Latest = BTreeMap<String, BTreeMap<String, (f64, i64)>>;

pub const DEFAULT_RETRY_AFTER_MS: i64 = 5 * 60 * 1000;

const ACTION_TYPES: [&str; 7] =
    ["tuya_set_state", "tcl_set_state", "bambu_command", "log_event", "webhook", "ecoflow_set_quota", "telegram_message"];

fn s<'a>(v: &'a Value, k: &str) -> Option<&'a str> {
    v.get(k).and_then(Value::as_str)
}

fn kind(c: &Value) -> Option<&str> {
    s(c, "type")
}

fn reading(latest: &Latest, device: &str, metric: &str) -> Option<(f64, i64)> {
    latest.get(device).and_then(|m| m.get(metric)).copied()
}

/// Evaluate a condition. `previous` is the snapshot the engine saw on its
/// previous tick; only `change` conditions use it (false without it).
pub fn evaluate(cond: &Value, latest: &Latest, previous: Option<&Latest>, tz: &str, now_ms: i64) -> bool {
    match kind(cond) {
        Some("time") => evaluate_time(cond, tz, now_ms),
        Some("stale") => evaluate_stale(cond, latest, now_ms),
        Some("change") => evaluate_change(cond, latest, previous),
        _ if cond.get("logic").is_some() => {
            let subs = cond.get("conditions").and_then(Value::as_array).cloned().unwrap_or_default();
            if s(cond, "logic") == Some("AND") {
                subs.iter().all(|c| evaluate(c, latest, previous, tz, now_ms))
            } else {
                subs.iter().any(|c| evaluate(c, latest, previous, tz, now_ms))
            }
        }
        _ => evaluate_single(cond, latest),
    }
}

fn evaluate_single(c: &Value, latest: &Latest) -> bool {
    let (Some(d), Some(m)) = (s(c, "deviceId"), s(c, "metricName")) else { return false };
    let Some((actual, _)) = reading(latest, d, m) else { return false };
    let expected = c.get("value").and_then(Value::as_f64).unwrap_or(f64::NAN);
    match s(c, "operator").unwrap_or("") {
        ">" => actual > expected,
        "<" => actual < expected,
        ">=" => actual >= expected,
        "<=" => actual <= expected,
        "==" => actual == expected,
        "!=" => actual != expected,
        _ => false,
    }
}

fn evaluate_change(c: &Value, latest: &Latest, previous: Option<&Latest>) -> bool {
    let (Some(d), Some(m)) = (s(c, "deviceId"), s(c, "metricName")) else { return false };
    let (Some(cur), Some(prev)) = (reading(latest, d, m), previous.and_then(|p| reading(p, d, m))) else { return false };
    if cur.1 <= prev.1 {
        return false;
    }
    let delta = cur.0 - prev.0;
    if delta == 0.0 {
        return false;
    }
    if let Some(min) = c.get("minDelta").and_then(Value::as_f64) {
        if delta.abs() < min {
            return false;
        }
    }
    match s(c, "direction") {
        Some("up") => delta > 0.0,
        Some("down") => delta < 0.0,
        _ => true,
    }
}

fn evaluate_stale(c: &Value, latest: &Latest, now_ms: i64) -> bool {
    let Some(d) = s(c, "deviceId") else { return true };
    let threshold = (c.get("staleMinutes").and_then(Value::as_f64).unwrap_or(0.0).max(0.0) * 60_000.0) as i64;
    let Some(dev) = latest.get(d).filter(|m| !m.is_empty()) else { return true };
    let newest = match s(c, "metricName") {
        Some(m) if !m.is_empty() => dev.get(m).map(|r| r.1),
        _ => dev.values().map(|r| r.1).max(),
    };
    match newest {
        None => true,
        Some(ts) => now_ms - ts > threshold,
    }
}

fn hhmm(v: &str) -> i64 {
    let mut p = v.split(':').map(|x| x.trim().parse::<i64>().unwrap_or(0));
    p.next().unwrap_or(0) * 60 + p.next().unwrap_or(0)
}

/// Minutes since midnight in `tz` (falls back to UTC for an unknown zone).
pub fn minutes_of_day(tz: &str, now_ms: i64) -> i64 {
    let utc = chrono::Utc.timestamp_millis_opt(now_ms).single().unwrap_or_else(chrono::Utc::now);
    match tz.parse::<chrono_tz::Tz>() {
        Ok(zone) => {
            let t = utc.with_timezone(&zone);
            t.hour() as i64 * 60 + t.minute() as i64
        }
        Err(_) => utc.hour() as i64 * 60 + utc.minute() as i64,
    }
}

fn evaluate_time(c: &Value, tz: &str, now_ms: i64) -> bool {
    let cur = minutes_of_day(tz, now_ms);
    let after = hhmm(s(c, "after").unwrap_or("00:00"));
    let before = hhmm(s(c, "before").unwrap_or("00:00"));
    if after <= before {
        cur >= after && cur < before
    } else {
        cur >= after || cur < before
    }
}

pub fn has_change_condition(c: &Value) -> bool {
    if kind(c) == Some("change") {
        return true;
    }
    c.get("conditions").and_then(Value::as_array).map_or(false, |subs| subs.iter().any(has_change_condition))
}

fn find_first<'a>(c: &'a Value, pred: &dyn Fn(&Value) -> bool) -> Option<&'a Value> {
    if pred(c) {
        return Some(c);
    }
    c.get("conditions").and_then(Value::as_array)?.iter().find_map(|sub| find_first(sub, pred))
}

/// Values a firing rule exposes to its message templates.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct RuleContext {
    pub device_id: Option<String>,
    pub device: Option<String>,
    pub metric: Option<String>,
    pub value: Option<f64>,
    pub previous: Option<f64>,
    pub delta: Option<f64>,
    pub timestamp: Option<i64>,
}

/// From the first `change` condition (value/previous/delta), else the first threshold condition.
pub fn condition_context(c: &Value, latest: &Latest, previous: Option<&Latest>) -> Option<RuleContext> {
    if let Some(ch) = find_first(c, &|x| kind(x) == Some("change")) {
        let d = s(ch, "deviceId")?.to_string();
        let m = s(ch, "metricName")?.to_string();
        let cur = reading(latest, &d, &m);
        let prev = previous.and_then(|p| reading(p, &d, &m));
        return Some(RuleContext {
            device_id: Some(d),
            metric: Some(m),
            value: cur.map(|r| r.0),
            previous: prev.map(|r| r.0),
            delta: match (cur, prev) {
                (Some(a), Some(b)) => Some(a.0 - b.0),
                _ => None,
            },
            timestamp: cur.map(|r| r.1),
            device: None,
        });
    }
    let single = find_first(c, &|x| x.get("type").is_none() && x.get("logic").is_none())?;
    let d = s(single, "deviceId")?.to_string();
    let m = s(single, "metricName")?.to_string();
    let cur = reading(latest, &d, &m);
    Some(RuleContext {
        device_id: Some(d),
        metric: Some(m),
        value: cur.map(|r| r.0),
        timestamp: cur.map(|r| r.1),
        ..Default::default()
    })
}

fn fmt_num(n: f64, signed: bool) -> String {
    let text = if n.fract() == 0.0 && n.abs() < 1e15 {
        format!("{}", n as i64)
    } else {
        let t = format!("{n:.2}");
        let t = t.trim_end_matches('0');
        t.trim_end_matches('.').to_string()
    };
    if signed && n > 0.0 {
        format!("+{text}")
    } else {
        text
    }
}

/// Fill {{value}} {{previous}} {{delta}} {{device}} {{metric}} {{deviceId}}.
/// A known placeholder without a value becomes "?"; unknown ones stay literal.
pub fn render_template(text: &str, ctx: Option<&RuleContext>) -> String {
    if !text.contains("{{") {
        return text.to_string();
    }
    let empty = RuleContext::default();
    let c = ctx.unwrap_or(&empty);
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(start) = rest.find("{{") {
        out.push_str(&rest[..start]);
        let after = &rest[start + 2..];
        let Some(end) = after.find("}}") else {
            out.push_str(&rest[start..]);
            return out;
        };
        let key = after[..end].trim();
        let valid = !key.is_empty() && key.chars().all(|ch| ch.is_alphanumeric() || ch == '_');
        let q = || "?".to_string();
        let rendered = if !valid {
            None
        } else {
            match key {
                "value" => Some(c.value.map_or_else(q, |v| fmt_num(v, false))),
                "previous" => Some(c.previous.map_or_else(q, |v| fmt_num(v, false))),
                "delta" => Some(c.delta.map_or_else(q, |v| fmt_num(v, true))),
                "device" => Some(c.device.clone().or_else(|| c.device_id.clone()).unwrap_or_else(q)),
                "deviceId" => Some(c.device_id.clone().unwrap_or_else(q)),
                "metric" => Some(c.metric.clone().unwrap_or_else(q)),
                _ => None,
            }
        };
        match rendered {
            Some(r) => out.push_str(&r),
            None => out.push_str(&rest[start..start + 2 + end + 2]),
        }
        rest = &after[end + 2..];
    }
    out.push_str(rest);
    out
}

// ── Validation (same messages as the original API) ─────────────────────

fn validate_condition(c: &Value, wher: &str) -> Option<String> {
    if !c.is_object() {
        return None;
    }
    if c.get("logic").is_some() {
        for (i, sub) in c.get("conditions").and_then(Value::as_array).into_iter().flatten().enumerate() {
            if let Some(e) = validate_condition(sub, &format!("{wher}.conditions[{i}]")) {
                return Some(e);
            }
        }
        return None;
    }
    if kind(c) == Some("change") {
        if s(c, "deviceId").map_or(true, str::is_empty) || s(c, "metricName").map_or(true, str::is_empty) {
            return Some(format!("{wher}: a change condition needs deviceId and metricName"));
        }
        if !matches!(s(c, "direction"), Some("up" | "down" | "any")) {
            return Some(format!("{wher}: direction must be up, down or any"));
        }
        if let Some(m) = c.get("minDelta") {
            if !m.as_f64().map_or(false, |x| x.is_finite() && x >= 0.0) {
                return Some(format!("{wher}: minDelta must be a non-negative number"));
            }
        }
    }
    None
}

fn validate_actions(list: Option<&Value>, wher: &str, depth: u8) -> Option<String> {
    let list = list?;
    let Some(arr) = list.as_array() else { return Some(format!("{wher} must be an array")) };
    for a in arr {
        let t = s(a, "type").unwrap_or("undefined");
        if !ACTION_TYPES.contains(&t) {
            return Some(format!("{wher}: unknown action type \"{t}\""));
        }
        if t == "telegram_message" {
            if let Some(p) = a.get("payload").and_then(|p| p.get("photoDeviceId")) {
                if !p.is_string() {
                    return Some(format!("{wher}: photoDeviceId must be a device id"));
                }
            }
        }
        if let Some(fb) = a.get("onFailure") {
            if depth >= 1 {
                return Some(format!("{wher}: fallback steps cannot have their own fallbacks (one level only)"));
            }
            if let Some(e) = validate_actions(Some(fb), &format!("{wher}.onFailure"), depth + 1) {
                return Some(e);
            }
        }
    }
    None
}

/// Validates a (possibly partial) rule body. Returns the error message.
pub fn validate_rule_body(body: &Value) -> Option<String> {
    body.get("condition")
        .and_then(|c| validate_condition(c, "condition"))
        .or_else(|| validate_actions(body.get("actions"), "actions", 0))
        .or_else(|| validate_actions(body.get("onFailure"), "onFailure", 1))
        .or_else(|| match body.get("onFailurePolicy") {
            Some(p) if p != "stop" && p != "continue" => Some("onFailurePolicy must be \"stop\" or \"continue\"".into()),
            _ => None,
        })
        .or_else(|| match body.get("retryAfterMs") {
            Some(r) if !r.as_f64().map_or(false, |x| x.is_finite() && x >= 0.0) => {
                Some("retryAfterMs must be a non-negative number".into())
            }
            _ => None,
        })
}

// ── Running actions ──────────────────────────────────────────────────────

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ActionResult {
    Executed,
    Skipped,
}

impl ActionResult {
    pub fn as_str(self) -> &'static str {
        match self {
            ActionResult::Executed => "executed",
            ActionResult::Skipped => "skipped",
        }
    }
}

/// Performs one action. Implemented by the server (device commands, Telegram, webhooks…).
pub trait Executor: Send + Sync {
    fn execute<'a>(&'a self, action: &'a Value, ctx: Option<&'a RuleContext>) -> BoxFuture<'a, anyhow::Result<ActionResult>>;
}

#[derive(Debug, Clone, PartialEq)]
pub struct StepResult {
    /// Index in rule.actions, or -1 for a fallback step.
    pub index: i64,
    pub kind: String,
    /// executed | skipped | skipped-notification | failed | conflict-skipped
    pub outcome: String,
    pub error: Option<String>,
    pub fallback: bool,
}

#[derive(Debug, Clone, Default, PartialEq)]
pub struct RunResult {
    pub results: Vec<StepResult>,
    pub any_failed: bool,
    pub stopped: bool,
}

#[derive(Default)]
pub struct RunOptions<'a> {
    pub is_conflicted: Option<&'a (dyn Fn(&Value) -> bool + Sync)>,
    pub emit: Option<&'a (dyn Fn(EventLog) + Sync)>,
    pub now: i64,
    pub context: Option<RuleContext>,
    /// Retry run: indexes of rule.actions already done in this firing — not run again.
    pub skip_steps: Option<&'a HashSet<usize>>,
}

/// Outcomes that mean "this step is done": a retry of the same firing skips it.
const DONE_OUTCOMES: [&str; 3] = ["executed", "skipped", "skipped-notification"];

/// Firings that had a failed step, waiting for their retry: when each fired and
/// which steps already went through. The retry runs only the rest, so a message
/// or command that worked is not repeated every few minutes. In memory: after a
/// restart the next firing runs every step again.
#[derive(Default)]
pub struct PendingRetries(HashMap<String, (i64, HashSet<usize>)>);

impl PendingRetries {
    /// The steps to skip when `rule` fires at `now`: only for a retry of a firing
    /// still inside its cooldown; a new firing runs everything.
    pub fn skip_for(&self, rule: &Rule, now: i64) -> Option<HashSet<usize>> {
        self.0.get(&rule.id).filter(|(fired, _)| now - fired < rule.cooldown_ms).map(|(_, done)| done.clone())
    }

    /// Remember the run: a failed one keeps its done steps for the retry, a clean one is forgotten.
    pub fn record(&mut self, rule: &Rule, now: i64, skipped: Option<&HashSet<usize>>, run: &RunResult) {
        if !run.any_failed {
            self.0.remove(&rule.id);
            return;
        }
        let fired = skipped.and_then(|_| self.0.get(&rule.id).map(|(f, _)| *f)).unwrap_or(now);
        let mut done = skipped.cloned().unwrap_or_default();
        for r in &run.results {
            if r.index >= 0 && DONE_OUTCOMES.contains(&r.outcome.as_str()) {
                done.insert(r.index as usize);
            }
        }
        self.0.insert(rule.id.clone(), (fired, done));
    }
}

const NOTIFICATION_TYPES: [&str; 3] = ["telegram_message", "webhook", "log_event"];
const DEVICE_TYPES: [&str; 3] = ["tuya_set_state", "tcl_set_state", "ecoflow_set_quota"];

fn action_list(v: Option<&Value>) -> Vec<Value> {
    v.and_then(Value::as_array).cloned().unwrap_or_default()
}

struct Runner<'a> {
    rule: &'a Rule,
    executor: &'a dyn Executor,
    opts: &'a RunOptions<'a>,
}

impl Runner<'_> {
    fn emit(&self, kind: &str, message: String, metadata: Value) {
        if let Some(f) = self.opts.emit {
            f(EventLog { id: None, timestamp: self.opts.now, kind: kind.to_string(), message, metadata: Some(metadata) });
        }
    }

    async fn fallbacks(&self, list: Vec<Value>, label: &str) -> Vec<StepResult> {
        let rule = self.rule;
        let mut results = vec![];
        for fb in list {
            // Depth cap: a fallback's own onFailure is never run.
            let mut step = fb.clone();
            if let Some(o) = step.as_object_mut() {
                o.remove("onFailure");
            }
            let t = s(&fb, "type").unwrap_or("").to_string();
            match self.executor.execute(&step, self.opts.context.as_ref()).await {
                Ok(r) => {
                    let what = if r == ActionResult::Skipped { "skipped (already in desired state)" } else { "executed" };
                    self.emit(
                        event_type::ACTION_FALLBACK_EXECUTED,
                        format!("Rule \"{}\" {label} fallback {what}: {t}", rule.name),
                        json!({"ruleId": rule.id, "action": fb, "result": r.as_str(), "fallbackFor": label}),
                    );
                    results.push(StepResult { index: -1, kind: t, outcome: r.as_str().into(), error: None, fallback: true });
                }
                Err(e) => {
                    self.emit(
                        event_type::ACTION_FAILED,
                        format!("Rule \"{}\" {label} fallback failed: {e}", rule.name),
                        json!({"ruleId": rule.id, "action": fb, "error": format!("Error: {e}"), "fallbackFor": label}),
                    );
                    results.push(StepResult { index: -1, kind: t, outcome: "failed".into(), error: Some(e.to_string()), fallback: true });
                }
            }
        }
        results
    }
}

/// Runs a rule's steps with its failure policy:
/// * a failed step runs its own `onFailure` fallbacks, then `stop` (default) halts the rest;
/// * if any step failed the rule-level `onFailure` steps run once at the end;
/// * a notification after a device step that was skipped (already in state) is not sent;
/// * a retry (`skip_steps`) does not repeat the steps that already went through.
pub async fn run_rule_actions(rule: &Rule, executor: &dyn Executor, opts: RunOptions<'_>) -> RunResult {
    let runner = Runner { rule, executor, opts: &opts };
    let stop_policy = rule.on_failure_policy.as_deref() != Some("continue");
    let mut out = RunResult::default();
    let mut last_device: Option<ActionResult> = None;

    let actions = action_list(Some(&rule.actions));
    for (i, action) in actions.iter().enumerate() {
        let step_no = i + 1;
        let t = s(action, "type").unwrap_or("").to_string();
        if opts.skip_steps.map_or(false, |k| k.contains(&i)) {
            runner.emit(
                event_type::ACTION_EXECUTED,
                format!("Rule \"{}\" retry: step {step_no} ({t}) already done, not repeated", rule.name),
                json!({"ruleId": rule.id, "action": action, "result": "already-done", "step": step_no}),
            );
            continue;
        }
        if opts.is_conflicted.map_or(false, |f| f(action)) {
            out.results.push(StepResult { index: i as i64, kind: t, outcome: "conflict-skipped".into(), error: None, fallback: false });
            continue;
        }
        if NOTIFICATION_TYPES.contains(&t.as_str()) && last_device == Some(ActionResult::Skipped) {
            runner.emit(
                event_type::ACTION_EXECUTED,
                format!("Rule \"{}\" skipped notification (device already in desired state) action: {t}", rule.name),
                json!({"ruleId": rule.id, "action": action, "result": "skipped-notification", "step": step_no}),
            );
            out.results.push(StepResult { index: i as i64, kind: t, outcome: "skipped-notification".into(), error: None, fallback: false });
            continue;
        }
        match executor.execute(action, opts.context.as_ref()).await {
            Ok(r) => {
                if DEVICE_TYPES.contains(&t.as_str()) {
                    last_device = Some(r);
                }
                let what = if r == ActionResult::Skipped { "skipped (already in desired state) action" } else { "executed action" };
                runner.emit(
                    event_type::ACTION_EXECUTED,
                    format!("Rule \"{}\" {what}: {t}", rule.name),
                    json!({"ruleId": rule.id, "action": action, "result": r.as_str(), "step": step_no}),
                );
                out.results.push(StepResult { index: i as i64, kind: t, outcome: r.as_str().into(), error: None, fallback: false });
            }
            Err(e) => {
                out.any_failed = true;
                runner.emit(
                    event_type::ACTION_FAILED,
                    format!("Rule \"{}\" step {step_no} ({t}) failed: {e}", rule.name),
                    json!({"ruleId": rule.id, "action": action, "error": format!("Error: {e}"), "step": step_no}),
                );
                out.results.push(StepResult { index: i as i64, kind: t, outcome: "failed".into(), error: Some(e.to_string()), fallback: false });
                let fbs = runner.fallbacks(action_list(action.get("onFailure")), &format!("step {step_no}")).await;
                out.results.extend(fbs);
                if stop_policy {
                    out.stopped = true;
                    let remaining = actions.len() - step_no;
                    if remaining > 0 {
                        runner.emit(
                            event_type::ACTION_FAILED,
                            format!(
                                "Rule \"{}\" stopped after step {step_no} failed (policy: stop) — {remaining} later step{} not run",
                                rule.name,
                                if remaining > 1 { "s" } else { "" }
                            ),
                            json!({"ruleId": rule.id, "step": step_no, "remaining": remaining, "policy": "stop"}),
                        );
                    }
                    break;
                }
            }
        }
    }
    if out.any_failed {
        let fbs = runner.fallbacks(action_list(rule.on_failure.as_ref()), "rule-level").await;
        out.results.extend(fbs);
    }
    out
}

/// Normalize a switch value (true/1/"true" → true, false/0/"false" → false).
pub fn normalize_bool(v: &Value) -> Option<bool> {
    match v {
        Value::Bool(b) => Some(*b),
        Value::Number(n) if n.as_f64() == Some(1.0) => Some(true),
        Value::Number(n) if n.as_f64() == Some(0.0) => Some(false),
        Value::String(x) if x == "true" => Some(true),
        Value::String(x) if x == "false" => Some(false),
        _ => None,
    }
}

/// `{commands:[...]}` or `{code, value}` → the command list.
pub fn commands_of(payload: &Value) -> Option<Vec<(String, Value)>> {
    if let Some(arr) = payload.get("commands").and_then(Value::as_array) {
        return Some(
            arr.iter()
                .map(|c| (s(c, "code").unwrap_or("").to_string(), c.get("value").cloned().unwrap_or(Value::Null)))
                .collect(),
        );
    }
    let code = payload.get("code").filter(|c| !c.is_null())?;
    let code = code.as_str().map(str::to_string).unwrap_or_else(|| code.to_string());
    Some(vec![(code, payload.get("value").cloned().unwrap_or(Value::Null))])
}

/// The on/off switch target of a `tuya_set_state` action.
pub fn switch_target_of(action: &Value) -> Option<(String, bool)> {
    if s(action, "type") != Some("tuya_set_state") {
        return None;
    }
    let target = s(action, "targetDeviceId")?;
    let cmds = commands_of(action.get("payload")?)?;
    let (_, v) = cmds.iter().find(|(c, _)| c == "switch_1" || c == "switch")?;
    normalize_bool(v).map(|b| (target.to_string(), b))
}

/// Devices two firing rules want both ON and OFF in the same tick.
pub fn conflicted_devices(firing: &[&Rule]) -> HashSet<String> {
    let mut desired: HashMap<String, HashSet<bool>> = HashMap::new();
    for r in firing {
        for a in action_list(Some(&r.actions)) {
            if let Some((d, v)) = switch_target_of(&a) {
                desired.entry(d).or_default().insert(v);
            }
        }
    }
    desired.into_iter().filter(|(_, v)| v.len() > 1).map(|(d, _)| d).collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Mutex;

    fn latest(pairs: &[(&str, &str, f64, i64)]) -> Latest {
        let mut l = Latest::new();
        for (d, m, v, t) in pairs {
            l.entry(d.to_string()).or_default().insert(m.to_string(), (*v, *t));
        }
        l
    }

    #[test]
    fn threshold_compound_and_missing_metrics() {
        let l = latest(&[("inv", "battery_soc", 40.0, 1000)]);
        let lt = json!({"deviceId":"inv","metricName":"battery_soc","operator":"<","value":50});
        assert!(evaluate(&lt, &l, None, "UTC", 2000));
        let missing = json!({"deviceId":"inv","metricName":"pv_power","operator":">","value":0});
        assert!(!evaluate(&missing, &l, None, "UTC", 2000));
        assert!(evaluate(&json!({"logic":"OR","conditions":[lt, missing]}), &l, None, "UTC", 2000));
        assert!(!evaluate(&json!({"logic":"AND","conditions":[lt, missing]}), &l, None, "UTC", 2000));
    }

    #[test]
    fn change_is_edge_triggered() {
        let prev = latest(&[("cam", "egg_count", 3.0, 1000)]);
        let cur = latest(&[("cam", "egg_count", 5.0, 2000)]);
        let c = json!({"type":"change","deviceId":"cam","metricName":"egg_count","direction":"up"});
        assert!(evaluate(&c, &cur, Some(&prev), "UTC", 0));
        assert!(!evaluate(&c, &cur, Some(&cur), "UTC", 0), "same timestamp: no new reading");
        assert!(!evaluate(&c, &cur, None, "UTC", 0), "no previous tick");
        let big = json!({"type":"change","deviceId":"cam","metricName":"egg_count","direction":"any","minDelta":3});
        assert!(!evaluate(&big, &cur, Some(&prev), "UTC", 0));
    }

    #[test]
    fn stale_and_time() {
        let l = latest(&[("inv", "pv_power", 1.0, 0)]);
        let c = json!({"type":"stale","deviceId":"inv","staleMinutes":10});
        assert!(!evaluate(&c, &l, None, "UTC", 5 * 60_000));
        assert!(evaluate(&c, &l, None, "UTC", 11 * 60_000));
        assert!(evaluate(&json!({"type":"stale","deviceId":"nope","staleMinutes":10}), &l, None, "UTC", 0));
        // 2026-01-01T23:30Z
        let t = 1_767_310_200_000;
        assert!(evaluate(&json!({"type":"time","after":"22:00","before":"06:00"}), &l, None, "UTC", t));
        assert!(!evaluate(&json!({"type":"time","after":"08:00","before":"18:00"}), &l, None, "UTC", t));
        assert_eq!(minutes_of_day("America/Sao_Paulo", t), 20 * 60 + 30);
    }

    #[test]
    fn templates() {
        let ctx = RuleContext { value: Some(5.0), previous: Some(3.0), delta: Some(2.0), device_id: Some("cam".into()), ..Default::default() };
        assert_eq!(render_template("{{device}}: {{previous}} → {{value}} ({{delta}})", Some(&ctx)), "cam: 3 → 5 (+2)");
        assert_eq!(render_template("{{ value }} {{metric}} {{other}}", Some(&ctx)), "5 ? {{other}}");
        assert_eq!(render_template("{{value}}", Some(&RuleContext { value: Some(1.2345), ..Default::default() })), "1.23");
    }

    #[test]
    fn validation_messages() {
        assert_eq!(validate_rule_body(&json!({"actions":[{"type":"nope"}]})).unwrap(), "actions: unknown action type \"nope\"");
        assert!(validate_rule_body(&json!({"actions":[{"type":"log_event","payload":{}}]})).is_none());
        assert_eq!(
            validate_rule_body(&json!({"onFailure":[{"type":"log_event","onFailure":[]}]})).unwrap(),
            "onFailure: fallback steps cannot have their own fallbacks (one level only)"
        );
        assert!(validate_rule_body(&json!({"condition":{"type":"change","deviceId":"a","metricName":"b","direction":"sideways"}})).is_some());
    }

    struct Fake {
        fail: HashSet<String>,
        log: Mutex<Vec<String>>,
    }
    impl Executor for Fake {
        fn execute<'a>(&'a self, a: &'a Value, _: Option<&'a RuleContext>) -> BoxFuture<'a, anyhow::Result<ActionResult>> {
            Box::pin(async move {
                let t = s(a, "type").unwrap_or("").to_string();
                self.log.lock().unwrap().push(t.clone());
                if self.fail.contains(&t) {
                    anyhow::bail!("boom")
                }
                Ok(if a.get("payload").and_then(|p| p.get("skip")).is_some() { ActionResult::Skipped } else { ActionResult::Executed })
            })
        }
    }

    fn rule(actions: Value, policy: Option<&str>, on_failure: Option<Value>) -> Rule {
        Rule {
            id: "r".into(),
            name: "R".into(),
            description: None,
            condition: json!({}),
            actions,
            enabled: true,
            cooldown_ms: 0,
            last_triggered: None,
            on_failure,
            on_failure_policy: policy.map(str::to_string),
            retry_after_ms: None,
        }
    }

    #[tokio::test]
    async fn stop_policy_runs_step_and_rule_fallbacks() {
        let ex = Fake { fail: ["webhook".to_string()].into(), log: Mutex::new(vec![]) };
        let r = rule(
            json!([{"type":"webhook","onFailure":[{"type":"log_event"}]},{"type":"telegram_message"}]),
            None,
            Some(json!([{"type":"log_event"}])),
        );
        let events = Mutex::new(vec![]);
        let emit = |e: EventLog| events.lock().unwrap().push(e.message);
        let out = run_rule_actions(&r, &ex, RunOptions { emit: Some(&emit), ..Default::default() }).await;
        assert!(out.any_failed && out.stopped);
        assert_eq!(*ex.log.lock().unwrap(), vec!["webhook", "log_event", "log_event"]);
        assert!(events.lock().unwrap().iter().any(|m| m.contains("1 later step not run")));
    }

    #[tokio::test]
    async fn continue_policy_and_notification_gating() {
        let ex = Fake { fail: HashSet::new(), log: Mutex::new(vec![]) };
        let r = rule(json!([{"type":"tuya_set_state","payload":{"skip":true}},{"type":"telegram_message"}]), Some("continue"), None);
        let out = run_rule_actions(&r, &ex, RunOptions::default()).await;
        assert_eq!(out.results[1].outcome, "skipped-notification");
        assert_eq!(*ex.log.lock().unwrap(), vec!["tuya_set_state"]);
    }

    #[tokio::test]
    async fn retry_runs_only_the_steps_that_failed() {
        let ex = Fake { fail: ["webhook".to_string()].into(), log: Mutex::new(vec![]) };
        let mut r = rule(json!([{"type":"telegram_message"},{"type":"webhook"},{"type":"log_event"}]), None, None);
        r.cooldown_ms = 3_600_000;
        let mut pending = PendingRetries::default();
        let events = Mutex::new(vec![]);
        let emit = |e: EventLog| events.lock().unwrap().push(e.message);

        // first firing: the message goes out, the webhook fails, the last step is stopped
        let skip = pending.skip_for(&r, 1_000);
        assert!(skip.is_none());
        let run = run_rule_actions(&r, &ex, RunOptions { emit: Some(&emit), now: 1_000, ..Default::default() }).await;
        pending.record(&r, 1_000, skip.as_ref(), &run);
        assert_eq!(*ex.log.lock().unwrap(), vec!["telegram_message", "webhook"]);

        // retry 5 min later: the message is NOT sent again
        let skip = pending.skip_for(&r, 301_000);
        let run = run_rule_actions(&r, &ex, RunOptions { emit: Some(&emit), now: 301_000, skip_steps: skip.as_ref(), ..Default::default() }).await;
        pending.record(&r, 301_000, skip.as_ref(), &run);
        assert_eq!(*ex.log.lock().unwrap(), vec!["telegram_message", "webhook", "webhook"]);
        assert!(events.lock().unwrap().iter().any(|m| m.contains("retry: step 1 (telegram_message) already done, not repeated")));

        // the webhook works now: it and the stopped step run, the message still not repeated
        let ex2 = Fake { fail: HashSet::new(), log: Mutex::new(vec![]) };
        let skip = pending.skip_for(&r, 601_000);
        let run = run_rule_actions(&r, &ex2, RunOptions { now: 601_000, skip_steps: skip.as_ref(), ..Default::default() }).await;
        pending.record(&r, 601_000, skip.as_ref(), &run);
        assert_eq!(*ex2.log.lock().unwrap(), vec!["webhook", "log_event"]);
        assert!(pending.skip_for(&r, 601_001).is_none()); // clean run → forgotten
    }

    #[tokio::test]
    async fn a_new_firing_after_the_cooldown_runs_every_step() {
        let ex = Fake { fail: ["webhook".to_string()].into(), log: Mutex::new(vec![]) };
        let mut r = rule(json!([{"type":"telegram_message"},{"type":"webhook"}]), None, None);
        r.cooldown_ms = 3_600_000;
        let mut pending = PendingRetries::default();
        let run = run_rule_actions(&r, &ex, RunOptions { now: 0, ..Default::default() }).await;
        pending.record(&r, 0, None, &run);
        assert!(pending.skip_for(&r, 60_000).is_some());
        assert!(pending.skip_for(&r, 3_600_000).is_none());
    }

    #[test]
    fn conflicting_switch_rules_are_detected() {
        let on = rule(json!([{"type":"tuya_set_state","targetDeviceId":"p","payload":{"code":"switch_1","value":true}}]), None, None);
        let off = rule(json!([{"type":"tuya_set_state","targetDeviceId":"p","payload":{"commands":[{"code":"switch_1","value":false}]}}]), None, None);
        assert_eq!(conflicted_devices(&[&on, &off]), ["p".to_string()].into());
        assert!(conflicted_devices(&[&on]).is_empty());
    }
}

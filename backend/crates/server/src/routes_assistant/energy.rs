//! Energy arithmetic the assistant answers from, so a model never has to do it:
//! usable = capacity × (SOC − cut-off), runtime = usable ÷ draw, no sun; plus
//! the live snapshot (main bank, house load, solar, sunniest hour ahead) and the
//! battery_runtime / energy_advice tools.

use nunsolar_core::Device;
use serde_json::{json, Map, Value};

use super::support::{local_hour, parse_local};
use super::tools::ToolDeps;
use super::topics::{appliance_by_key, find_appliance, type_watts};

const HOUR: i64 = 3_600_000;

pub fn usable_wh(capacity_wh: f64, soc_pct: f64, cutoff_pct: f64) -> f64 {
    (capacity_wh * (soc_pct.min(100.0) - cutoff_pct) / 100.0).max(0.0)
}

/// Hours until the cut-off at `watts`, no sun; None when there is nothing to divide.
pub fn runtime_hours(usable: Option<f64>, watts: Option<f64>) -> Option<f64> {
    match (usable, watts) {
        (Some(u), Some(w)) if w > 5.0 => Some(u / w),
        _ => None,
    }
}

/// Average W per hour-of-day (0–23); missing hours fall back to the overall mean.
pub fn hourly_profile(samples: &[(i64, f64)], hour_of: impl Fn(i64) -> usize) -> [f64; 24] {
    let mut sum = [0.0; 24];
    let mut n = [0usize; 24];
    for (t, v) in samples {
        if !v.is_finite() {
            continue;
        }
        let h = hour_of(*t);
        sum[h] += v.max(0.0);
        n[h] += 1;
    }
    let count: usize = n.iter().sum();
    let mean = if count > 0 { sum.iter().sum::<f64>() / count as f64 } else { 0.0 };
    let mut out = [0.0; 24];
    for h in 0..24 {
        out[h] = if n[h] > 0 { sum[h] / n[h] as f64 } else { mean };
    }
    out
}

#[derive(Debug, Clone)]
pub struct Snapshot {
    pub soc_pct: Option<f64>,
    pub capacity_wh: Option<f64>,
    pub cutoff_pct: f64,
    pub usable_wh: Option<f64>,
    pub house_w: Option<f64>,
    pub pv_w: Option<f64>,
    pub battery_w: Option<f64>,
    pub surplus_w: Option<f64>,
    pub runtime_h: Option<f64>,
    /// (at, watts, source)
    pub best_solar: Option<(i64, f64, &'static str)>,
}

impl Snapshot {
    pub fn to_json(&self) -> Map<String, Value> {
        let mut m = super::intents::obj(json!({
            "socPct": self.soc_pct, "capacityWh": self.capacity_wh, "cutoffPct": self.cutoff_pct, "usableWh": self.usable_wh,
            "houseW": self.house_w, "pvW": self.pv_w, "batteryW": self.battery_w, "surplusW": self.surplus_w, "runtimeH": self.runtime_h,
        }));
        if let Some((at, w, src)) = self.best_solar {
            m.insert("bestSolar".into(), json!({"at": at, "watts": w, "source": src}));
        }
        m
    }
}

/// Is now a good time to run a load of `watts`? → (verdict, solarCover, runtimeWithLoadH).
pub fn advice_verdict(snap: &Snapshot, watts: f64, already_on: bool, now: i64) -> (&'static str, Option<f64>, Option<f64>) {
    let extra = if already_on { 0.0 } else { watts };
    let with_load = runtime_hours(snap.usable_wh, Some(snap.house_w.unwrap_or(0.0) + extra));
    let solar_cover = match snap.surplus_w {
        Some(s) if watts > 0.0 => Some((s / watts).clamp(0.0, 1.0)),
        _ => None,
    };
    if already_on {
        return ("already_on", solar_cover, with_load);
    }
    if snap.pv_w.unwrap_or(0.0) > 50.0 && solar_cover.map_or(false, |c| c >= 0.8) {
        return ("good_solar", solar_cover, with_load);
    }
    let soc = snap.soc_pct.unwrap_or(0.0);
    let sun_ahead = snap.best_solar.map_or(false, |(at, w, _)| at > now + HOUR && w >= watts + snap.house_w.unwrap_or(0.0) * 0.5);
    if soc >= 70.0 && with_load.map_or(false, |h| h >= 8.0) && !(sun_ahead && watts >= 1500.0) {
        return ("ok_battery", solar_cover, with_load);
    }
    if sun_ahead {
        return ("wait", solar_cover, with_load);
    }
    if soc < 35.0 || with_load.map_or(false, |h| h < 4.0) {
        return ("avoid", solar_cover, with_load);
    }
    ("ok_battery", solar_cover, with_load)
}

/// Forecast.Solar hourly watts ("YYYY-MM-DD HH:mm:ss" → W) from the forecast cache, if any.
fn forecast_watts(deps: &ToolDeps) -> Vec<(i64, f64)> {
    let rows = deps.forecast_rows("solar");
    let start = rows.len().saturating_sub(3);
    let mut pts = vec![];
    for data in &rows[start..] {
        let Ok(v) = serde_json::from_str::<Value>(data) else { continue };
        if let Some(w) = v.get("watts").and_then(Value::as_object) {
            for (k, w) in w {
                if let (Some(t), Some(w)) = (parse_local(k, &deps.tz), w.as_f64()) {
                    pts.push((t, w));
                }
            }
        }
    }
    pts.sort_by_key(|p| p.0);
    pts
}

/// Sunniest hour in the next 24 h: forecast when cached, else the inverter's typical day.
fn best_solar(deps: &ToolDeps, inverter: Option<&Device>, now: i64) -> Option<(i64, f64, &'static str)> {
    let ahead: Vec<(i64, f64)> = forecast_watts(deps).into_iter().filter(|p| p.0 > now && p.0 <= now + 24 * HOUR).collect();
    if let Some(first) = ahead.first() {
        let top = ahead.iter().fold(*first, |a, b| if b.1 > a.1 { *b } else { a });
        return Some((top.0, top.1, "forecast"));
    }
    let inv = inverter?;
    let hist = deps.history_asc(&inv.id, "pv_power", now - 7 * 24 * HOUR, now, 20_000);
    if hist.len() < 12 {
        return None;
    }
    let samples: Vec<(i64, f64)> = hist.iter().map(|r| (r.timestamp, r.value)).collect();
    let profile = hourly_profile(&samples, |t| local_hour(t, &deps.tz));
    let mut best: Option<(i64, f64, &'static str)> = None;
    for i in 1..=24 {
        let t = now + i * HOUR;
        let w = profile[local_hour(t, &deps.tz)];
        if best.map_or(true, |b| w > b.1) {
            best = Some((t / HOUR * HOUR, (w + 0.5).floor(), "typical"));
        }
    }
    best
}

pub fn energy_snapshot(deps: &ToolDeps) -> Snapshot {
    let now = deps.now();
    let devices = deps.enabled_devices();
    let inverter = devices.iter().find(|d| d.kind == "felicity_inverter");
    let all = deps.all_devices();
    let bank = all.iter().find(|d| {
        let m = d.metadata.as_ref();
        m.and_then(|m| m.get("role")).and_then(Value::as_str) == Some("battery")
            && inverter.map_or(true, |inv| m.and_then(|m| m.get("linkedInverterId")).and_then(Value::as_str) == Some(inv.id.as_str()))
    });
    let storage = bank.and_then(|b| b.metadata.as_ref()).and_then(|m| m.get("storage"));
    let num_of = |v: Option<&Value>| -> Option<f64> {
        match v {
            Some(Value::Number(n)) => n.as_f64(),
            Some(Value::String(s)) => s.trim().parse().ok(),
            _ => None,
        }
    };
    let capacity_wh = num_of(storage.and_then(|s| s.get("capacityWh"))).filter(|c| *c > 0.0);
    let cutoff_pct = num_of(storage.and_then(|s| s.get("cutoffPct"))).filter(|c| c.is_finite()).unwrap_or(0.0);
    // The charge-counting SOC estimate (socSource "inverter") is not part of the open backend:
    // the inverter's own battery_soc is used, as the original does when no estimate is configured.
    let soc_pct = inverter.and_then(|i| deps.latest(&i.id, "battery_soc"));
    let house_w = inverter.and_then(|i| deps.latest(&i.id, "ac_output_power"));
    let pv_w = inverter.and_then(|i| deps.latest(&i.id, "pv_power"));
    let battery_w = inverter.and_then(|i| deps.latest(&i.id, "battery_power"));
    let usable = match (capacity_wh, soc_pct) {
        (Some(c), Some(s)) => Some(usable_wh(c, s, cutoff_pct)),
        _ => None,
    };
    Snapshot {
        soc_pct,
        capacity_wh,
        cutoff_pct,
        usable_wh: usable,
        house_w,
        pv_w,
        battery_w,
        surplus_w: match (pv_w, house_w) {
            (Some(p), Some(h)) => Some(p - h),
            _ => None,
        },
        runtime_h: runtime_hours(usable, house_w),
        best_solar: best_solar(deps, inverter, now),
    }
}

fn arg_str(args: &Map<String, Value>, k: &str) -> Option<String> {
    match args.get(k) {
        None | Some(Value::Null) => None,
        Some(Value::String(s)) if s.is_empty() => None,
        Some(Value::Bool(false)) => None,
        Some(v) => Some(super::answers::js_string(v)),
    }
}

/// The power of the thing the user wants to run: the device's own reading when on,
/// the most it drew in the last 7 days when off, else a typical value. Never the house total.
pub fn resolve_load(deps: &ToolDeps, args: &Map<String, Value>) -> Result<Map<String, Value>, String> {
    let load_w = args.get("loadW").map(|v| super::tools::js_number(v)).filter(|w| *w > 0.0);
    if let Some(w) = load_w {
        return Ok(super::intents::obj(json!({"name": arg_str(args, "name").unwrap_or_else(|| "load".into()), "watts": w, "source": "given"})));
    }
    let now = deps.now();
    if let Some(key) = arg_str(args, "device") {
        let d = match deps.find_device(&key, None) {
            Ok(d) => d,
            Err((e, _)) => {
                return match find_appliance(&key) {
                    Some(a) => Ok(super::intents::obj(json!({"name": a.en, "watts": a.watts, "source": "typical"}))),
                    None => Err(e),
                };
            }
        };
        let power = deps.latest(&d.id, "power_consumption");
        let sw = deps.latest(&d.id, "switch_state").or_else(|| deps.latest(&d.id, "ac_power"));
        if let Some(p) = power.filter(|p| *p > 5.0) {
            if sw != Some(0.0) {
                return Ok(super::intents::obj(json!({"name": d.name, "watts": p, "source": "device", "deviceId": d.id, "alreadyOn": true})));
            }
        }
        let mut hist: Vec<f64> = deps.history_asc(&d.id, "power_consumption", now - 7 * 24 * HOUR, now, 20_000).iter().map(|r| r.value).filter(|v| *v > 5.0).collect();
        let already_on = sw == Some(1.0);
        if !hist.is_empty() {
            hist.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
            let w = (hist[(hist.len() as f64 * 0.9).floor() as usize] + 0.5).floor();
            return Ok(super::intents::obj(json!({"name": d.name, "watts": w, "source": "device_history", "deviceId": d.id, "alreadyOn": already_on})));
        }
        if let Some(w) = type_watts(&d.kind).or_else(|| find_appliance(&d.name).map(|a| a.watts)) {
            return Ok(super::intents::obj(json!({"name": d.name, "watts": w, "source": "typical", "deviceId": d.id, "alreadyOn": already_on})));
        }
        return Err(format!("no power figure for {}", d.name));
    }
    let app = arg_str(args, "appliance").and_then(|k| appliance_by_key(&k).or_else(|| find_appliance(&k)));
    if let Some(a) = app {
        return Ok(super::intents::obj(json!({"name": a.en, "watts": a.watts, "source": "typical"})));
    }
    Ok(super::intents::obj(json!({"name": "a 1 kW load", "watts": 1000, "source": "typical"})))
}

const NOT_A_LOAD: &[&str] = &["lifepo4_battery", "felicity_inverter", "ecoflow_delta", "srne_controller", "virtual", "jbd_bms", "battery_bank", "unipower_bms"];

/// Storage and power-electronics devices are not a load ("battery_runtime(device: Banco Principal)").
fn drop_non_load(deps: &ToolDeps, mut args: Map<String, Value>) -> Map<String, Value> {
    let Some(key) = arg_str(&args, "device") else { return args };
    let Ok(d) = deps.find_device(&key, None) else { return args };
    let role = d.metadata.as_ref().and_then(|m| m.get("role")).and_then(Value::as_str);
    if NOT_A_LOAD.contains(&d.kind.as_str()) || role == Some("battery") {
        args.remove("device");
        args.remove("deviceName");
    }
    args
}

pub fn battery_runtime(deps: &ToolDeps, raw: &Map<String, Value>) -> Value {
    let args = drop_non_load(deps, raw.clone());
    let snap = energy_snapshot(deps);
    let mut out = snap.to_json();
    out.insert("runtimeWithLoadH".into(), Value::Null);
    if snap.capacity_wh.is_none() {
        out.insert("error".into(), json!("battery capacity not configured (metadata.storage.capacityWh on the battery device)"));
    } else if snap.soc_pct.is_none() {
        out.insert("error".into(), json!("no battery SOC reading"));
    }
    let wants = args.get("loadW").map_or(false, |v| !v.is_null()) || arg_str(&args, "device").is_some() || arg_str(&args, "appliance").is_some();
    if wants {
        match resolve_load(deps, &args) {
            Err(e) => {
                out.insert("error".into(), json!(e));
                return Value::Object(out);
            }
            Ok(load) => {
                let w = load.get("watts").and_then(Value::as_f64).unwrap_or(0.0);
                let on = load.get("alreadyOn").and_then(Value::as_bool) == Some(true);
                let rt = runtime_hours(snap.usable_wh, Some(snap.house_w.unwrap_or(0.0) + if on { 0.0 } else { w }));
                out.insert("load".into(), Value::Object(load));
                out.insert("runtimeWithLoadH".into(), json!(rt));
            }
        }
    }
    Value::Object(out)
}

pub fn energy_advice(deps: &ToolDeps, args: &Map<String, Value>) -> Value {
    let now = deps.now();
    let snap = energy_snapshot(deps);
    let mut out = snap.to_json();
    match resolve_load(deps, args) {
        Err(e) => {
            let name = arg_str(args, "device").or_else(|| arg_str(args, "appliance")).unwrap_or_else(|| "?".into());
            out.insert("verdict".into(), json!("avoid"));
            out.insert("load".into(), json!({"name": name, "watts": 0, "source": "typical"}));
            out.insert("runtimeWithLoadH".into(), Value::Null);
            out.insert("solarCover".into(), Value::Null);
            out.insert("error".into(), json!(e));
        }
        Ok(load) => {
            let w = load.get("watts").and_then(Value::as_f64).unwrap_or(0.0);
            let on = load.get("alreadyOn").and_then(Value::as_bool) == Some(true);
            let (verdict, cover, rt) = advice_verdict(&snap, w, on, now);
            out.insert("load".into(), Value::Object(load));
            out.insert("verdict".into(), json!(verdict));
            out.insert("solarCover".into(), json!(cover));
            out.insert("runtimeWithLoadH".into(), json!(rt));
            if snap.soc_pct.is_none() {
                out.insert("error".into(), json!("no battery reading"));
            }
        }
    }
    Value::Object(out)
}

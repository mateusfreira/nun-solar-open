//! Main-bank forecast learned from the batteries' BMS: GET /api/energy-forecast.
//!
//!   battery W ≈ solarGain × solar − loadGain × load − idleW   (+ = charging), capped near full by `taper`
//!
//! Hourly, while the main bank reads its % from a BMS (storage.socSource "bank"): refit from a
//! week of BMS + inverter readings, write down a 24 h forecast, and score the old ones against
//! what the BMS then saw. Model and log live in settings (`energy_forecast_model` / `_log`).

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::Duration;

use axum::{routing::get, Extension, Json, Router};
use chrono::{TimeZone, Timelike};
use nunsolar_core::{device_type, now_ms, Device};
use nunsolar_store::Store;
use serde_json::{json, Value};

use crate::app::App;

const H: i64 = 3_600_000;
const STEP: i64 = H / 4; // 15 min: the inverter's cloud gives one snapshot per 5 min, too noisy alone
const WEEK: i64 = 7 * 24 * H;
const HORIZONS: [i64; 4] = [3, 6, 12, 24];
/// The 2026-12-14 measurement (2,262 W of solar surplus put 1,816 W into the packs) and a cautious taper.
const DEFAULT_GAINS: [f64; 3] = [0.9, 1.05, 60.0];
const DEFAULT_TAPER: [(f64, f64); 4] = [(95.0, 3000.0), (97.0, 1800.0), (99.0, 600.0), (100.0, 0.0)];
const MODEL_KEY: &str = "energy_forecast_model";
const LOG_KEY: &str = "energy_forecast_log";

type Row = (i64, f64);

fn r1(x: f64) -> f64 {
    (x * 10.0).round() / 10.0
}

/// Gains (solar, load, idle W) and the taper (% → most W taken).
pub struct Flow {
    pub g: [f64; 3],
    pub taper: Vec<(f64, f64)>,
}

impl Flow {
    pub fn of(m: &Value) -> Flow {
        let n = |v: &Value| v.as_f64().unwrap_or(0.0);
        let taper = m["taper"].as_array().into_iter().flatten().map(|p| (n(&p["socPct"]), n(&p["maxW"]))).collect();
        Flow { g: [n(&m["solarGain"]), n(&m["loadGain"]), n(&m["idleW"])], taper }
    }
    fn power(&self, solar: f64, load: f64) -> f64 {
        self.g[0] * solar.max(0.0) - self.g[1] * load.max(0.0) - self.g[2]
    }
    /// Most the bank takes at this % (no limit below the taper), linear between points.
    fn cap(&self, soc: f64) -> f64 {
        let t = &self.taper;
        match t.first() {
            Some(&(s0, _)) if soc >= s0 => t
                .windows(2)
                .find(|w| soc <= w[1].0)
                .map_or(t[t.len() - 1].1, |w| w[0].1 + (w[1].1 - w[0].1) * (soc - w[0].0) / (w[1].0 - w[0].0).max(1e-9)),
            _ => f64::INFINITY,
        }
    }
}

/// 15-min averages of (solar, load, battery, soc) where all four have a value.
pub fn buckets(series: [&[Row]; 4]) -> Vec<[f64; 4]> {
    let avg: Vec<BTreeMap<i64, f64>> = series
        .iter()
        .map(|rows| {
            let mut m: BTreeMap<i64, (f64, f64)> = BTreeMap::new();
            for &(t, v) in rows.iter().filter(|r| r.1.is_finite()) {
                let e = m.entry(t.div_euclid(STEP)).or_default();
                *e = (e.0 + v, e.1 + 1.0);
            }
            m.into_iter().map(|(k, (s, n))| (k, s / n)).collect()
        })
        .collect();
    avg[2].iter().filter_map(|(k, &b)| Some([*avg[0].get(k)?, *avg[1].get(k)?, b, *avg[3].get(k)?])).collect()
}

/// Gauss-Jordan on an augmented 3×4 matrix.
fn solve3(mut m: [[f64; 4]; 3]) -> Option<[f64; 3]> {
    for c in 0..3 {
        let p = (c..3).max_by(|&a, &b| m[a][c].abs().total_cmp(&m[b][c].abs()))?;
        if m[p][c].abs() < 1e-9 {
            return None;
        }
        m.swap(c, p);
        for r in (0..3).filter(|&r| r != c) {
            let f = m[r][c] / m[c][c];
            for k in c..4 {
                m[r][k] -= f * m[c][k];
            }
        }
    }
    Some([0, 1, 2].map(|i| m[i][3] / m[i][i]))
}

/// Least squares of battery W on (solar, −load, −1), leaving out the top of a charge; the default
/// until there are 3 h of both sun and night. Then the taper: the most the bank took at each % from
/// 90 when clearly offered more (≥ 1.3 × + 100 W, so not a cloud), seen 3+ times per point.
pub fn build_model(s: &[[f64; 4]]) -> Value {
    let usable: Vec<&[f64; 4]> = s.iter().filter(|x| !(x[2] > 0.0 && x[3] >= 90.0)).collect();
    let hours = |sun: bool| usable.iter().filter(|x| (x[0] >= 50.0) == sun).count() as f64 / 4.0;
    let (day, night) = (hours(true), hours(false));
    let mut m = [[0.0; 4]; 3];
    for x in &usable {
        let r = [x[0], -x[1], -1.0, x[2]];
        for i in 0..3 {
            for j in 0..4 {
                m[i][j] += r[i] * r[j];
            }
        }
    }
    let fit = (day >= 3.0 && night >= 3.0).then(|| solve3(m)).flatten();
    let r3 = |x: f64| (x * 1000.0).round() / 1000.0;
    let g = fit.map_or(DEFAULT_GAINS, |g| [r3(g[0].clamp(0.6, 1.05)), r3(g[1].clamp(0.95, 1.5)), g[2].clamp(0.0, 500.0).round()]);
    let f = Flow { g, taper: vec![] };
    let rms = (!usable.is_empty()).then(|| (usable.iter().map(|x| (f.power(x[0], x[1]) - x[2]).powi(2)).sum::<f64>() / usable.len() as f64).sqrt().round());

    let mut by: BTreeMap<i64, Vec<f64>> = BTreeMap::new();
    for x in s.iter().filter(|x| x[3] >= 90.0 && x[2] >= 0.0 && f.power(x[0], x[1]) >= 1.3 * x[2] + 100.0) {
        by.entry((x[3].round() as i64).min(100)).or_default().push(x[2]);
    }
    let mut taper: Vec<(f64, f64)> = by
        .into_iter()
        .filter(|(_, w)| w.len() >= 3)
        .map(|(k, mut w)| {
            w.sort_by(f64::total_cmp);
            (k as f64, w[(0.9 * (w.len() - 1) as f64) as usize].round())
        })
        .collect();
    let learned = taper.len() >= 2;
    if !learned {
        taper = DEFAULT_TAPER.to_vec();
    } else if taper[taper.len() - 1].0 < 100.0 {
        taper.push((100.0, 0.0));
    }
    for i in 1..taper.len() {
        taper[i].1 = taper[i].1.min(taper[i - 1].1); // never rises as the bank fills
    }
    json!({
        "kind": if fit.is_some() { "fitted" } else { "default" }, "solarGain": g[0], "loadGain": g[1], "idleW": g[2],
        "dayHours": r1(day), "nightHours": r1(night), "rmsErrorW": rms,
        "taper": taper.iter().map(|p| json!({ "socPct": p.0, "maxW": p.1 })).collect::<Vec<_>>(),
        "taperKind": if learned { "learned" } else { "default" },
    })
}

/// One slice: solar in, house load out only while above the cut-off (a bank at its cut-off powers
/// nothing but still recharges), charging capped near full. Returns (Wh after, battery W).
pub fn step(f: &Flow, wh: f64, cap: f64, floor: f64, solar: f64, load: f64, dt: f64) -> (f64, f64) {
    let mut w = if wh > floor + 1e-6 { f.power(solar, load) } else { (f.g[0] * solar.max(0.0)).max(0.0) };
    if w > 0.0 {
        w = w.min(f.cap(wh / cap * 100.0));
    }
    let next = cap.min(wh + w * dt);
    (if w < 0.0 && next < floor { wh.min(floor) } else { next }, w)
}

/// Hourly points for `hours`, and when the bank first gets full and first hits its cut-off.
pub fn forecast(f: &Flow, start: i64, cap: f64, soc: f64, cutoff: f64, load: &dyn Fn(i64) -> f64, solar: &dyn Fn(i64) -> f64, hours: i64) -> (Vec<Value>, Option<i64>, Option<i64>) {
    let (floor, mut wh) = (cap * cutoff / 100.0, cap * soc.clamp(0.0, 100.0) / 100.0);
    let pt = |t: i64, wh: f64| json!({ "t": t, "socPct": r1(wh / cap * 100.0) });
    let (mut pts, mut full, mut cut) = (vec![pt(start, wh)], None, None);
    for i in 0..hours * 4 {
        let t = start + i * STEP;
        let (next, w) = step(f, wh, cap, floor, solar(t), load(t), 0.25);
        let when = |gap: f64| Some(t + ((gap / (w.abs() * 0.25).max(1e-9)).min(1.0) * STEP as f64).round() as i64);
        if full.is_none() && wh < cap - 1e-6 && next >= cap - 1e-6 {
            full = when(cap - wh);
        }
        if cut.is_none() && wh > floor + 1e-6 && next <= floor + 1e-6 {
            cut = when(wh - floor);
        }
        wh = next;
        if i % 4 == 3 {
            pts.push(pt(t + STEP, wh));
        }
    }
    (pts, full, cut)
}

/// Average W per hour of day; hours without data take the overall mean.
fn profile(rows: &[Row], hour: &dyn Fn(i64) -> usize) -> [f64; 24] {
    let (mut s, mut n) = ([0.0; 24], [0.0; 24]);
    for &(t, v) in rows.iter().filter(|r| r.1.is_finite()) {
        s[hour(t)] += v.max(0.0);
        n[hour(t)] += 1.0;
    }
    let mean = s.iter().sum::<f64>() / n.iter().sum::<f64>().max(1.0);
    std::array::from_fn(|h| if n[h] > 0.0 { s[h] / n[h] } else { mean })
}

/// (mean miss, bias) of signed errors.
fn miss(errs: &[f64]) -> (Option<f64>, Option<f64>) {
    let mean = |xs: Vec<f64>| (!xs.is_empty()).then(|| r1(xs.iter().sum::<f64>() / xs.len() as f64));
    (mean(errs.iter().map(|e| e.abs()).collect()), mean(errs.to_vec()))
}

/// Logged forecasts against the BMS % (`soc` ascending): per horizon, and for the full / cut-off times.
pub fn score(log: &[Value], soc: &[Row], now: i64) -> Value {
    let near = |t: i64| soc.iter().filter(|r| (r.0 - t).abs() <= 600_000).min_by_key(|r| (r.0 - t).abs()).map(|r| r.1);
    let num = |f: &Value, k: &str| f[k].as_f64().unwrap_or(0.0);
    let horizons: Vec<Value> = HORIZONS
        .iter()
        .map(|&h| {
            let errs: Vec<f64> = log
                .iter()
                .filter_map(|f| {
                    let t = f["madeAt"].as_i64()? + h * H;
                    let said = f["at"].as_array()?.iter().find(|a| a["h"] == h)?["socPct"].as_f64()?;
                    if t > now { None } else { Some(said - near(t)?) }
                })
                .collect();
            let (e, b) = miss(&errs);
            json!({ "h": h, "n": errs.len(), "meanAbsErr": e, "bias": b })
        })
        .collect();
    // Called but it didn't happen in the next 24 h, or happened but wasn't called = a wrong call.
    let event = |key: &str, hit: &dyn Fn(&Value, f64) -> bool, skip: &dyn Fn(&Value) -> bool| {
        let (mut errs, mut n, mut wrong) = (vec![], 0, 0);
        for f in log.iter().filter(|f| !skip(f)) {
            let (made, called) = (f["madeAt"].as_i64().unwrap_or(0), f[key].as_i64());
            let end = made + 24 * H;
            let real = soc.iter().find(|r| r.0 > made && r.0 <= end.min(now) && hit(f, r.1)).map(|r| r.0);
            if real.is_none() && (end > now || called.is_none()) {
                continue;
            }
            n += 1;
            match (real, called) {
                (Some(r), Some(c)) => errs.push((r - c) as f64 / H as f64),
                _ => wrong += 1,
            }
        }
        let (e, b) = miss(&errs);
        json!({ "n": n, "meanAbsErrH": e, "biasH": b, "wrongCalls": wrong })
    };
    json!({
        "horizons": horizons,
        "full": event("fullAt", &|_, v| v >= 99.5, &|f| num(f, "socPct") >= 99.0),
        "cutoff": event("cutoffAt", &|f, v| v <= num(f, "cutoffPct") + 0.5, &|f| num(f, "socPct") <= num(f, "cutoffPct") + 1.0),
        "since": log.iter().filter_map(|f| f["madeAt"].as_i64()).min(),
        "logged": log.len(),
    })
}

// ── service ────────────────────────────────────────────────────────────────

pub struct Setup {
    pub inv: String,
    pub battery: String,
    pub bank: String,
    pub cap: f64,
    pub cutoff: f64,
}

/// The battery linked to the Felicity inverter, when it reads its % from a BMS device.
pub fn find_setup(devices: &[Device]) -> Option<Setup> {
    let meta = |d: &Device, k: &str| d.metadata.as_ref().map_or(Value::Null, |m| m[k].clone());
    let num = |v: &Value| v.as_f64().or_else(|| v.as_str()?.trim().parse().ok());
    let on = || devices.iter().filter(|d| d.enabled);
    let inv = on().find(|d| d.kind == device_type::FELICITY_INVERTER)?;
    let battery = devices.iter().find(|d| meta(d, "role") == "battery" && meta(d, "linkedInverterId") == inv.id.as_str())?;
    let st = meta(battery, "storage");
    let bank = match st["bankDeviceId"].as_str().filter(|s| !s.is_empty()) {
        Some(id) => on().find(|d| d.id == id),
        None => on().find(|d| d.kind == device_type::UNIPOWER_BMS),
    }?;
    let cap = num(&st["capacityWh"]).filter(|c| *c > 0.0)?;
    (st["socSource"] == "bank").then(|| Setup { inv: inv.id.clone(), battery: battery.id.clone(), bank: bank.id.clone(), cap, cutoff: num(&st["cutoffPct"]).unwrap_or(0.0) })
}

/// Readings ascending.
fn history(store: &Store, device: &str, metric: &str, from: i64, to: i64) -> Vec<Row> {
    let rows = store.history(device, metric, from, to, 60_000).unwrap_or_default();
    rows.into_iter().rev().map(|r| (r.timestamp, r.value)).collect()
}

fn read(store: &Store, key: &str) -> Value {
    store.setting(key).ok().flatten().and_then(|s| serde_json::from_str(&s).ok()).unwrap_or(Value::Null)
}

fn save(store: &Store, key: &str, v: Value) {
    if let Err(e) = store.set_settings(&BTreeMap::from([(key.to_string(), v.to_string())])) {
        tracing::warn!("energy forecast: saving {key} failed: {e:#}");
    }
}

/// Forecast from the BMS % now (if fresh), the week's load profile and the solar forecast
/// (Forecast.Solar watts, else the week's typical solar day).
fn forecast_now(store: &Store, tz: &str, s: &Setup, model: &Value, now: i64) -> Option<Value> {
    let soc = history(store, &s.bank, "battery_soc", now - 600_000, now).last()?.1;
    let tz: chrono_tz::Tz = tz.parse().unwrap_or(chrono_tz::UTC);
    let hour = |t: i64| tz.timestamp_millis_opt(t).single().map_or(0, |d| d.hour() as usize);
    let load = profile(&history(store, &s.inv, "ac_output_power", now - WEEK, now), &hour);
    let typical = profile(&history(store, &s.inv, "pv_power", now - WEEK, now), &hour);
    let body = crate::routes_dashboard::forecast_body(store, "solar").unwrap_or_default();
    let parse = |k: &str| chrono::NaiveDateTime::parse_from_str(k, "%Y-%m-%d %H:%M:%S").ok().and_then(|n| tz.from_local_datetime(&n).earliest());
    let mut watts: Vec<Row> = body["forecast"]["watts"].as_object().into_iter().flatten().filter_map(|(k, w)| Some((parse(k)?.timestamp_millis(), w.as_f64()?))).collect();
    watts.sort_by_key(|p| p.0);
    let solar = |t: i64| match watts.iter().position(|p| p.0 > t) {
        Some(i) if i > 0 => {
            let (a, b) = (watts[i - 1], watts[i]);
            a.1 + (b.1 - a.1) * (t - a.0) as f64 / (b.0 - a.0) as f64
        }
        _ => typical[hour(t)],
    };
    let (pts, full, cut) = forecast(&Flow::of(model), now, s.cap, soc, s.cutoff, &|t| load[hour(t)], &solar, 24);
    let at: Vec<Value> = HORIZONS.iter().map(|&h| json!({ "h": h, "socPct": pts[h as usize]["socPct"] })).collect();
    Some(json!({ "madeAt": now, "socPct": soc, "cutoffPct": s.cutoff, "modelKind": model["kind"], "fullAt": full, "cutoffAt": cut, "at": at, "points": pts }))
}

/// Refit and write down a forecast, once per clock hour.
fn tick(store: &Store, tz: &str, last_hour: i64, now: i64) -> i64 {
    let Some(s) = find_setup(&store.devices().unwrap_or_default()).filter(|_| now / H != last_hour) else { return last_hour };
    let rows = |d: &str, m: &str| history(store, d, m, now - WEEK, now);
    let model = build_model(&buckets([&rows(&s.inv, "pv_power"), &rows(&s.inv, "ac_output_power"), &rows(&s.bank, "battery_power"), &rows(&s.bank, "battery_soc")]));
    save(store, MODEL_KEY, json!({ "model": model, "fittedAt": now }));
    if let Some(mut f) = forecast_now(store, tz, &s, &model, now) {
        f.as_object_mut().map(|o| o.remove("points"));
        let mut log: Vec<Value> = read(store, LOG_KEY).as_array().into_iter().flatten().filter(|e| e["madeAt"].as_i64() >= Some(now - 2 * WEEK)).cloned().collect();
        log.push(f);
        save(store, LOG_KEY, Value::from(log));
    }
    now / H
}

pub fn summary(store: &Store, tz: &str, now: i64) -> Value {
    let saved = read(store, MODEL_KEY);
    let model = if saved["model"].is_object() { saved["model"].clone() } else { build_model(&[]) };
    let Some(s) = find_setup(&store.devices().unwrap_or_default()) else {
        return json!({ "setup": null, "model": model, "fittedAt": saved["fittedAt"], "accuracy": null, "latest": null });
    };
    let log = read(store, LOG_KEY).as_array().cloned().unwrap_or_default();
    let from = log.iter().filter_map(|f| f["madeAt"].as_i64()).min().unwrap_or(now);
    json!({
        "setup": { "batteryId": s.battery, "bankDeviceId": s.bank, "inverterId": s.inv },
        "fittedAt": saved["fittedAt"],
        "accuracy": score(&log, &history(store, &s.bank, "battery_soc", from, now), now),
        "latest": forecast_now(store, tz, &s, &model, now),
        "model": model,
    })
}

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new().route("/api/energy-forecast", get(|Extension(app): Extension<Arc<App>>| async move { Json(summary(&app.store, &app.timezone(), now_ms())) }))
}

/// Checks every 5 min (first after a minute); the work runs once per clock hour.
pub fn start(app: &Arc<App>) {
    let weak = Arc::downgrade(app);
    tokio::spawn(async move {
        let mut last = -1;
        tokio::time::sleep(Duration::from_secs(60)).await;
        while let Some(app) = weak.upgrade() {
            let (store, tz) = (app.store.clone(), app.timezone());
            drop(app);
            last = tokio::task::spawn_blocking(move || tick(&store, &tz, last, now_ms())).await.unwrap_or(last);
            tokio::time::sleep(Duration::from_secs(5 * 60)).await;
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fit_recovers_the_losses_and_learns_the_taper() {
        let truth = Flow { g: [0.85, 1.1, 120.0], taper: vec![] };
        let mut s: Vec<[f64; 4]> = (0..48).map(|i| (i as f64 * 97.0 % 3000.0, 300.0 + i as f64 * 37.0 % 900.0)).map(|(sol, load)| [sol, load, truth.power(sol, load), 60.0]).collect();
        s.extend((0..16).map(|i| [0.0, 400.0 + i as f64 * 20.0, truth.power(0.0, 400.0 + i as f64 * 20.0), 50.0]));
        s.extend([96.0, 98.0].iter().flat_map(|&soc| [[5000.0, 300.0, 2000.0 - (soc - 96.0) * 500.0, soc]; 3]));
        let m = build_model(&s);
        assert_eq!((m["kind"].as_str(), m["solarGain"].as_f64(), m["loadGain"].as_f64(), m["idleW"].as_f64()), (Some("fitted"), Some(0.85), Some(1.1), Some(120.0)));
        assert_eq!((m["taperKind"].as_str(), Flow::of(&m).taper), (Some("learned"), vec![(96.0, 2000.0), (98.0, 1000.0), (100.0, 0.0)]));
        assert_eq!(build_model(&s[..10])["kind"], "default");
    }

    #[test]
    fn forecast_finds_full_and_cutoff_and_is_scored() {
        let f = Flow::of(&build_model(&[]));
        let (pts, full, cut) = forecast(&f, 0, 24_000.0, 50.0, 10.0, &|_| 0.0, &|_| 5000.0, 24);
        assert_eq!((full.map(|t| t / 60_000), cut, pts[24]["socPct"].as_f64()), (Some(480), None, Some(100.0))); // slow above 95 %
        let (_, full, cut) = forecast(&f, 0, 24_000.0, 50.0, 10.0, &|_| 2000.0, &|_| 0.0, 24);
        assert_eq!((full, cut.map(|t| t / 60_000)), (None, Some(266))); // 9,600 Wh at 2,160 W = 4.44 h
        let log = vec![json!({ "madeAt": 0, "socPct": 50, "cutoffPct": 10, "fullAt": 3 * H, "at": [{ "h": 3, "socPct": 60 }] })];
        let acc = score(&log, &[(3 * H, 55.0), (4 * H, 100.0)], 30 * H);
        assert_eq!((acc["horizons"][0]["meanAbsErr"].as_f64(), acc["full"]["biasH"].as_f64(), acc["logged"].as_u64()), (Some(5.0), Some(1.0), Some(1)));
    }
}

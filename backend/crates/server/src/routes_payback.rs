//! Payback: GET /api/payback, PATCH /api/devices/{id}/payback.
//!
//! What the equipment cost and how much it has saved so far. Off-grid, every kWh
//! the house used is a kWh not bought from the grid, so a day's saving = the house
//! consumption that day × the electricity price. Savings pay the counted devices
//! one by one, in their order: #1 until paid, then #2, …
//!
//! Consumption = the Felicity plant's `backupLoad`, from the daily charts cached in
//! `felicity_chart_cache`. This never calls the Felicity cloud: days the cache does
//! not have count as 0, and the ones inside the history are reported (`range.missingDays`).
//!
//! Yield: a day's saving as a % of what was invested by that day (the counted devices
//! bought on or before it), so it reads like the return of a financial investment:
//! per day, per month (30 days) and per year (365 days) at the last 30 days' pace.
//!
//! A device stores `metadata.payback = {enabled, price, purchaseDate, order, note?}`.
//! The PATCH sets only that key and does not restart the collector.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use axum::extract::{Path, Query};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::routing::{get, patch};
use axum::{Extension, Json, Router};
use chrono::NaiveDate;
use nunsolar_core::{now_ms, Device};
use nunsolar_store::Store;
use serde::Deserialize;
use serde_json::{json, Map, Value};

use crate::app::App;
use crate::routes_dashboard::{add_days, date_in_tz, parse_chart_day};

type Ext = Extension<Arc<App>>;

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new().route("/api/payback", get(payback)).route("/api/devices/{id}/payback", patch(set_payback))
}

fn error(status: u16, msg: &str) -> Response {
    (StatusCode::from_u16(status).unwrap_or(StatusCode::INTERNAL_SERVER_ERROR), Json(json!({ "error": msg }))).into_response()
}

// ── What a device stores ────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq)]
pub struct Config {
    pub enabled: bool,
    pub price: f64,
    /// YYYY-MM-DD, or empty.
    pub purchase_date: String,
    pub order: f64,
    pub note: Option<String>,
}

impl Config {
    pub fn to_json(&self) -> Value {
        let mut o = Map::new();
        o.insert("enabled".into(), json!(self.enabled));
        o.insert("price".into(), num(self.price));
        o.insert("purchaseDate".into(), json!(self.purchase_date));
        o.insert("order".into(), num(self.order));
        if let Some(n) = &self.note {
            o.insert("note".into(), json!(n));
        }
        Value::Object(o)
    }
}

/// A JSON number: whole values without a fraction (8000, not 8000.0).
fn num(x: f64) -> Value {
    if x.is_finite() && x.fract() == 0.0 && x.abs() < 9.0e15 {
        json!(x as i64)
    } else {
        json!(x)
    }
}

/// A number from JSON: numbers, numeric strings; missing or null = 0; anything else NaN.
fn number(v: Option<&Value>) -> f64 {
    match v {
        None | Some(Value::Null) => 0.0,
        Some(Value::Number(n)) => n.as_f64().unwrap_or(f64::NAN),
        Some(Value::String(s)) if s.trim().is_empty() => 0.0,
        Some(Value::String(s)) => s.trim().parse().unwrap_or(f64::NAN),
        Some(Value::Bool(b)) => f64::from(u8::from(*b)),
        Some(_) => f64::NAN,
    }
}

/// The shape YYYY-MM-DD (digits and dashes; not whether the day exists).
fn is_ymd(s: &str) -> bool {
    let b = s.as_bytes();
    b.len() == 10 && b.iter().enumerate().all(|(i, c)| if i == 4 || i == 7 { *c == b'-' } else { c.is_ascii_digit() })
}

/// `metadata.payback`, tolerant of whatever was stored. None = the device has none.
pub fn read_config(metadata: Option<&Value>) -> Option<Config> {
    let p = metadata?.get("payback")?.as_object()?;
    let price = number(p.get("price"));
    let order = number(p.get("order"));
    Some(Config {
        enabled: p.get("enabled") == Some(&Value::Bool(true)),
        price: if price.is_finite() && price > 0.0 { price } else { 0.0 },
        purchase_date: p.get("purchaseDate").and_then(Value::as_str).filter(|d| is_ymd(d)).unwrap_or("").to_string(),
        order: if order.is_finite() { order } else { 0.0 },
        note: p.get("note").and_then(Value::as_str).filter(|n| !n.is_empty()).map(str::to_string),
    })
}

/// Checks a PATCH body; Err = why it can't be saved.
pub fn validate(body: &Value) -> Result<Config, String> {
    let get = |k: &str| body.get(k);
    let enabled = get("enabled") == Some(&Value::Bool(true));
    let price = number(get("price"));
    if !price.is_finite() || price < 0.0 {
        return Err("price must be a number ≥ 0".into());
    }
    let purchase_date = match get("purchaseDate") {
        None | Some(Value::Null) => String::new(),
        Some(Value::String(s)) => s.clone(),
        Some(other) => other.to_string(),
    };
    if !purchase_date.is_empty() && !is_ymd(&purchase_date) {
        return Err("purchaseDate must be YYYY-MM-DD".into());
    }
    if enabled && !(price > 0.0) {
        return Err("a counted device needs a price".into());
    }
    if enabled && purchase_date.is_empty() {
        return Err("a counted device needs a purchase date".into());
    }
    let order = number(get("order"));
    let note = get("note").and_then(Value::as_str).map(str::trim).filter(|n| !n.is_empty()).map(|n| n.chars().take(200).collect());
    Ok(Config { enabled, price, purchase_date, order: if order.is_finite() { order } else { 0.0 }, note })
}

/// Sets `metadata.payback` on a device, keeping the rest of its metadata.
pub fn save_config(store: &Store, id: &str, body: &Value) -> Result<Value, (u16, String)> {
    let internal = |e: anyhow::Error| {
        tracing::error!("payback: saving failed: {e:#}");
        (500, "Internal server error".to_string())
    };
    let mut device = store.device(id).map_err(internal)?.ok_or((404, "Device not found".to_string()))?;
    let cfg = validate(body).map_err(|e| (400, e))?;
    let mut meta = device.metadata.take().and_then(|m| m.as_object().cloned()).unwrap_or_default();
    meta.insert("payback".into(), cfg.to_json());
    device.metadata = Some(Value::Object(meta));
    store.upsert_device(&device).map_err(internal)?;
    Ok(json!({"deviceId": device.id, "payback": cfg.to_json()}))
}

// ── Paying the devices in order ─────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq)]
pub struct DaySaving {
    pub date: String,
    pub kwh: f64,
    pub value: f64,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Item {
    pub device_id: String,
    pub name: String,
    pub kind: String,
    pub price: f64,
    pub purchase_date: String,
    pub order: f64,
    pub paid: f64,
    pub remaining: f64,
    pub pct: f64,
    /// The day the savings finished paying it (None while not paid).
    pub paid_off_date: Option<String>,
    /// When it will be paid at the recent pace (None when paid, or no pace).
    pub forecast_date: Option<String>,
}

impl Item {
    pub fn new(device_id: &str, name: &str, kind: &str, price: f64, purchase_date: &str, order: f64) -> Item {
        Item {
            device_id: device_id.into(),
            name: name.into(),
            kind: kind.into(),
            price,
            purchase_date: purchase_date.into(),
            order,
            paid: 0.0,
            remaining: price,
            pct: 0.0,
            paid_off_date: None,
            forecast_date: None,
        }
    }

    fn to_json(&self) -> Value {
        json!({
            "deviceId": self.device_id, "name": self.name, "type": self.kind,
            "price": num(self.price), "purchaseDate": self.purchase_date, "order": num(self.order),
            "paid": num(self.paid), "remaining": num(self.remaining), "pct": num(self.pct),
            "paidOffDate": self.paid_off_date, "forecastDate": self.forecast_date,
        })
    }
}

#[derive(Debug, Clone, PartialEq, Default)]
pub struct Totals {
    pub investment: f64,
    pub saved: f64,
    pub paid: f64,
    pub remaining: f64,
    pub pct: f64,
    pub counting_since: Option<String>,
    pub paid_off_date: Option<String>,
    pub forecast_date: Option<String>,
}

pub fn daily_savings(days: &[(String, f64)], price: f64) -> Vec<DaySaving> {
    days.iter().map(|(date, kwh)| DaySaving { date: date.clone(), kwh: *kwh, value: kwh * price }).collect()
}

/// Pays the items in order with the days' savings (from the earliest purchase date on).
/// `pace_per_day`: money saved per day lately, to forecast when what remains gets paid.
pub fn allocate(mut items: Vec<Item>, days: &[DaySaving], today: &str, pace_per_day: f64) -> (Vec<Item>, Totals) {
    items.sort_by(|a, b| {
        a.order
            .partial_cmp(&b.order)
            .unwrap_or(std::cmp::Ordering::Equal)
            .then_with(|| a.purchase_date.cmp(&b.purchase_date))
            .then_with(|| a.name.cmp(&b.name))
    });
    let start = items.iter().map(|i| i.purchase_date.as_str()).filter(|d| !d.is_empty()).min().unwrap_or("").to_string();
    let mut counted: Vec<&DaySaving> = if start.is_empty() { Vec::new() } else { days.iter().filter(|d| d.date >= start).collect() };
    counted.sort_by(|a, b| a.date.cmp(&b.date));

    let mut k = 0;
    let mut saved = 0.0;
    for d in counted {
        let mut money = d.value;
        saved += money;
        while money > 1e-9 && k < items.len() {
            let it = &mut items[k];
            let take = money.min(it.remaining);
            it.paid += take;
            it.remaining -= take;
            money -= take;
            if it.remaining <= 1e-9 {
                it.remaining = 0.0;
                it.paid_off_date = Some(d.date.clone());
                k += 1;
            }
        }
    }
    // Forecast: what is left, in order, at the recent pace.
    let forecast = |owed: f64| (pace_per_day > 0.0).then(|| add_days(today, (owed / pace_per_day).ceil() as i64));
    let mut owed = 0.0;
    for it in &mut items {
        it.pct = if it.price > 0.0 { (it.paid / it.price * 100.0).min(100.0) } else { 100.0 };
        if it.remaining > 0.0 {
            owed += it.remaining;
            it.forecast_date = forecast(owed);
        }
    }
    let investment: f64 = items.iter().map(|i| i.price).sum();
    let paid: f64 = items.iter().map(|i| i.paid).sum();
    let totals = Totals {
        investment,
        saved,
        paid,
        remaining: (investment - paid).max(0.0),
        pct: if investment > 0.0 { (paid / investment * 100.0).min(100.0) } else { 0.0 },
        counting_since: (!start.is_empty()).then_some(start),
        paid_off_date: if items.iter().all(|i| i.paid_off_date.is_some()) { items.last().and_then(|i| i.paid_off_date.clone()) } else { None },
        forecast_date: if owed > 0.0 { forecast(owed) } else { None },
    };
    (items, totals)
}

// ── Yield ───────────────────────────────────────────────────────────────────

/// What was already invested on a day: the counted devices bought on or before it.
pub fn invested_by(items: &[Item], date: &str) -> f64 {
    items.iter().filter(|i| !i.purchase_date.is_empty() && i.purchase_date.as_str() <= date).map(|i| i.price).sum()
}

/// A saving as a % of the investment behind it (0 while nothing is invested).
pub fn yield_pct(saving: f64, invested: f64) -> f64 {
    if invested > 0.0 {
        saving / invested * 100.0
    } else {
        0.0
    }
}

// ── House consumption per day, from the cached charts ───────────────────────

/// House kWh per plant|date. Past days never change, so each is worked out once.
#[derive(Default)]
pub struct DayKwh(Mutex<HashMap<String, f64>>);

/// One cached day: the 5-minute `backupLoad` watts added up, in kWh.
fn chart_kwh(data: &str, date: &str, tz: &str) -> f64 {
    let Ok(chart) = serde_json::from_str::<Value>(data) else { return 0.0 };
    let watts: f64 = parse_chart_day(&chart, date, tz).iter().map(|p| p.backup_load).sum();
    ((watts * 5.0 / 60.0 / 1000.0).max(0.0) * 1000.0).round() / 1000.0
}

/// Every cached day of the plant up to today, in date order.
pub fn consumption_by_day(store: &Store, memo: &DayKwh, plant: &str, today: &str, tz: &str) -> Vec<(String, f64)> {
    let dates: Vec<String> = store.with_conn(|c| {
        let Ok(mut st) = c.prepare("SELECT date FROM felicity_chart_cache WHERE plant_id = ?1 AND date <= ?2 ORDER BY date ASC") else {
            return Vec::new();
        };
        st.query_map([plant, today], |r| r.get::<_, String>(0)).map(|rows| rows.flatten().collect()).unwrap_or_default()
    });
    dates
        .into_iter()
        .map(|date| {
            let key = format!("{plant}|{date}");
            let known = if date == today { None } else { memo.0.lock().unwrap_or_else(|p| p.into_inner()).get(&key).copied() };
            let kwh = known.unwrap_or_else(|| {
                let data: Option<String> = store.with_conn(|c| {
                    c.query_row("SELECT data FROM felicity_chart_cache WHERE plant_id = ?1 AND date = ?2", [plant, date.as_str()], |r| r.get(0)).ok()
                });
                let kwh = data.map_or(0.0, |d| chart_kwh(&d, &date, tz));
                if date != today {
                    memo.0.lock().unwrap_or_else(|p| p.into_inner()).insert(key, kwh);
                }
                kwh
            });
            (date, kwh)
        })
        .collect()
}

/// The enabled Felicity inverter that has a cloud plant: (device id, plant id).
pub fn source_plant(devices: &[Device]) -> Option<(String, String)> {
    devices.iter().filter(|d| d.enabled && d.kind == "felicity_inverter").find_map(|d| {
        let plant = match d.connection_info.get("cloudStationId") {
            Some(Value::String(s)) if !s.is_empty() => s.clone(),
            Some(Value::Number(n)) => n.to_string(),
            _ => return None,
        };
        Some((d.id.clone(), plant))
    })
}

fn day_number(date: &str) -> Option<i64> {
    NaiveDate::parse_from_str(date, "%Y-%m-%d").ok().map(|d| d.signed_duration_since(NaiveDate::default()).num_days())
}

// ── The response ────────────────────────────────────────────────────────────

/// `days`: the house consumption per cached day, in date order. `source`: the Felicity device id.
#[allow(clippy::too_many_arguments)]
pub fn payback_body(
    devices: &[Device],
    source: Option<&str>,
    days: &[(String, f64)],
    price: f64,
    currency: &str,
    today: &str,
    from: Option<&str>,
    to: Option<&str>,
) -> Value {
    let days = daily_savings(days, price);
    let to = to.filter(|t| is_ymd(t) && *t <= today).unwrap_or(today).to_string();
    let from = from.filter(|f| is_ymd(f) && *f <= to.as_str()).map(str::to_string).unwrap_or_else(|| add_days(&to, -29));
    let in_range: Vec<&DaySaving> = days.iter().filter(|d| d.date >= from && d.date <= to).collect();
    // Missing days are the holes inside the history. Days before its first day are outside it
    // ("All" asks from 2000-01-01), and with no history there is nothing to be missing from.
    let wanted = match days.first() {
        Some(first) => match (day_number(first.date.as_str().max(from.as_str())), day_number(&to)) {
            (Some(a), Some(b)) => b - a + 1,
            _ => 0,
        },
        None => 0,
    };

    // Recent pace: the last 30 complete days (today is still going).
    let pace_from = add_days(today, -30);
    let pace_days: Vec<&DaySaving> = days.iter().filter(|d| d.date >= pace_from && d.date.as_str() < today).collect();
    let avg = |f: &dyn Fn(&DaySaving) -> f64| if pace_days.is_empty() { 0.0 } else { pace_days.iter().map(|d| f(d)).sum::<f64>() / pace_days.len() as f64 };
    let (kwh_per_day, saved_per_day) = (avg(&|d| d.kwh), avg(&|d| d.value));

    let mut counted = Vec::new();
    let mut not_counted = Vec::new();
    for d in devices {
        let cfg = read_config(d.metadata.as_ref());
        match &cfg {
            Some(c) if c.enabled && c.price > 0.0 && !c.purchase_date.is_empty() => {
                counted.push(Item::new(&d.id, &d.name, &d.kind, c.price, &c.purchase_date, c.order));
            }
            _ => not_counted.push(json!({
                "deviceId": d.id, "name": d.name, "type": d.kind,
                "price": num(cfg.as_ref().map_or(0.0, |c| c.price)),
                "purchaseDate": cfg.as_ref().map_or("", |c| c.purchase_date.as_str()),
            })),
        }
    }
    let (items, totals) = allocate(counted, &days, today, saved_per_day);
    let day_pct = |d: &DaySaving| yield_pct(d.value, invested_by(&items, &d.date));
    let day_json = |d: &DaySaving| json!({"date": d.date, "kwh": num(d.kwh), "value": num(d.value), "pct": num(day_pct(d))});
    let invested = invested_by(&items, today);
    let pace_pct = yield_pct(saved_per_day, invested);

    json!({
        "currency": currency,
        "pricePerKwh": num(price),
        "source": {
            "deviceId": source,
            "firstDay": days.first().map(|d| d.date.clone()),
            "lastDay": days.last().map(|d| d.date.clone()),
            "days": days.len(),
        },
        "items": items.iter().map(Item::to_json).collect::<Vec<_>>(),
        "notCounted": not_counted,
        "totals": {
            "investment": num(totals.investment),
            "saved": num(totals.saved),
            "paid": num(totals.paid),
            "remaining": num(totals.remaining),
            "pct": num(totals.pct),
            "countingSince": totals.counting_since,
            "paidOffDate": totals.paid_off_date,
            "forecastDate": totals.forecast_date,
        },
        "fullHistory": {
            "kwh": num(days.iter().map(|d| d.kwh).sum()),
            "saved": num(days.iter().map(|d| d.value).sum()),
        },
        "range": {
            "from": from,
            "to": to,
            "kwh": num(in_range.iter().map(|d| d.kwh).sum()),
            "saved": num(in_range.iter().map(|d| d.value).sum()),
            "yieldPct": num(in_range.iter().map(|d| day_pct(d)).sum()),
            "missingDays": (wanted - in_range.len() as i64).max(0),
            "perDay": in_range.iter().map(|d| day_json(d)).collect::<Vec<_>>(),
        },
        "pace30": {"kwhPerDay": num(kwh_per_day), "savedPerDay": num(saved_per_day)},
        "yield": {
            "invested": num(invested),
            "dayPct": num(pace_pct),
            "monthPct": num(pace_pct * 30.0),
            "yearPct": num(pace_pct * 365.0),
        },
    })
}

// ── Handlers ────────────────────────────────────────────────────────────────

#[derive(Deserialize, Default)]
struct RangeQuery {
    from: Option<String>,
    to: Option<String>,
}

async fn payback(Extension(app): Ext, Query(q): Query<RangeQuery>) -> Response {
    let settings = app.store.settings().unwrap_or_default();
    let price = settings.get("electricity_price").and_then(|v| v.parse::<f64>().ok()).filter(|p| p.is_finite()).unwrap_or(0.0);
    let currency = settings.get("currency").cloned().unwrap_or_else(|| "R$".into());
    let tz = app.timezone();
    let today = date_in_tz(&tz, now_ms());
    let devices = match app.store.devices() {
        Ok(d) => d,
        Err(e) => {
            tracing::error!("payback: reading devices failed: {e:#}");
            return error(500, "Internal server error");
        }
    };
    let source = source_plant(&devices);
    let days = match &source {
        Some((_, plant)) => consumption_by_day(&app.store, &app.ext.get::<DayKwh>(), plant, &today, &tz),
        None => Vec::new(),
    };
    Json(payback_body(&devices, source.as_ref().map(|(id, _)| id.as_str()), &days, price, &currency, &today, q.from.as_deref(), q.to.as_deref()))
        .into_response()
}

async fn set_payback(Extension(app): Ext, Path(id): Path<String>, body: Option<Json<Value>>) -> Response {
    match save_config(&app.store, &id, &body.map(|b| b.0).unwrap_or(Value::Null)) {
        Ok(saved) => {
            // Other open tabs re-read the devices (the row badge, the form).
            app.devices_changed();
            Json(saved).into_response()
        }
        Err((status, msg)) => error(status, &msg),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn day(date: &str, value: f64) -> DaySaving {
        DaySaving { date: date.into(), kwh: value, value }
    }

    fn items() -> Vec<Item> {
        vec![
            Item::new("bat", "Batteries", "lifepo4_battery", 100.0, "2026-01-05", 2.0),
            Item::new("inv", "Inverter", "felicity_inverter", 50.0, "2026-01-02", 1.0),
        ]
    }

    #[test]
    fn pays_the_devices_one_by_one_in_their_order_from_the_first_purchase_on() {
        let days = [day("2026-01-01", 999.0), day("2026-01-02", 30.0), day("2026-01-03", 30.0), day("2026-01-04", 30.0)];
        let (out, totals) = allocate(items(), &days, "2026-01-05", 10.0);
        assert_eq!(out.iter().map(|i| i.device_id.as_str()).collect::<Vec<_>>(), ["inv", "bat"]);
        // 2026-01-01 is before any purchase: not counted. The overflow of the day that pays #1 goes to #2.
        assert_eq!((out[0].paid, out[0].remaining, out[0].pct), (50.0, 0.0, 100.0));
        assert_eq!((out[0].paid_off_date.as_deref(), out[0].forecast_date.as_deref()), (Some("2026-01-03"), None));
        assert_eq!((out[1].paid, out[1].remaining, out[1].pct), (40.0, 60.0, 40.0));
        assert_eq!((out[1].paid_off_date.as_deref(), out[1].forecast_date.as_deref()), (None, Some("2026-01-11")));
        assert_eq!((totals.investment, totals.saved, totals.paid, totals.remaining, totals.pct), (150.0, 90.0, 90.0, 60.0, 60.0));
        assert_eq!(totals.counting_since.as_deref(), Some("2026-01-02"));
        assert_eq!((totals.paid_off_date.as_deref(), totals.forecast_date.as_deref()), (None, Some("2026-01-11")));
    }

    #[test]
    fn forecast_waits_in_line_and_needs_a_pace_and_everything_paid_has_a_date() {
        let (none, _) = allocate(items(), &[], "2026-01-05", 10.0);
        assert_eq!(none.iter().map(|i| i.forecast_date.as_deref()).collect::<Vec<_>>(), [Some("2026-01-10"), Some("2026-01-20")]);
        assert_eq!(allocate(items(), &[], "2026-01-05", 0.0).1.forecast_date, None);
        let (_, done) = allocate(items(), &[day("2026-01-02", 200.0)], "2026-01-05", 10.0);
        assert_eq!((done.pct, done.saved, done.paid), (100.0, 200.0, 150.0));
        assert_eq!((done.paid_off_date.as_deref(), done.forecast_date.as_deref()), (Some("2026-01-02"), None));
        // Nothing counted: nothing invested, nothing paid, no dates.
        let (_, empty) = allocate(Vec::new(), &[day("2026-01-02", 5.0)], "2026-01-05", 10.0);
        assert_eq!((empty.investment, empty.saved, empty.pct, empty.paid_off_date, empty.forecast_date), (0.0, 0.0, 0.0, None, None));
    }

    #[test]
    fn validates_what_a_device_stores() {
        let ok = validate(&json!({"enabled": true, "price": 8000, "purchaseDate": "2026-01-02", "order": 1})).unwrap();
        assert_eq!(ok.to_json(), json!({"enabled": true, "price": 8000, "purchaseDate": "2026-01-02", "order": 1}));
        assert_eq!(validate(&json!({"enabled": true, "price": 0, "purchaseDate": "2026-01-02"})).unwrap_err(), "a counted device needs a price");
        assert_eq!(validate(&json!({"enabled": true, "price": 10})).unwrap_err(), "a counted device needs a purchase date");
        assert_eq!(validate(&json!({"enabled": false, "price": 10, "purchaseDate": "02/01/2026"})).unwrap_err(), "purchaseDate must be YYYY-MM-DD");
        assert_eq!(validate(&json!({"price": -1})).unwrap_err(), "price must be a number ≥ 0");
        assert_eq!(validate(&json!({"price": "abc"})).unwrap_err(), "price must be a number ≥ 0");
        assert!(validate(&json!({"enabled": false})).is_ok());
        assert!(validate(&Value::Null).is_ok());
        // Prices typed as text and a note are kept; the note is trimmed.
        let noted = validate(&json!({"price": "12.5", "note": "  2 of the 5 packs  "})).unwrap();
        assert_eq!(noted.to_json(), json!({"enabled": false, "price": 12.5, "purchaseDate": "", "order": 0, "note": "2 of the 5 packs"}));
    }

    #[test]
    fn reads_stored_configs_tolerantly() {
        assert_eq!(read_config(None), None);
        assert_eq!(read_config(Some(&json!({"floorPlan": {"x": 1}}))), None);
        let c = read_config(Some(&json!({"payback": {"enabled": true, "price": "350", "purchaseDate": "10/05/2026", "order": "x"}}))).unwrap();
        assert_eq!((c.enabled, c.price, c.purchase_date.as_str(), c.order), (true, 350.0, "", 0.0));
    }

    fn device(id: &str, name: &str, kind: &str, conn: Value, metadata: Value) -> Device {
        serde_json::from_value(json!({"id": id, "name": name, "type": kind, "connectionInfo": conn, "enabled": true, "metadata": metadata})).unwrap()
    }

    /// A cached Felicity day with the house using `w` watts all day: 24 × w / 1000 kWh.
    fn chart_day(w: u32) -> String {
        json!({"pvOutputKwh": "0", "storageMateDTOS": [{"field": "backupLoad", "name": "Load", "unit": "W", "data": vec![w.to_string(); 288]}]}).to_string()
    }

    fn cache(store: &Store, plant: &str, date: &str, data: &str) {
        store.with_conn(|c| {
            c.execute("INSERT INTO felicity_chart_cache (plant_id, date, data, pv_output_kwh, fetched_at) VALUES (?1, ?2, ?3, 0, 0)", [plant, date, data]).unwrap();
        });
    }

    const TODAY: &str = "2026-03-10";

    /// A Felicity inverter bought 40 days ago for 100, a plug not counted; 40 days at 1 kW (24 kWh), today at 500 W.
    fn home() -> (Store, Vec<Device>) {
        let store = Store::open_in_memory().unwrap();
        let inv = device(
            "inv",
            "Felicity",
            "felicity_inverter",
            json!({"type": "fsolar_cloud", "cloudStationId": "plant-1"}),
            json!({"floorPlan": {"x": 1}, "payback": {"enabled": true, "price": 100, "purchaseDate": add_days(TODAY, -40), "order": 1}}),
        );
        let plug = device("plug", "Plug", "tuya_plug", json!({"type": "tuya_cloud"}), json!({}));
        for d in [&inv, &plug] {
            store.upsert_device(d).unwrap();
        }
        for i in 1..=40 {
            cache(&store, "plant-1", &add_days(TODAY, -i), &chart_day(1000));
        }
        cache(&store, "plant-1", TODAY, &chart_day(500));
        cache(&store, "plant-1", &add_days(TODAY, 1), &chart_day(9000)); // never counted: after today
        cache(&store, "other-plant", &add_days(TODAY, -1), &chart_day(9000));
        let devices = store.devices().unwrap();
        (store, devices)
    }

    fn body_of(store: &Store, devices: &[Device], from: Option<&str>, to: Option<&str>) -> Value {
        let (source, plant) = source_plant(devices).unwrap();
        let days = consumption_by_day(store, &DayKwh::default(), &plant, TODAY, "America/Sao_Paulo");
        payback_body(devices, Some(&source), &days, 0.5, "R$", TODAY, from, to)
    }

    fn close(v: &Value, want: f64) -> bool {
        (v.as_f64().unwrap() - want).abs() < 1e-6
    }

    #[test]
    fn full_history_and_the_range_are_house_kwh_times_the_price() {
        let (store, devices) = home();
        let from = add_days(TODAY, -6);
        let r = body_of(&store, &devices, Some(&from), Some(TODAY));
        assert_eq!(r["pricePerKwh"], 0.5);
        assert_eq!(r["currency"], "R$");
        assert_eq!(r["source"], json!({"deviceId": "inv", "firstDay": add_days(TODAY, -40), "lastDay": TODAY, "days": 41}));
        assert!(close(&r["fullHistory"]["kwh"], 40.0 * 24.0 + 12.0));
        assert!(close(&r["fullHistory"]["saved"], (40.0 * 24.0 + 12.0) * 0.5));
        assert_eq!((&r["range"]["from"], &r["range"]["to"], &r["range"]["missingDays"]), (&json!(from), &json!(TODAY), &json!(0)));
        assert!(close(&r["range"]["kwh"], 6.0 * 24.0 + 12.0));
        assert_eq!(r["range"]["perDay"].as_array().unwrap().len(), 7);
        // R$ 12 saved on a R$ 100 investment: 12% that day.
        assert_eq!(r["range"]["perDay"][0], json!({"date": from, "kwh": 24, "value": 12, "pct": 12}));
        assert!(close(&r["pace30"]["kwhPerDay"], 24.0));
        // 12 R$/day: 100 R$ paid on the 9th counted day; the plug is not counted.
        assert_eq!(r["items"].as_array().unwrap().len(), 1);
        let it = &r["items"][0];
        assert_eq!((&it["deviceId"], &it["paid"], &it["remaining"], &it["pct"]), (&json!("inv"), &json!(100), &json!(0), &json!(100)));
        assert_eq!((&it["paidOffDate"], &it["forecastDate"]), (&json!(add_days(TODAY, -32)), &Value::Null));
        assert_eq!(r["notCounted"], json!([{"deviceId": "plug", "name": "Plug", "type": "tuya_plug", "price": 0, "purchaseDate": ""}]));
        assert_eq!(r["totals"]["countingSince"], json!(add_days(TODAY, -40)));
    }

    #[test]
    fn defaults_to_the_last_30_days_and_reports_days_the_cache_lacks() {
        let (store, devices) = home();
        let r = body_of(&store, &devices, None, None);
        assert_eq!(r["range"]["from"], json!(add_days(TODAY, -29)));
        assert_eq!(r["range"]["perDay"].as_array().unwrap().len(), 30);
        // A window that starts before the history ("All" asks from 2000): those days are outside it, not missing.
        for early in [add_days(TODAY, -49), "2000-01-01".to_string()] {
            let r = body_of(&store, &devices, Some(&early), None);
            assert_eq!((&r["range"]["from"], r["range"]["perDay"].as_array().unwrap().len(), &r["range"]["missingDays"]), (&json!(early), 41, &json!(0)));
        }
        // A window that ends before the history starts has nothing missing either.
        let r = body_of(&store, &devices, Some(&add_days(TODAY, -60)), Some(&add_days(TODAY, -50)));
        assert_eq!((r["range"]["perDay"].as_array().unwrap().len(), &r["range"]["missingDays"]), (0, &json!(0)));
        // `to` after today and a `from` after `to` fall back; a broken chart counts as 0 kWh.
        let r = body_of(&store, &devices, Some("2026-04-01"), Some("2026-05-01"));
        assert_eq!((&r["range"]["from"], &r["range"]["to"]), (&json!(add_days(TODAY, -29)), &json!(TODAY)));
        cache(&store, "plant-1", &add_days(TODAY, -41), "not json");
        assert_eq!(body_of(&store, &devices, None, None)["source"]["days"], 42);
        assert!(close(&body_of(&store, &devices, None, None)["fullHistory"]["kwh"], 40.0 * 24.0 + 12.0));
    }

    #[test]
    fn without_a_felicity_plant_there_are_devices_but_no_savings() {
        let devices = vec![device("plug", "Plug", "tuya_plug", json!({"type": "tuya_cloud"}), json!({"payback": {"enabled": true, "price": 80, "purchaseDate": "2026-02-01", "order": 1}}))];
        assert_eq!(source_plant(&devices), None);
        let r = payback_body(&devices, None, &[], 0.5, "R$", TODAY, None, None);
        assert_eq!(r["source"], json!({"deviceId": null, "firstDay": null, "lastDay": null, "days": 0}));
        assert_eq!((&r["totals"]["investment"], &r["totals"]["saved"], &r["totals"]["forecastDate"]), (&json!(80), &json!(0), &Value::Null));
        // No history at all: nothing to be missing from.
        assert_eq!(r["range"]["missingDays"], 0);
    }

    #[test]
    fn yield_is_the_saving_over_what_was_invested_by_that_day() {
        let items = vec![Item::new("a", "A", "x", 1000.0, "2026-01-10", 1.0), Item::new("b", "B", "x", 3000.0, "2026-03-01", 2.0), Item::new("c", "C", "x", 500.0, "", 3.0)];
        assert_eq!((invested_by(&items, "2026-01-09"), invested_by(&items, "2026-01-10"), invested_by(&items, "2026-02-28"), invested_by(&items, "2026-03-01")), (0.0, 1000.0, 1000.0, 4000.0));
        assert_eq!((yield_pct(10.0, 1000.0), yield_pct(10.0, 0.0)), (1.0, 0.0));
    }

    #[test]
    fn the_response_carries_the_yield_per_day_month_and_year_and_of_each_day() {
        // 21 days at 24 kWh x R$ 0.50 = R$ 12 a day. A R$ 1,200 device from the start, a R$ 1,200 one bought 5 days ago.
        let days: Vec<(String, f64)> = (0..=20).rev().map(|i| (add_days(TODAY, -i), 24.0)).collect();
        let devices = vec![
            device("a", "A", "tuya_plug", json!({}), json!({"payback": {"enabled": true, "price": 1200, "purchaseDate": add_days(TODAY, -30), "order": 1}})),
            device("b", "B", "tuya_plug", json!({}), json!({"payback": {"enabled": true, "price": 1200, "purchaseDate": add_days(TODAY, -5), "order": 2}})),
        ];
        let from = add_days(TODAY, -9);
        let r = payback_body(&devices, None, &days, 0.5, "R$", TODAY, Some(&from), None);
        // The pace is over what is invested today: 12 / 2400 = 0.5% a day.
        assert_eq!(r["yield"]["invested"], json!(2400));
        assert!(close(&r["yield"]["dayPct"], 0.5) && close(&r["yield"]["monthPct"], 15.0) && close(&r["yield"]["yearPct"], 182.5));
        // Each day against what was invested by then: 1% while only A was bought, 0.5% since B.
        let per_day = r["range"]["perDay"].as_array().unwrap();
        assert_eq!(per_day.len(), 10);
        assert!(close(&per_day[0]["pct"], 1.0) && close(&per_day[3]["pct"], 1.0) && close(&per_day[4]["pct"], 0.5) && close(&per_day[9]["pct"], 0.5));
        assert!(close(&r["range"]["yieldPct"], 4.0 * 1.0 + 6.0 * 0.5));
        // Nothing counted: no yield, and no division by zero.
        let r = payback_body(&[], None, &days, 0.5, "R$", TODAY, None, None);
        assert_eq!((&r["yield"], &r["range"]["yieldPct"], &r["range"]["perDay"][0]["pct"]), (&json!({"invested": 0, "dayPct": 0, "monthPct": 0, "yearPct": 0}), &json!(0), &json!(0)));
    }

    #[test]
    fn missing_days_are_the_holes_inside_the_history() {
        let days: Vec<(String, f64)> = (0..=20).rev().filter(|i| ![3, 10].contains(i)).map(|i| (add_days(TODAY, -i), 24.0)).collect();
        let missing = |from: &str, to: Option<&str>| payback_body(&[], None, &days, 0.5, "R$", TODAY, Some(from), to)["range"]["missingDays"].clone();
        assert_eq!(missing("2000-01-01", None), json!(2));
        assert_eq!(missing(&add_days(TODAY, -6), None), json!(1));
        assert_eq!(missing(&add_days(TODAY, -2), None), json!(0));
        assert_eq!(missing(&add_days(TODAY, -12), Some(&add_days(TODAY, -9))), json!(1));
    }

    #[test]
    fn patch_sets_only_the_payback_key_and_refuses_a_counted_device_without_a_price() {
        let (store, _) = home();
        let saved = save_config(&store, "plug", &json!({"enabled": true, "price": 80, "purchaseDate": "2026-02-01", "order": 2})).unwrap();
        assert_eq!(saved, json!({"deviceId": "plug", "payback": {"enabled": true, "price": 80, "purchaseDate": "2026-02-01", "order": 2}}));
        assert_eq!(store.device("plug").unwrap().unwrap().metadata, Some(json!({"payback": {"enabled": true, "price": 80, "purchaseDate": "2026-02-01", "order": 2}})));
        save_config(&store, "inv", &json!({"enabled": true, "price": 100, "purchaseDate": "2026-01-29", "order": 3})).unwrap();
        let inv = store.device("inv").unwrap().unwrap().metadata.unwrap();
        assert_eq!((&inv["floorPlan"], &inv["payback"]["order"]), (&json!({"x": 1}), &json!(3)));
        assert_eq!(save_config(&store, "plug", &json!({"enabled": true, "price": 0, "purchaseDate": "2026-02-01"})), Err((400, "a counted device needs a price".to_string())));
        assert_eq!(save_config(&store, "nope", &json!({})), Err((404, "Device not found".to_string())));
    }
}

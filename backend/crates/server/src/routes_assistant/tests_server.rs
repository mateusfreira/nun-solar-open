//! Port of api-server's assistant tests (tools, pipeline with a fake Ollama /
//! Claude / whisper server, HTTP routes, WebSocket session, STT, solar/forecast).

use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use axum::body::{Body, Bytes};
use axum::response::Response;
use axum::routing::post;
use axum::{Extension, Router};
use nunsolar_core::{now_ms, Device, EventLog, Reading, ReadingBatch, Rule};
use nunsolar_live::Publisher;
use nunsolar_store::Store;
use serde_json::{json, Map, Value};
use tokio::sync::mpsc;

use super::intents::obj;
use super::pipeline::{model_prompt, run_assistant, Llm, Outcome, PipelineDeps, Provider, Request};
use super::support::{build_system_prompt, prompt_tokens, Abort, ConfirmStore, Slots};
use super::tests_core::fixture_devices;
use super::text::Lang;
use super::tools::{execute_tool, ToolDeps, ToolOpts};
use crate::app::App;
use crate::config::Config;

const TZ: &str = "America/Sao_Paulo";

fn new_app() -> Arc<App> {
    let mut cfg = Config::default();
    cfg.nundb.url = "ws://127.0.0.1:9".into();
    cfg.server.rule_eval_interval_ms = 3_600_000;
    let live = Publisher::start(cfg.nundb.clone());
    App::start(cfg, Store::open_in_memory().unwrap(), live, None)
}

fn put(app: &App, device: &str, ts: i64, metric: &str, value: f64, unit: Option<&str>) {
    app.store.insert_batch(&ReadingBatch { device_id: device.into(), timestamp: ts, readings: vec![Reading::new(metric, value, unit)] }).unwrap();
}

fn local_str(t: i64) -> String {
    use chrono::TimeZone;
    let z: chrono_tz::Tz = TZ.parse().unwrap();
    z.timestamp_millis_opt(t).unwrap().format("%Y-%m-%d %H:%M:%S").to_string()
}

/// Mirrors the local seed: one of each device kind, a 19.2 kWh bank (10 % cut-off),
/// SOC 77 %, house 940 W, solar 1820 W, charging 820 W.
fn seeded() -> Arc<App> {
    let app = new_app();
    for d in fixture_devices() {
        app.store.upsert_device(&d).unwrap();
    }
    app.store
        .upsert_device(&Device {
            id: "bank-main".into(),
            name: "Banco Principal".into(),
            kind: "lifepo4_battery".into(),
            connection_info: json!({}),
            enabled: true,
            last_seen: None,
            metadata: Some(json!({"role": "battery", "linkedInverterId": "felicity-1", "storage": {"capacityWh": 19200, "cutoffPct": 10}})),
        })
        .unwrap();
    let now = now_ms();
    let h = 3_600_000;
    for i in (1..=46).rev() {
        let t = now - i * h / 2;
        put(&app, "felicity-1", t, "battery_soc", 60.0 + (46 - i) as f64 * 0.3, Some("%"));
        put(&app, "felicity-1", t, "inverter_stage_temperature", 40.0 + (i % 7) as f64 * 2.0, Some("°C"));
        put(&app, "felicity-1", t, "pv_power", if i % 3 == 0 { 0.0 } else { 1500.0 }, Some("W"));
    }
    let t = now - 60_000;
    for (m, v, u) in [
        ("battery_soc", 77.0, "%"),
        ("battery_power", 820.0, "W"),
        ("pv_power", 1820.0, "W"),
        ("ac_output_power", 940.0, "W"),
        ("inverter_stage_temperature", 61.0, "°C"),
        ("inverter_stage_temperature_1", 61.0, "°C"),
        ("inverter_stage_temperature_2", 57.0, "°C"),
    ] {
        put(&app, "felicity-1", t, m, v, Some(u));
    }
    put(&app, "plug-bomba", t, "power_consumption", 380.0, Some("W"));
    put(&app, "plug-bomba", t, "switch_state", 1.0, None);
    put(&app, "plug-aclab", t, "switch_state", 0.0, None);
    put(&app, "plug-aclab", t, "power_consumption", 0.0, Some("W"));
    put(&app, "ac-quarto", t, "ac_set_temp", 23.0, None);
    put(&app, "ac-quarto", t, "ac_power", 0.0, None);
    put(&app, "ac-quarto", t, "ac_room_temp", 26.0, None);
    put(&app, "car-song", t, "car_soc", 64.0, Some("%"));
    put(&app, "car-song", t, "car_range", 210.0, Some("km"));
    put(&app, "cam-galinheiro", now - 120_000, "egg_count", 5.0, None);
    put(&app, "cam-galinheiro", now - 60_000, "egg_count", 6.0, None);
    for k in 1..=2 {
        app.store.insert_event(&EventLog::new("camera_event", format!("Motion at Câmera Portão #{k}"), now - k * h)).unwrap();
    }
    let rule = |id: &str, name: &str, cond: Value, actions: Value| Rule {
        id: id.into(),
        name: name.into(),
        description: None,
        condition: cond,
        actions,
        enabled: true,
        cooldown_ms: 300_000,
        last_triggered: None,
        on_failure: None,
        on_failure_policy: None,
        retry_after_ms: None,
    };
    let tg = json!([{"type": "telegram_message", "payload": {"message": "hi"}}]);
    app.store.upsert_rule(&rule("rule-low-battery", "Bateria baixa", json!({"deviceId": "felicity-1", "metricName": "battery_soc", "operator": "<", "value": 30}), tg.clone())).unwrap();
    app.store.upsert_rule(&rule("rule-eggs", "Contagem de ovos", json!({"deviceId": "cam-galinheiro", "metricName": "egg_count", "operator": ">", "value": 1000}), tg)).unwrap();
    app.store
        .upsert_rule(&rule(
            "rule-aclab-night",
            "Desliga ar do lab à noite",
            json!({"deviceId": "felicity-1", "metricName": "battery_soc", "operator": ">", "value": 1000}),
            json!([{"type": "tuya_set_state", "targetDeviceId": "plug-aclab", "payload": {"code": "switch_1", "value": false}}]),
        ))
        .unwrap();
    // Forecast.Solar: a 3.2 kW peak five hours from now.
    let mut watts = Map::new();
    for k in 1..=20 {
        let at = now + k * h;
        watts.insert(local_str(at - at % h), json!(if k == 5 { 3200 } else { 600 }));
    }
    let data = json!({"watts": watts}).to_string();
    app.store.with_conn(|c| c.execute("INSERT INTO forecast_cache (type, date, data, fetched_at) VALUES ('solar', '2099-01-01', ?, 0)", [data])).unwrap();
    app
}

fn deps(app: &Arc<App>, dry_run: bool) -> ToolDeps {
    ToolDeps { app: app.clone(), tz: TZ.into(), dry_run, confirm: Arc::new(ConfirmStore::default()), now: None }
}

async fn tool(d: &ToolDeps, name: &str, args: Value) -> Value {
    execute_tool(d, name, &obj(args), &ToolOpts::default()).await
}

async fn tool_with(d: &ToolDeps, name: &str, args: Value, opts: ToolOpts) -> Value {
    execute_tool(d, name, &obj(args), &opts).await
}

fn user(u: &str) -> ToolOpts {
    ToolOpts { user: Some(u.into()), ..Default::default() }
}

fn with_token(user: Option<&str>, token: &Value) -> ToolOpts {
    ToolOpts { user: user.map(str::to_string), confirm_token: token.as_str().map(str::to_string), ..Default::default() }
}

fn has(got: &Value, want: &Value) -> bool {
    match (got, want) {
        (Value::Object(g), Value::Object(w)) => w.iter().all(|(k, v)| g.get(k).map_or(false, |gv| has(gv, v))),
        (Value::Array(g), Value::Array(w)) => g.len() == w.len() && g.iter().zip(w).all(|(a, b)| has(a, b)),
        (Value::Number(a), Value::Number(b)) => a.as_f64() == b.as_f64(),
        _ => got == want,
    }
}

macro_rules! assert_has {
    ($got:expr, $want:expr) => {{
        let g = &$got;
        let w = $want;
        assert!(has(g, &w), "expected {} to contain {}", g, w);
    }};
}

fn assistant_events(app: &App) -> Vec<EventLog> {
    app.store.recent_events(50).unwrap().into_iter().filter(|e| e.metadata.as_ref().and_then(|m| m.get("source")) == Some(&json!("assistant"))).collect()
}

/* ── device_command ──────────────────────────────────────────────────── */

#[tokio::test]
async fn device_command_audits_and_dry_runs() {
    let app = seeded();
    let r = tool_with(&deps(&app, true), "device_command", json!({"device": "ar do lab", "action": "on"}), user("u1")).await;
    assert_has!(r, json!({"ok": true, "dryRun": true, "device": {"id": "plug-aclab", "name": "Ac lab"}, "action": "on", "commands": [{"code": "switch_1", "value": true}]}));
    let ev = &assistant_events(&app)[0];
    assert_eq!(ev.kind, "action_executed");
    assert_eq!(ev.message, "Assistant command: Ac lab (dry run)");
    assert_has!(ev.metadata.clone().unwrap(), json!({"source": "assistant", "deviceId": "plug-aclab", "userId": "u1"}));
    // Without dry run the command reaches the connector layer (none installed here) and fails cleanly.
    let r = tool(&deps(&app, false), "device_command", json!({"device": "plug-bomba", "action": "off"})).await;
    assert_eq!(r["ok"], json!(false));
    assert!(r["error"].as_str().unwrap().contains("does not support commands"));
    assert!(assistant_events(&app).iter().any(|e| e.kind == "action_failed" && e.message.starts_with("Assistant command failed: Bomba do Lago")));
}

#[tokio::test]
async fn ac_temperature_range_and_steps() {
    let app = seeded();
    let d = deps(&app, true);
    assert_has!(tool(&d, "device_command", json!({"device": "Ar Quarto", "action": "set_temp", "value": 22})).await, json!({"ok": true, "value": 22, "commands": [{"code": "temp", "value": 22}]}));
    let bad = tool(&d, "device_command", json!({"device": "Ar Quarto", "action": "set_temp", "value": 40})).await;
    assert_eq!(bad["ok"], json!(false));
    assert!(bad["error"].as_str().unwrap().contains("16-31"));
    let up = tool(&d, "device_command", json!({"device": "ac-quarto", "action": "temp_up"})).await;
    assert_has!(up["commands"], json!([{"code": "temp", "value": 24}]));
}

#[tokio::test]
async fn ambiguous_names_return_candidates() {
    let app = seeded();
    let r = tool(&deps(&app, true), "device_command", json!({"device": "ar", "action": "on"})).await;
    assert_eq!(r["ok"], json!(false));
    let mut ids: Vec<&str> = r["candidates"].as_array().unwrap().iter().map(|c| c["id"].as_str().unwrap()).collect();
    ids.sort();
    assert_eq!(ids, ["ac-quarto", "plug-aclab"]);
}

#[tokio::test]
async fn car_unlock_needs_a_confirmation_bound_to_user_and_args() {
    let app = seeded();
    let d = deps(&app, true);
    let ask = tool_with(&d, "device_command", json!({"device": "carro", "action": "unlock"}), user("u1")).await;
    assert_has!(ask, json!({"needsConfirm": true, "tool": "device_command", "args": {"device": "car-song", "action": "unlock"}, "summary": "unlock Song Plus"}));
    let stolen = tool_with(&d, "device_command", json!({}), with_token(Some("u2"), &ask["confirmToken"])).await;
    assert!(stolen["error"].as_str().unwrap().contains("expired or invalid"));
    let ask2 = tool_with(&d, "device_command", json!({"device": "carro", "action": "unlock"}), user("u1")).await;
    let done = tool_with(&d, "device_command", json!({"device": "plug-aclab", "action": "on"}), with_token(Some("u1"), &ask2["confirmToken"])).await;
    assert_has!(done, json!({"ok": true, "device": {"id": "car-song"}, "action": "unlock"}));
    let again = tool_with(&d, "device_command", json!({}), with_token(Some("u1"), &ask2["confirmToken"])).await;
    assert!(again["error"].as_str().unwrap().contains("expired or invalid"));
    assert_has!(tool_with(&d, "device_command", json!({"device": "carro", "action": "lock"}), user("u1")).await, json!({"ok": true, "action": "lock"}));
}

#[tokio::test]
async fn print_stop_confirms_pause_does_not() {
    let app = seeded();
    let d = deps(&app, true);
    assert_eq!(tool(&d, "device_command", json!({"device": "impressora", "action": "stop"})).await["needsConfirm"], json!(true));
    assert_eq!(tool(&d, "device_command", json!({"device": "impressora", "action": "pause"})).await["ok"], json!(true));
}

#[tokio::test]
async fn ecoflow_ac_output_is_refused_allowed_settings_confirm() {
    let app = seeded();
    let d = deps(&app, true);
    let r = tool(&d, "device_command", json!({"device": "ecoflow", "action": "setting", "value": {"code": "acOutCfg", "value": true}})).await;
    assert_eq!(r["ok"], json!(false));
    assert!(r["error"].as_str().unwrap().contains("not allowed"));
    let ok = tool(&d, "device_command", json!({"device": "ecoflow", "action": "setting", "value": {"code": "acChgCfg", "value": 400}})).await;
    assert_eq!(ok["needsConfirm"], json!(true));
    let done = tool_with(&d, "device_command", json!({}), with_token(None, &ok["confirmToken"])).await;
    assert_eq!(done["ok"], json!(true));
}

/* ── read tools ──────────────────────────────────────────────────────── */

#[tokio::test]
async fn get_state_topics_and_devices() {
    let app = seeded();
    let d = deps(&app, true);
    let bat = tool(&d, "get_state", json!({"scope": "topic", "topic": "battery"})).await;
    assert_has!(bat["values"]["battery_soc"], json!({"value": 77, "device": "Inversor Felicity"}));
    let temp = tool(&d, "get_state", json!({"scope": "topic", "topic": "inverter_temp"})).await;
    let vals: Vec<f64> = temp["all"]["inverter_stage_temperature"].as_array().unwrap().iter().map(|x| x["value"].as_f64().unwrap()).collect();
    assert_eq!(vals, [61.0, 57.0]);
    let dev = tool(&d, "get_state", json!({"scope": "topic", "topic": "ac", "device": "plug-aclab"})).await;
    assert_has!(dev["devices"][0], json!({"name": "Ac lab", "status": "off"}));
}

#[tokio::test]
async fn get_state_events_summarises_the_window() {
    let app = seeded();
    let r = tool(&deps(&app, true), "get_state", json!({"scope": "events", "period": "24h"})).await;
    assert!(r["counts"]["camera_event"].as_i64().unwrap() >= 2);
    assert!(r["battery"]["min"].as_f64() <= r["battery"]["max"].as_f64());
    assert_eq!(r["battery"]["last"].as_f64(), Some(77.0));
}

#[tokio::test]
async fn query_history_max_and_energy() {
    let app = seeded();
    let d = deps(&app, true);
    let max = tool(&d, "query_history", json!({"topic": "inverter_temp", "stat": "max", "period": "24h"})).await;
    assert!(max["samples"].as_i64().unwrap() > 10);
    assert_eq!(max["value"], max["max"]);
    let kwh = tool(&d, "query_history", json!({"topic": "solar", "stat": "energy", "period": "24h"})).await;
    assert_eq!(kwh["unit"], json!("kWh"));
}

#[tokio::test]
async fn library_cameras_navigate_and_missing_sources() {
    let app = seeded();
    let d = deps(&app, true);
    let lib = tool(&d, "library", json!({"op": "search", "query": "o que significa erro 18", "code": "18"})).await;
    assert_eq!(lib["error"], json!("manual library not available"));
    let c = tool(&d, "cameras", json!({"op": "count", "metric": "egg_count", "period": "today"})).await;
    assert_has!(c["counts"][0], json!({"deviceId": "cam-galinheiro", "value": 6, "max": 6}));
    let s = tool(&d, "cameras", json!({"op": "snapshot", "camera": "galinheiro"})).await;
    assert_eq!(s["snapshotUrl"], json!("/api/cameras/cam-galinheiro/snapshot.jpg"));
    assert_eq!(tool(&d, "navigate", json!({"page": "cameras"})).await, json!({"page": "cameras"}));
    assert!(tool(&d, "navigate", json!({"page": "nope"})).await["error"].as_str().unwrap().contains("unknown page"));
    let fish = tool(&d, "sisteminha", json!({"op": "query", "item": "fish"})).await;
    assert_eq!(super::answers::render_answer("sisteminha", &json!({}), &fish, Lang::Pt, TZ), "Não consegui: Sisteminha is not available.");
    assert_eq!(tool(&d, "rentals", json!({"op": "status"})).await["error"], json!("rentals are not available"));
}

/* ── rules ───────────────────────────────────────────────────────────── */

#[tokio::test]
async fn rules_disable_enable_by_spoken_name_audited() {
    let app = seeded();
    let d = deps(&app, false);
    let r = tool_with(&d, "rules", json!({"op": "disable", "rule": "bateria baixa"}), user("u1")).await;
    assert_has!(r, json!({"ok": true, "rule": {"id": "rule-low-battery", "enabled": false}}));
    assert!(!app.store.rule("rule-low-battery").unwrap().unwrap().enabled);
    let ev = &assistant_events(&app)[0];
    assert_eq!(ev.message, "Assistant disabled rule: Bateria baixa");
    assert_has!(ev.metadata.clone().unwrap(), json!({"source": "assistant", "userId": "u1"}));
    tool(&d, "rules", json!({"op": "enable", "rule": "bateria baixa"})).await;
    assert!(app.store.rule("rule-low-battery").unwrap().unwrap().enabled);
}

#[tokio::test]
async fn rule_trigger_and_delete_need_confirmation() {
    let app = seeded();
    let d = deps(&app, true);
    let trig = tool(&d, "rules", json!({"op": "trigger", "rule": "ovos"})).await;
    assert_has!(trig, json!({"needsConfirm": true, "summary": "run automation \"Contagem de ovos\" now"}));
    let del = tool(&d, "rules", json!({"op": "delete", "rule": "Desliga ar do lab à noite"})).await;
    assert_eq!(del["needsConfirm"], json!(true));
    assert!(app.store.rule("rule-aclab-night").unwrap().is_some());
    let done = tool_with(&d, "rules", json!({}), with_token(None, &trig["confirmToken"])).await;
    assert_has!(done, json!({"ok": true, "dryRun": true, "results": [{"type": "telegram_message", "ok": true}]}));
    let explain = tool(&d, "rules", json!({"op": "explain", "rule": "bateria baixa"})).await;
    assert_eq!(explain["rule"]["summary"], json!("when Inversor Felicity Battery SOC (%) < 30 → send a Telegram message"));
}

/* ── energy tools ────────────────────────────────────────────────────── */

#[tokio::test]
async fn battery_runtime_and_energy_advice() {
    let app = seeded();
    let d = deps(&app, true);
    let r = tool(&d, "battery_runtime", json!({})).await;
    assert_has!(r, json!({"socPct": 77, "capacityWh": 19200, "cutoffPct": 10, "usableWh": 12864, "houseW": 940, "surplusW": 880}));
    assert!((r["runtimeH"].as_f64().unwrap() - 12864.0 / 940.0).abs() < 0.01);

    let ac = tool(&d, "battery_runtime", json!({"device": "ar do quarto"})).await;
    assert_has!(ac["load"], json!({"name": "Ar Quarto", "watts": 900, "source": "typical", "deviceId": "ac-quarto"}));
    assert!((ac["runtimeWithLoadH"].as_f64().unwrap() - 12864.0 / 1840.0).abs() < 0.01);

    let pump = tool(&d, "battery_runtime", json!({"device": "bomba do lago"})).await;
    assert_has!(pump["load"], json!({"watts": 380, "source": "device", "alreadyOn": true}));
    assert!((pump["runtimeWithLoadH"].as_f64().unwrap() - pump["runtimeH"].as_f64().unwrap()).abs() < 1e-9);

    let bank = tool(&d, "battery_runtime", json!({"device": "Banco Principal"})).await;
    assert!(bank.get("error").is_none() && bank.get("load").is_none(), "{bank}");

    assert_has!(tool(&d, "battery_runtime", json!({"appliance": "washing_machine"})).await["load"], json!({"watts": 500, "source": "typical"}));

    let wash = tool(&d, "energy_advice", json!({"appliance": "washing_machine"})).await;
    assert_has!(wash, json!({"verdict": "good_solar", "load": {"watts": 500}, "solarCover": 1}));
    let dryer = tool(&d, "energy_advice", json!({"appliance": "dryer"})).await;
    assert_eq!(dryer["verdict"], json!("wait"));
    assert_eq!(dryer["bestSolar"]["source"], json!("forecast"));
    assert!(dryer["bestSolar"]["watts"].as_f64().unwrap() > 2500.0);
    assert_eq!(tool(&d, "energy_advice", json!({"device": "plug-bomba"})).await["verdict"], json!("already_on"));

    app.store.delete_device("bank-main").unwrap();
    assert!(tool(&d, "battery_runtime", json!({})).await["error"].as_str().unwrap().contains("capacity not configured"));
}

/* ── pipeline ────────────────────────────────────────────────────────── */

type Script = Arc<dyn Fn(usize, &Value) -> Option<String> + Send + Sync>;

/// A fake Ollama: records request bodies, answers each call with NDJSON from `script` (None = never answers).
async fn fake_ollama(script: Script) -> (String, Arc<Mutex<Vec<Value>>>) {
    let bodies: Arc<Mutex<Vec<Value>>> = Arc::default();
    let calls = Arc::new(AtomicUsize::new(0));
    let b2 = bodies.clone();
    let app = Router::new().route(
        "/api/chat",
        post(move |body: Bytes| {
            let bodies = b2.clone();
            let calls = calls.clone();
            let script = script.clone();
            async move {
                let v: Value = serde_json::from_slice(&body).unwrap_or(Value::Null);
                let n = calls.fetch_add(1, Ordering::SeqCst) + 1;
                bodies.lock().unwrap().push(v.clone());
                match script(n, &v) {
                    Some(s) => Response::new(Body::from(s)),
                    None => {
                        std::future::pending::<()>().await;
                        Response::new(Body::empty())
                    }
                }
            }
        }),
    );
    let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let addr = listener.local_addr().unwrap();
    tokio::spawn(async move { axum::serve(listener, app).await.unwrap() });
    (format!("http://{addr}"), bodies)
}

fn ndjson(lines: &[Value]) -> String {
    lines.iter().map(|l| l.to_string() + "\n").collect()
}

fn says(text: &str) -> String {
    ndjson(&[json!({"model": "qwen-test", "message": {"role": "assistant", "content": text}, "done": true, "done_reason": "stop"})])
}

fn pdeps(app: &Arc<App>, url: &str) -> PipelineDeps {
    PipelineDeps {
        tools: deps(app, true),
        llm: Llm {
            provider: Provider::Local,
            ollama_url: url.into(),
            ollama_model: "qwen-test".into(),
            anthropic_api_key: String::new(),
            anthropic_model: "claude-test".into(),
            anthropic_base: url.into(),
        },
        slots: Arc::new(Slots::new(2)),
        http: reqwest::Client::new(),
        ollama_timeout: Duration::from_secs(10),
        max_tool_rounds: 3,
        slot_wait: Duration::from_secs(25),
    }
}

fn ask(text: &str) -> Request {
    Request { text: text.into(), ..Default::default() }
}

async fn run_events(d: &PipelineDeps, mut req: Request) -> (Outcome, Vec<Value>) {
    let (tx, mut rx) = mpsc::unbounded_channel();
    req.events = Some(tx);
    let o = run_assistant(d, &req).await;
    drop(req);
    let mut evs = vec![];
    while let Some(e) = rx.recv().await {
        evs.push(e);
    }
    (o, evs)
}

fn types(evs: &[Value]) -> Vec<&str> {
    evs.iter().map(|e| e["type"].as_str().unwrap_or("")).collect()
}

const DOWN: &str = "http://127.0.0.1:9";

#[tokio::test]
async fn tier1_command_answers_instantly_with_events() {
    let app = seeded();
    let (o, evs) = run_events(&pdeps(&app, DOWN), ask("liga o ar do lab")).await;
    assert_eq!(o.tier, 1);
    assert_eq!(o.reply, "Liguei Ac lab (simulação, nada foi enviado).");
    assert_eq!(types(&evs), ["intent", "tool", "answer", "done"]);
    assert!(o.ms < 1000);
}

#[tokio::test]
async fn tier1_status_in_the_user_language() {
    let app = seeded();
    let d = pdeps(&app, DOWN);
    assert_eq!(run_assistant(&d, &ask("qual a bateria?")).await.reply, "Bateria em 77 %, carregando 820 W.");
    assert_eq!(run_assistant(&d, &ask("what's the battery?")).await.reply, "Battery at 77%, charging 820 W.");
    // The manual library is a separate module here: the answer says it is not available.
    assert_eq!(run_assistant(&d, &ask("o que significa erro 18")).await.reply, "A biblioteca não respondeu: manual library not available.");
    assert_eq!(run_assistant(&d, &ask("qual a bateria do carro")).await.reply, "Carro: 64 % de bateria, 210 km de autonomia.");
}

#[tokio::test]
async fn risky_tier1_command_emits_confirm_and_runs_on_confirm() {
    let app = seeded();
    let d = pdeps(&app, DOWN);
    let (o, evs) = run_events(&d, Request { text: "destranca o carro".into(), user: Some("u1".into()), ..Default::default() }).await;
    assert_eq!(o.reply, "Confirma: destrancar Song Plus?");
    let c = evs.iter().find(|e| e["type"] == "confirm").unwrap();
    assert_has!(c.clone(), json!({"tool": "device_command", "summary": "destrancar Song Plus"}));
    let token = c["confirmToken"].as_str().unwrap().to_string();
    let done = run_assistant(&d, &Request { user: Some("u1".into()), lang: Some(Lang::Pt), confirm: Some(("device_command".into(), token)), ..Default::default() }).await;
    assert_eq!(done.reply, "Destranquei Song Plus (simulação, nada foi enviado).");
}

#[tokio::test]
async fn tier3_unreachable_model_says_unavailable() {
    let app = seeded();
    let o = run_assistant(&pdeps(&app, DOWN), &ask("me conta algo interessante sobre o sistema")).await;
    assert_eq!(o.tier, 3);
    assert!(o.reply.contains("modelo local está indisponível"), "{}", o.reply);
}

#[tokio::test]
async fn tier3_busy_slots_and_ambiguous_device() {
    let app = seeded();
    let mut d = pdeps(&app, DOWN);
    d.slots = Arc::new(Slots::new(1));
    d.slot_wait = Duration::from_millis(20);
    let held = d.slots.try_acquire().unwrap();
    let busy = run_assistant(&d, &ask("what should I do to save energy this weekend")).await;
    assert!(busy.reply.contains("busy"), "{}", busy.reply);
    assert_eq!(d.slots.in_flight(), 1);
    let which = run_assistant(&d, &ask("liga o ar")).await;
    assert_eq!(which.reply, "Qual deles: Ac lab e Ar Quarto?");
    drop(held);
}

#[tokio::test]
async fn tier3_waits_in_line_then_runs() {
    let app = seeded();
    let (url, _) = fake_ollama(Arc::new(|_, _| Some(says("A bateria está em 77 %.")))).await;
    let mut d = pdeps(&app, &url);
    d.slots = Arc::new(Slots::new(1));
    d.slot_wait = Duration::from_secs(5);
    let d = Arc::new(d);
    let held = d.slots.try_acquire().unwrap();
    let (tx, mut rx) = mpsc::unbounded_channel();
    let d2 = d.clone();
    let h = tokio::spawn(async move {
        let req = Request { text: "me explica como o sistema funciona hoje".into(), lang: Some(Lang::Pt), events: Some(tx), ..Default::default() };
        run_assistant(&d2, &req).await
    });
    let mut queued = false;
    for _ in 0..50 {
        if let Ok(Some(e)) = tokio::time::timeout(Duration::from_millis(100), rx.recv()).await {
            if e["type"] == "status" && e["text"].as_str().unwrap_or("").contains("na fila") {
                queued = true;
                break;
            }
        }
    }
    assert!(queued);
    drop(held);
    let o = h.await.unwrap();
    assert_eq!((o.tier, o.reply.as_str()), (3, "A bateria está em 77 %."));
    assert_eq!(d.slots.in_flight(), 0);
}

#[tokio::test]
async fn tier3_aborting_a_waiting_question_takes_no_slot() {
    let app = seeded();
    let mut d = pdeps(&app, DOWN);
    d.slots = Arc::new(Slots::new(1));
    d.slot_wait = Duration::from_secs(5);
    let held = d.slots.try_acquire().unwrap();
    let abort = Arc::new(Abort::default());
    abort.abort();
    let o = run_assistant(&d, &Request { text: "what should I do to save energy this weekend".into(), abort, ..Default::default() }).await;
    assert!(o.reply.contains("busy"));
    drop(held);
    assert_eq!(d.slots.in_flight(), 0);
}

#[tokio::test]
async fn tier3_streams_tokens_runs_the_tool_and_answers() {
    let app = seeded();
    let (url, bodies) = fake_ollama(Arc::new(|n, _| {
        Some(if n == 1 {
            ndjson(&[json!({"model": "qwen-test", "message": {"role": "assistant", "content": "", "tool_calls": [{"function": {"name": "get_state", "arguments": {"scope": "topic", "topic": "battery"}}}]}, "done": true, "prompt_eval_count": 700})])
        } else {
            ndjson(&[
                json!({"model": "qwen-test", "message": {"role": "assistant", "content": "A bateria "}, "done": false}),
                json!({"model": "qwen-test", "message": {"role": "assistant", "content": "está em 77 %."}, "done": false}),
                json!({"model": "qwen-test", "message": {"role": "assistant", "content": ""}, "done": true, "done_reason": "stop"}),
            ])
        })
    }))
    .await;
    let (o, evs) = run_events(&pdeps(&app, &url), ask("me explica como o sistema funciona hoje")).await;
    assert_eq!((o.tier, o.reply.as_str(), o.model.as_deref()), (3, "A bateria está em 77 %.", Some("qwen-test")));
    let toks: String = evs.iter().filter(|e| e["type"] == "token").filter_map(|e| e["text"].as_str()).collect();
    assert_eq!(toks, "A bateria está em 77 %.");
    assert_has!(o.actions[0].clone(), json!({"tool": "get_state", "input": {"scope": "topic", "topic": "battery"}}));
    let b = bodies.lock().unwrap();
    assert_has!(b[0].clone(), json!({"stream": true, "think": false}));
    assert_eq!(b[0]["options"]["num_ctx"], json!(4096));
    assert!(b[0]["tools"].as_array().unwrap().iter().any(|t| t["function"]["name"] == "device_command"));
    let last = b[1]["messages"].as_array().unwrap().last().unwrap().clone();
    assert_has!(last, json!({"role": "tool", "tool_name": "get_state"}));
}

#[tokio::test]
async fn tier3_prompt_stays_small() {
    let app = seeded();
    let devices = app.store.devices().unwrap();
    let sys = build_system_prompt(&devices, "battery 77%, solar 1.8 kW, load 940 W", Some("maybe get_state {\"scope\":\"topic\",\"topic\":\"battery\"}"), true);
    assert!(prompt_tokens(&sys) < 900);
}

#[tokio::test]
async fn reply_language_is_the_language_spoken() {
    let app = seeded();
    let (url, bodies) = fake_ollama(Arc::new(|_, body| {
        let sys = body["messages"][0]["content"].as_str().unwrap_or("");
        let text = if sys.contains("Reply only in Brazilian Portuguese") { "A bateria está carregando porque o sol está forte agora." } else { "The battery is charging because the sun is strong right now." };
        Some(says(text))
    }))
    .await;
    let d = pdeps(&app, &url);
    let req = |text: &str, lang: Lang| Request { text: text.into(), lang: Some(lang), ..Default::default() };
    for text in ["Qual a bateria?", "qual a bateria", "Quanto o painel gerou hoje"] {
        let o = run_assistant(&d, &req(text, Lang::En)).await;
        assert_eq!((o.tier, o.lang), (1, Lang::Pt), "{text}");
    }
    let en = run_assistant(&d, &req("What's the battery?", Lang::Pt)).await;
    assert_eq!((en.tier, en.lang, en.reply.as_str()), (1, Lang::En, "Battery at 77%, charging 820 W."));
    let last_system = || bodies.lock().unwrap().last().unwrap()["messages"][0]["content"].as_str().unwrap().to_string();
    let pt = run_assistant(&d, &req("Por que a bateria está carregando agora?", Lang::En)).await;
    assert_eq!((pt.tier, pt.lang), (3, Lang::Pt));
    assert!(pt.reply.starts_with("A bateria está carregando"));
    assert!(last_system().contains("Reply only in Brazilian Portuguese"));
    assert_eq!(run_assistant(&d, &req("porque a bateria esta carregando agora", Lang::En)).await.lang, Lang::Pt);
    let en3 = run_assistant(&d, &req("Why is the battery charging right now?", Lang::Pt)).await;
    assert_eq!((en3.tier, en3.lang), (3, Lang::En));
    assert!(last_system().contains("Reply only in English"));
    for (text, lang) in [("Bom dia", Lang::Pt), ("Bom dia, tudo bem?", Lang::Pt), ("Sim", Lang::Pt), ("Good morning", Lang::En), ("Yes", Lang::En)] {
        let hint = if lang == Lang::Pt { Lang::En } else { Lang::Pt };
        assert_eq!(run_assistant(&d, &req(text, hint)).await.lang, lang, "{text}");
    }
    for l in [Lang::En, Lang::Pt] {
        assert_eq!(run_assistant(&d, &req("ok", l)).await.lang, l);
    }
}

#[tokio::test]
async fn model_prompt_follows_the_spoken_language() {
    let app = seeded();
    let d = deps(&app, true);
    let p = model_prompt(&d, "Por que a bateria está carregando agora?", Some(Lang::En), false, None);
    assert_eq!(p["lang"], json!("pt"));
    assert!(p["system"].as_str().unwrap().contains("Reply only in Brazilian Portuguese"));
    assert_eq!(p["prefetch"], json!({"tool": "get_state", "args": {"scope": "energy"}}));
    assert_eq!(model_prompt(&d, "Why is the battery charging right now?", Some(Lang::Pt), true, None)["lang"], json!("en"));
}

#[tokio::test]
async fn commands_chosen_by_a_model_are_confirmed_first() {
    let app = seeded();
    let (url, _) = fake_ollama(Arc::new(|_, _| {
        Some(ndjson(&[json!({"model": "q", "message": {"role": "assistant", "content": "", "tool_calls": [{"function": {"name": "device_command", "arguments": {"device": "Ac lab", "action": "on"}}}]}, "done": true})]))
    }))
    .await;
    let mut d = pdeps(&app, &url);
    d.tools.dry_run = false;
    let (o, evs) = run_events(&d, Request { text: "turn on the lav ac".into(), user: Some("u1".into()), ..Default::default() }).await;
    assert_eq!(o.reply, "Confirm: turn on Ac lab?");
    assert_has!(evs.iter().find(|e| e["type"] == "confirm").unwrap().clone(), json!({"summary": "turn on Ac lab"}));
    assert!(assistant_events(&app).is_empty(), "nothing was sent");
}

#[tokio::test]
async fn a_model_claiming_an_action_is_corrected_then_answers_honestly() {
    let app = seeded();
    let (url, bodies) = fake_ollama(Arc::new(|_, _| Some(says("Desliguei Ac lab.")))).await;
    let req = Request {
        text: "desliga ele".into(),
        history: vec![("user".into(), "liga o ar do lab".into()), ("assistant".into(), "Liguei Ac lab.".into())],
        ..Default::default()
    };
    let o = run_assistant(&pdeps(&app, &url), &req).await;
    assert_eq!(bodies.lock().unwrap().len(), 2);
    assert_eq!(o.reply, "Não executei nenhum comando. Diga o aparelho, por exemplo: \"desliga o ar do lab\".");
}

#[tokio::test]
async fn last_device_resolves_pronouns_in_tier1() {
    let app = seeded();
    let o = run_assistant(&pdeps(&app, DOWN), &Request { text: "desliga ele".into(), last_device: Some(("plug-aclab".into(), "Ac lab".into())), ..Default::default() }).await;
    assert_eq!((o.tier, o.reply.as_str()), (1, "Desliguei Ac lab (simulação, nada foi enviado)."));
}

#[tokio::test]
async fn tools_ask_when_from_model() {
    let app = seeded();
    let d = deps(&app, true);
    let ask = tool_with(&d, "device_command", json!({"device": "plug-aclab", "action": "off"}), ToolOpts { from_model: true, lang: Some(Lang::Pt), ..Default::default() }).await;
    assert_has!(ask, json!({"needsConfirm": true, "summary": "desligar Ac lab"}));
    assert_eq!(tool(&d, "device_command", json!({"device": "plug-aclab", "action": "off"})).await["ok"], json!(true));
    let rule = tool_with(&d, "rules", json!({"op": "disable", "rule": "bateria baixa"}), ToolOpts { from_model: true, ..Default::default() }).await;
    assert_eq!(rule["needsConfirm"], json!(true));
    assert!(app.store.rule("rule-low-battery").unwrap().unwrap().enabled);
}

#[tokio::test]
async fn wrong_language_gets_one_retry_then_the_template() {
    let app = seeded();
    let (url, bodies) = fake_ollama(Arc::new(|_, _| Some(says("The battery is charging because the solar is higher than the house load.")))).await;
    let o = run_assistant(&pdeps(&app, &url), &ask("por que a bateria está carregando agora?")).await;
    let b = bodies.lock().unwrap();
    assert_eq!(b.len(), 2);
    let last = b[1]["messages"].as_array().unwrap().last().unwrap();
    assert_eq!(last["role"], json!("user"));
    assert!(last["content"].as_str().unwrap().contains("português"));
    assert!(o.reply.starts_with("Bateria 77 %, solar 1,8 kW, consumo 940 W"), "{}", o.reply);
    assert_has!(b[0]["messages"][2].clone(), json!({"role": "assistant", "tool_calls": [{"function": {"name": "get_state"}}]}));
    assert_has!(b[0]["messages"][3].clone(), json!({"role": "tool", "tool_name": "get_state"}));
    let inner: Value = serde_json::from_str(b[0]["messages"][3]["content"].as_str().unwrap()).unwrap();
    assert!(inner["answer"].as_str().unwrap().starts_with("Bateria 77 %"));
    assert!(b[0]["messages"][0]["content"].as_str().unwrap().ends_with("Reply only in Brazilian Portuguese."));
}

#[tokio::test]
async fn a_corrected_reply_after_the_retry_is_used() {
    let app = seeded();
    let (url, _) = fake_ollama(Arc::new(|n, _| {
        Some(says(if n == 1 { "Okay, the user is asking why. Let me check the solar." } else { "O solar gera 1,8 kW e a casa usa 940 W, então sobra energia para a bateria." }))
    }))
    .await;
    let o = run_assistant(&pdeps(&app, &url), &ask("por que a bateria está carregando agora?")).await;
    assert_eq!(o.reply, "O solar gera 1,8 kW e a casa usa 940 W, então sobra energia para a bateria.");
}

#[tokio::test]
async fn abort_cancels_the_in_flight_model_call() {
    let app = seeded();
    let (url, bodies) = fake_ollama(Arc::new(|_, _| None)).await;
    let d = Arc::new(pdeps(&app, &url));
    let abort = Arc::new(Abort::default());
    let (d2, a2) = (d.clone(), abort.clone());
    let h = tokio::spawn(async move { run_assistant(&d2, &Request { text: "me explica como o sistema funciona hoje".into(), abort: a2, ..Default::default() }).await });
    for _ in 0..100 {
        if !bodies.lock().unwrap().is_empty() {
            break;
        }
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
    assert!(!bodies.lock().unwrap().is_empty(), "the model was called");
    abort.abort();
    let o = tokio::time::timeout(Duration::from_secs(3), h).await.unwrap().unwrap();
    assert_eq!((o.tier, o.reply.as_str()), (3, ""));
    assert_eq!(d.slots.in_flight(), 0);
}

#[tokio::test]
async fn tier1_energy_answers_from_templates() {
    let app = seeded();
    let d = pdeps(&app, DOWN);
    let rt = run_assistant(&d, &ask("quanto tempo a bateria dura se eu ligar o ar do quarto?")).await;
    assert_eq!(rt.tier, 1);
    assert_eq!(rt.reply, "Com Ar Quarto ligado (~900 W) a bateria em 77 % dura cerca de 7 h sem sol (14 h sem ele). Agora o solar cobre a casa e ainda carrega a bateria.");
    let en = run_assistant(&d, &ask("is it a good time to run the washing machine?")).await;
    assert_eq!(en.reply, "Yes, good time: solar is making 1.8 kW with 880 W to spare, which covers the washing machine (~500 W).");
}

#[tokio::test]
async fn claude_provider_runs_tools_and_answers() {
    let app = seeded();
    let calls = Arc::new(AtomicUsize::new(0));
    let seen: Arc<Mutex<Vec<(Value, Option<String>)>>> = Arc::default();
    let (c2, s2) = (calls.clone(), seen.clone());
    let router = Router::new().route(
        "/v1/messages",
        post(move |headers: axum::http::HeaderMap, body: Bytes| {
            let (calls, seen) = (c2.clone(), s2.clone());
            async move {
                let v: Value = serde_json::from_slice(&body).unwrap();
                seen.lock().unwrap().push((v, headers.get("x-api-key").and_then(|h| h.to_str().ok()).map(str::to_string)));
                let n = calls.fetch_add(1, Ordering::SeqCst);
                let reply = if n == 0 {
                    json!({"content": [{"type": "tool_use", "id": "tu1", "name": "get_state", "input": {"scope": "topic", "topic": "battery"}}], "stop_reason": "tool_use"})
                } else {
                    json!({"content": [{"type": "text", "text": "A bateria está em 77 %."}], "stop_reason": "end_turn"})
                };
                axum::Json(reply)
            }
        }),
    );
    let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let url = format!("http://{}", listener.local_addr().unwrap());
    tokio::spawn(async move { axum::serve(listener, router).await.unwrap() });
    let mut d = pdeps(&app, &url);
    d.llm.provider = Provider::Claude;
    let none = run_assistant(&d, &ask("me explica como o sistema funciona hoje")).await;
    assert!(none.reply.contains("modelo local está indisponível"), "no key → the unavailable answer");
    d.llm.anthropic_api_key = "sk-test".into();
    let o = run_assistant(&d, &ask("me explica como o sistema funciona hoje")).await;
    assert_eq!((o.tier, o.reply.as_str(), o.model.as_deref()), (3, "A bateria está em 77 %.", Some("claude-test")));
    let s = seen.lock().unwrap();
    assert_eq!(s[0].1.as_deref(), Some("sk-test"));
    assert!(s[0].0["tools"].as_array().unwrap().iter().any(|t| t["name"] == "telegram_send"));
    assert_eq!(s[1].0["messages"].as_array().unwrap().last().unwrap()["content"][0]["type"], json!("tool_result"));
}

/* ── HTTP routes + WebSocket session ─────────────────────────────────── */

async fn serve_app(app: Arc<App>) -> String {
    let router = super::router::<()>().layer(Extension(app));
    let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let url = format!("http://{}", listener.local_addr().unwrap());
    tokio::spawn(async move { axum::serve(listener, router).await.unwrap() });
    url
}

#[tokio::test]
async fn http_routes_keep_the_original_shapes() {
    let app = seeded();
    let url = serve_app(app).await;
    let http = reqwest::Client::new();
    let r = http.post(format!("{url}/api/assistant")).json(&json!({"message": "qual a bateria?", "history": [{"role": "user", "content": [{"type": "tool_result"}]}]})).send().await.unwrap();
    assert_eq!(r.status(), 200);
    let body: Value = r.json().await.unwrap();
    assert_eq!(body["reply"], json!("Bateria em 77 %, carregando 820 W."));
    assert_eq!(body["actions"][0]["tool"], json!("get_state"));
    assert_eq!(body["tier"], json!(1));
    assert_eq!(http.post(format!("{url}/api/assistant")).json(&json!({})).send().await.unwrap().status(), 400);
    let car: Value = http.post(format!("{url}/api/assistant/tools/get_state")).json(&json!({"args": {"scope": "topic", "topic": "car"}})).send().await.unwrap().json().await.unwrap();
    assert_eq!(car["values"]["car_soc"]["value"].as_f64(), Some(64.0));
    let with: Value = http.post(format!("{url}/api/assistant/tools/get_state")).json(&json!({"args": {"scope": "topic", "topic": "car"}, "withAnswer": true, "lang": "en"})).send().await.unwrap().json().await.unwrap();
    assert_eq!(with["answer"], json!("Car: 64% battery, 210 km range."));
    assert_eq!(http.post(format!("{url}/api/assistant/tools/rm_rf")).json(&json!({})).send().await.unwrap().status(), 404);
    let tools: Value = http.get(format!("{url}/api/assistant/tools")).send().await.unwrap().json().await.unwrap();
    assert_eq!(tools.as_array().unwrap().len(), 10);
    assert_eq!(http.post(format!("{url}/api/assistant/model-prompt")).json(&json!({})).send().await.unwrap().status(), 400);
    let stt = http.post(format!("{url}/api/assistant/stt")).header("content-type", "audio/wav").body(vec![0u8; 100]).send().await.unwrap();
    assert_eq!(stt.status(), 503);
    assert!(stt.json::<Value>().await.unwrap()["error"].as_str().unwrap().starts_with("voz indisponível"));
    let vs: Value = http.get(format!("{url}/api/assistant/voice-samples?speaker=nobody-here")).send().await.unwrap().json().await.unwrap();
    assert_has!(vs, json!({"speaker": "nobody-here", "samples": [], "totalSeconds": 0}));
}

async fn ws_session(app: Arc<App>) -> (mpsc::UnboundedSender<String>, mpsc::UnboundedReceiver<String>) {
    let (in_tx, in_rx) = mpsc::unbounded_channel();
    let (out_tx, out_rx) = mpsc::unbounded_channel();
    tokio::spawn(super::serve_session(app, in_rx, out_tx));
    (in_tx, out_rx)
}

async fn next_json(rx: &mut mpsc::UnboundedReceiver<String>) -> Value {
    let m = tokio::time::timeout(Duration::from_secs(5), rx.recv()).await.expect("event").expect("open");
    serde_json::from_str(&m).unwrap()
}

async fn until_done(rx: &mut mpsc::UnboundedReceiver<String>) -> Vec<Value> {
    let mut got = vec![];
    loop {
        let v = next_json(rx).await;
        let done = v["type"] == "done";
        got.push(v);
        if done {
            return got;
        }
    }
}

#[tokio::test]
async fn ws_streams_events_tagged_with_the_request_id() {
    let app = seeded();
    let (tx, mut rx) = ws_session(app).await;
    tx.send(json!({"type": "ask", "id": "q1", "text": "abre as câmeras"}).to_string()).unwrap();
    let got = until_done(&mut rx).await;
    assert_eq!(types(&got), ["intent", "tool", "answer", "done"]);
    assert!(got.iter().all(|e| e["id"] == "q1" && e["ms"].is_number() && e["tier"] == 1));
    assert_has!(got[1].clone(), json!({"tool": "navigate", "result": {"page": "cameras"}}));
    assert_eq!(got[3]["reply"], json!("Abrindo Câmeras."));
    tx.send("not json".into()).unwrap();
    assert_eq!(next_json(&mut rx).await, json!({"type": "error", "error": "invalid JSON"}));
    tx.send(json!({"type": "ping", "id": 7}).to_string()).unwrap();
    assert_eq!(next_json(&mut rx).await, json!({"type": "pong", "id": 7}));
    tx.send(json!({"type": "ask", "id": "q2", "text": "  "}).to_string()).unwrap();
    assert_eq!(next_json(&mut rx).await["type"], json!("error"));
}

#[tokio::test]
async fn ws_abort_cancels_that_turns_model_request() {
    let app = seeded();
    let (url, bodies) = fake_ollama(Arc::new(|_, _| None)).await;
    app.store.set_settings(&[("ollama_url".to_string(), url)].into_iter().collect()).unwrap();
    let (tx, mut rx) = ws_session(app).await;
    tx.send(json!({"type": "ask", "id": "q2", "text": "me explica como o sistema funciona hoje"}).to_string()).unwrap();
    for _ in 0..100 {
        if !bodies.lock().unwrap().is_empty() {
            break;
        }
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
    assert!(!bodies.lock().unwrap().is_empty());
    tx.send(json!({"type": "abort", "id": "q2"}).to_string()).unwrap();
    let got = until_done(&mut rx).await;
    assert_has!(got.last().unwrap().clone(), json!({"id": "q2", "tier": 3, "reply": ""}));
}

/* ── STT (whisper.cpp) ───────────────────────────────────────────────── */

async fn fake_whisper(replies: Vec<Value>) -> (String, Arc<Mutex<Vec<Vec<u8>>>>) {
    let forms: Arc<Mutex<Vec<Vec<u8>>>> = Arc::default();
    let f2 = forms.clone();
    let replies = Arc::new(replies);
    let router = Router::new().route(
        "/inference",
        post(move |body: Bytes| {
            let (forms, replies) = (f2.clone(), replies.clone());
            async move {
                let n = {
                    let mut f = forms.lock().unwrap();
                    f.push(body.to_vec());
                    f.len() - 1
                };
                axum::Json(replies[n.min(replies.len() - 1)].clone())
            }
        }),
    );
    let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let url = format!("http://{}", listener.local_addr().unwrap());
    tokio::spawn(async move { axum::serve(listener, router).await.unwrap() });
    (url, forms)
}

fn field(form: &[u8], name: &str) -> Option<String> {
    let s = String::from_utf8_lossy(form);
    let marker = format!("name=\"{name}\"\r\n\r\n");
    let i = s.find(&marker)? + marker.len();
    Some(s[i..].split("\r\n").next()?.to_string())
}

#[tokio::test]
async fn stt_forwards_to_whisper_and_cleans_the_text() {
    use super::stt::transcribe;
    let http = reqwest::Client::new();
    let wav = vec![1u8; 364];
    let t = Duration::from_secs(5);
    assert_eq!(transcribe(&http, "", &wav, None, t).await.unwrap_err().0, 503);

    let (url, forms) = fake_whisper(vec![json!({"text": " [BLANK_AUDIO] liga o ar do lab\n"})]).await;
    let r = transcribe(&http, &format!("{url}/"), &wav, Some(Lang::Pt), t).await.unwrap();
    assert_eq!((r["text"].as_str(), r["lang"].as_str()), (Some("liga o ar do lab"), Some("pt")));
    let f = forms.lock().unwrap()[0].clone();
    assert_eq!(field(&f, "language").as_deref(), Some("pt"));
    assert_eq!(field(&f, "response_format").as_deref(), Some("verbose_json"));
    assert!(f.windows(wav.len()).any(|w| w == wav.as_slice()), "the WAV is sent as is");

    let (url, forms) = fake_whisper(vec![
        json!({"text": " Qual a bateria?", "language": "portuguese"}),
        json!({"text": " What's the battery?", "detected_language": "en"}),
        json!({"text": " liga o ar do lab"}),
    ])
    .await;
    for (text, lang) in [("Qual a bateria?", "pt"), ("What's the battery?", "en"), ("liga o ar do lab", "pt")] {
        let r = transcribe(&http, &url, &wav, None, t).await.unwrap();
        assert_eq!((r["text"].as_str(), r["lang"].as_str()), (Some(text), Some(lang)));
    }
    let langs: Vec<Option<String>> = forms.lock().unwrap().iter().map(|f| field(f, "language")).collect();
    assert_eq!(langs, vec![Some("auto".to_string()); 3]);

    let down = transcribe(&http, DOWN, &wav, None, t).await.unwrap_err();
    assert_eq!(down.0, 503);
    assert!(down.1.starts_with("voz indisponível: whisper não respondeu em http://127.0.0.1:9"), "{}", down.1);
}

/* ── solar energy today + forecast ───────────────────────────────────── */

#[tokio::test]
async fn solar_today_sums_every_panel_source_and_forecast_reads_the_cache() {
    let app = new_app();
    let at = |s: &str| chrono::DateTime::parse_from_rfc3339(s).unwrap().timestamp_millis();
    let now = at("2026-11-07T19:50:00-03:00");
    let midnight = at("2026-11-07T00:00:00-03:00");
    let (h, min) = (3_600_000i64, 60_000i64);
    for (id, name, kind) in [("fel", "Felicity", "felicity_inverter"), ("srne", "SRNE", "srne_controller"), ("eco", "EcoFlow", "ecoflow_delta")] {
        app.store.upsert_device(&Device { id: id.into(), name: name.into(), kind: kind.into(), connection_info: json!({}), enabled: true, last_seen: None, metadata: None }).unwrap();
    }
    let mut t = midnight - 2 * h;
    while t < midnight {
        put(&app, "fel", t, "pv_power", 3000.0, Some("W"));
        t += 5 * min;
    }
    let mut t = midnight + 10 * h;
    while t <= midnight + 14 * h {
        if t != midnight + 12 * h + 5 * min && t != midnight + 12 * h + 10 * min {
            for _ in 0..3 {
                put(&app, "fel", t, "pv_power", if t == midnight + 14 * h { 0.0 } else { 2000.0 }, Some("W"));
            }
        }
        t += 5 * min;
    }
    let mut t = midnight + 14 * h + 5 * min;
    while t <= now {
        put(&app, "fel", t, "pv_power", 0.0, Some("W"));
        t += 5 * min;
    }
    let mut t = midnight + 10 * h;
    while t <= midnight + 12 * h {
        put(&app, "srne", t, "pv_power", if t == midnight + 12 * h { 0.0 } else { 100.0 }, Some("W"));
        put(&app, "eco", t, "pv_power", 500.0, Some("W"));
        t += 5 * min;
    }
    put(&app, "srne", midnight + 11 * h, "generation_today_wh", 1202.0, Some("Wh"));
    put(&app, "srne", now - min, "pv_power", 0.0, Some("W"));
    let solar = json!({"watt_hours_day": {"2026-11-07": 17396, "2026-11-08": 12223}}).to_string();
    let (mut time, mut cloud) = (vec![], vec![]);
    for day in ["2026-11-07", "2026-11-08", "2026-11-09"] {
        for hr in 0..24 {
            time.push(format!("{day}T{hr:02}:00"));
            cloud.push(if day == "2026-11-08" { if (6..=17).contains(&hr) { 80 } else { 10 } } else { 30 });
        }
    }
    let weather = json!({
        "hourly": {"time": time, "cloud_cover": cloud},
        "daily": {
            "time": ["2026-11-07", "2026-11-08", "2026-11-09"], "precipitation_sum": [13.2, 13.8, 0], "precipitation_probability_max": [84, 100, 10],
            "sunrise": ["2026-11-07T05:10", "2026-11-08T05:10", "2026-11-09T05:10"], "sunset": ["2026-11-07T18:07", "2026-11-08T18:08", "2026-11-09T18:08"],
            "weathercode": [95, 81, 1], "temperature_2m_max": [29, 24.6, 31], "temperature_2m_min": [19, 18.2, 20]
        }
    })
    .to_string();
    app.store
        .with_conn(|c| {
            c.execute("INSERT INTO forecast_cache VALUES ('solar', '2026-11-07', ?, 0)", [&solar])?;
            c.execute("INSERT INTO forecast_cache VALUES ('weather', '2026-11-07', ?, 0)", [&weather])
        })
        .unwrap();
    let d = ToolDeps { now: Some(now), ..deps(&app, true) };

    let r = tool(&d, "query_history", json!({"topic": "solar", "metric": "pv_power", "stat": "energy", "period": "today"})).await;
    assert_eq!((r["period"]["from"].as_i64(), r["period"]["to"].as_i64()), (Some(midnight), Some(now)));
    assert!((r["value"].as_f64().unwrap() - 8.2).abs() < 1e-5, "{r}");
    assert_has!(r["parts"].clone(), json!([{"device": "Felicity", "kWh": 8}, {"device": "SRNE", "kWh": 0.2}]));
    assert_eq!(r["expectedKwh"].as_f64(), Some(17.4));
    assert_eq!(
        super::answers::render_answer("query_history", &json!({}), &r, Lang::Pt, TZ),
        "Hoje, desde a meia-noite, os painéis produziram 8,2 kWh (Felicity 8 kWh, SRNE 0,2 kWh). A previsão para o dia era de 17,4 kWh."
    );
    let y = tool(&d, "query_history", json!({"topic": "solar", "stat": "energy", "period": "yesterday"})).await;
    assert_eq!((y["period"]["from"].as_i64(), y["period"]["to"].as_i64()), (Some(midnight - 24 * h), Some(midnight)));
    assert!((y["value"].as_f64().unwrap() - 5.75).abs() < 1e-5, "{y}");

    let f = tool(&d, "forecast", json!({"day": "tomorrow"})).await;
    assert_has!(f, json!({"day": "tomorrow", "date": "2026-11-08", "solarKwh": 12.2, "rainProbMax": 100, "rainMm": 13.8, "weatherCode": 81, "cloudCover": 75, "tempMax": 24.6, "tempMin": 18.2}));
    assert_eq!(
        super::answers::render_answer("forecast", &json!({}), &f, Lang::En, TZ),
        "Tomorrow the panels should make about 12.2 kWh. Weather: rain showers, 100% chance of rain (14 mm), 75% cloud cover in daylight, 18 to 25 °C."
    );
    let da = tool(&d, "forecast", json!({"day": "day_after"})).await;
    assert!(da.get("solarKwh").is_none());
    assert_eq!(
        super::answers::render_answer("forecast", &json!({}), &da, Lang::Pt, TZ),
        "Depois de amanhã: sol com algumas nuvens, 10 % de chance de chuva, 30 % de nuvens durante o dia, entre 20 e 31 °C."
    );
    app.store.with_conn(|c| c.execute("DELETE FROM forecast_cache", [])).unwrap();
    let none = tool(&d, "forecast", json!({"day": "tomorrow"})).await;
    assert!(none["error"].is_string());
    assert!(super::answers::render_answer("forecast", &json!({}), &none, Lang::Pt, TZ).starts_with("Ainda não tenho a previsão"));
}

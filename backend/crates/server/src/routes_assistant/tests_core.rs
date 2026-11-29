//! Port of assistant-core's vitest suites: intent corpus, language, follow-ups,
//! energy questions, telegram, answers.

use nunsolar_core::Device;
use serde_json::{json, Value};

use super::answers::render_answer_at;
use super::catalog::{build_catalog, Catalog};
use super::intents::{parse_utterance, ParseResult};
use super::text::Lang;

pub fn fixture_devices() -> Vec<Device> {
    let d = |id: &str, name: &str, kind: &str, enabled: bool| Device {
        id: id.into(),
        name: name.into(),
        kind: kind.into(),
        connection_info: json!({}),
        enabled,
        last_seen: None,
        metadata: None,
    };
    vec![
        d("felicity-1", "Inversor Felicity", "felicity_inverter", true),
        d("plug-aclab", "Ac lab", "tuya_plug", true),
        d("plug-bomba", "Bomba do Lago", "tuya_plug", true),
        d("plug-freezer", "Freezer", "tuya_plug", true),
        d("switch-varanda", "Luz da Varanda", "tuya_switch", true),
        d("sensor-caixa", "Nível da Caixa d'Água", "tuya_sensor", true),
        d("ac-quarto", "Ar Quarto", "tcl_ac", true),
        d("car-song", "Song Plus", "byd_car", true),
        d("cam-galinheiro", "Câmera Galinheiro", "intelbras_camera", true),
        d("cam-portao", "Câmera Portão", "intelbras_camera", true),
        d("printer-p1s", "Bambu P1S", "bambu_printer", true),
        d("srne-1", "SRNE Controller", "srne_controller", true),
        d("ecoflow-1", "EcoFlow Delta", "ecoflow_delta", true),
        d("weather", "Weather", "virtual", true),
        d("disabled-plug", "Old Plug", "tuya_plug", false),
    ]
}

fn catalog() -> Catalog {
    build_catalog(&fixture_devices())
}

fn parse(t: &str) -> ParseResult {
    parse_utterance(t, &catalog(), None, None)
}

/// `toMatchObject` for JSON: every key of `want` equals the one in `got`.
fn matches(got: &serde_json::Map<String, Value>, want: &Value) -> bool {
    want.as_object().map_or(true, |w| w.iter().all(|(k, v)| got.get(k) == Some(v)))
}

enum E {
    Esc,
    Hit(&'static str, Value),
}

fn cmd(device: &str, action: &str) -> E {
    E::Hit("device_command", json!({"device": device, "action": action}))
}
fn cmdv(device: &str, action: &str, value: Value) -> E {
    E::Hit("device_command", json!({"device": device, "action": action, "value": value}))
}
fn state(args: Value) -> E {
    E::Hit("get_state", args)
}
fn nav(page: &str) -> E {
    E::Hit("navigate", json!({"page": page}))
}

fn corpus() -> Vec<(&'static str, E)> {
    use E::*;
    vec![
        ("liga o ar do lab", cmd("plug-aclab", "on")),
        ("desliga o ar do lab", cmd("plug-aclab", "off")),
        ("Liga o AC lab", cmd("plug-aclab", "on")),
        ("por favor desliga o ac do laboratório", cmd("plug-aclab", "off")),
        ("nun, liga a bomba do lago", cmd("plug-bomba", "on")),
        ("desliga a bomba do lago", cmd("plug-bomba", "off")),
        ("desliga a bomba", cmd("plug-bomba", "off")),
        ("liga a bomba", cmd("plug-bomba", "on")),
        ("acende a luz da varanda", cmd("switch-varanda", "on")),
        ("apaga a luz da varanda", cmd("switch-varanda", "off")),
        ("desliga o freezer", cmd("plug-freezer", "off")),
        ("liga o freezer", cmd("plug-freezer", "on")),
        ("liga o ar do quarto", cmd("ac-quarto", "on")),
        ("desliga o ar do quarto", cmd("ac-quarto", "off")),
        ("desliga o ar condicionado do quarto", cmd("ac-quarto", "off")),
        ("pode ligar o ar do quarto?", cmd("ac-quarto", "on")),
        ("liga a carga do controlador", cmd("srne-1", "on")),
        ("desliga a carga do srne", cmd("srne-1", "off")),
        ("acende a luz da impressora", cmd("printer-p1s", "on")),
        ("apaga a luz da impressora", cmd("printer-p1s", "off")),
        ("liga a tomada do freezer", cmd("plug-freezer", "on")),
        ("ativa a bomba do lago", cmd("plug-bomba", "on")),
        ("desativa a bomba do lago", cmd("plug-bomba", "off")),
        ("liga o ar do lab agora", cmd("plug-aclab", "on")),
        ("desliga o ar do lab por favor", cmd("plug-aclab", "off")),
        ("turn on the lab ac", cmd("plug-aclab", "on")),
        ("turn off the lab ac", cmd("plug-aclab", "off")),
        ("turn the lab ac on", cmd("plug-aclab", "on")),
        ("switch off the pond pump", cmd("plug-bomba", "off")),
        ("turn on the lake pump", cmd("plug-bomba", "on")),
        ("turn off the porch light", cmd("switch-varanda", "off")),
        ("turn on the bedroom air conditioner", cmd("ac-quarto", "on")),
        ("switch the freezer off", cmd("plug-freezer", "off")),
        ("please turn on the printer light", cmd("printer-p1s", "on")),
        ("power off the bedroom ac", cmd("ac-quarto", "off")),
        ("liga o ar", Esc),
        ("turn on the ac", Esc),
        ("desliga tudo", Esc),
        ("turn everything off", Esc),
        ("liga a geladeira", Esc),
        ("liga a câmera", Esc),
        ("liga o inversor", Esc),
        ("desliga a tv da sala", Esc),
        ("liga a luz", Esc),
        ("liga o old plug", Esc),
        ("coloca o ar do quarto em 23", cmdv("ac-quarto", "set_temp", json!(23))),
        ("coloca o ar em 23", cmdv("ac-quarto", "set_temp", json!(23))),
        ("ajusta o ar do quarto para 22 graus", cmdv("ac-quarto", "set_temp", json!(22))),
        ("põe o ar do quarto em 24°", cmdv("ac-quarto", "set_temp", json!(24))),
        ("set the bedroom ac to 21", cmdv("ac-quarto", "set_temp", json!(21))),
        ("set the ac to 25 degrees", cmdv("ac-quarto", "set_temp", json!(25))),
        ("liga o ar do quarto em 22", cmdv("ac-quarto", "on", json!(22))),
        ("coloca o ar do quarto no modo frio", cmdv("ac-quarto", "mode", json!("cool"))),
        ("muda o ar para modo ventilar", cmdv("ac-quarto", "mode", json!("fan"))),
        ("set the bedroom ac to cool mode", cmdv("ac-quarto", "mode", json!("cool"))),
        ("put the ac in dry mode", cmdv("ac-quarto", "mode", json!("dehumidify"))),
        ("aumenta a temperatura do ar", cmd("ac-quarto", "temp_up")),
        ("diminui a temperatura do ar do quarto", cmd("ac-quarto", "temp_down")),
        ("abaixa o ar do quarto", cmd("ac-quarto", "temp_down")),
        ("tranca o carro", cmd("car-song", "lock")),
        ("trancar o carro", cmd("car-song", "lock")),
        ("destranca o carro", cmd("car-song", "unlock")),
        ("abre o carro", cmd("car-song", "unlock")),
        ("lock the car", cmd("car-song", "lock")),
        ("unlock the car", cmd("car-song", "unlock")),
        ("trava o song plus", cmd("car-song", "lock")),
        ("please lock my car", cmd("car-song", "lock")),
        ("destrava o byd", cmd("car-song", "unlock")),
        ("pausa a impressora", cmd("printer-p1s", "pause")),
        ("pausa a impressão", cmd("printer-p1s", "pause")),
        ("pause the print", cmd("printer-p1s", "pause")),
        ("continua a impressão", cmd("printer-p1s", "resume")),
        ("resume the printer", cmd("printer-p1s", "resume")),
        ("cancela a impressão", cmd("printer-p1s", "stop")),
        ("para a impressora", cmd("printer-p1s", "stop")),
        ("stop the print", cmd("printer-p1s", "stop")),
        ("retoma a impressão 3d", cmd("printer-p1s", "resume")),
        ("qual a bateria?", state(json!({"scope": "topic", "topic": "battery"}))),
        ("bateria", state(json!({"scope": "topic", "topic": "battery"}))),
        ("como está a bateria", state(json!({"scope": "topic", "topic": "battery"}))),
        ("quanto tem de bateria?", state(json!({"scope": "topic", "topic": "battery"}))),
        ("qual a bateria da ecoflow", state(json!({"scope": "topic", "topic": "battery", "device": "ecoflow-1"}))),
        ("temperatura do inversor", state(json!({"scope": "topic", "topic": "inverter_temp"}))),
        ("qual a temperatura do inversor?", state(json!({"scope": "topic", "topic": "inverter_temp"}))),
        ("o inversor está quente?", state(json!({"scope": "topic", "topic": "inverter_temp"}))),
        ("quanto o solar está gerando agora?", state(json!({"scope": "topic", "topic": "solar"}))),
        ("quanto está gerando o painel", state(json!({"scope": "topic", "topic": "solar"}))),
        ("qual o consumo da casa", state(json!({"scope": "topic", "topic": "consumption"}))),
        ("quanto estamos consumindo?", state(json!({"scope": "topic", "topic": "consumption"}))),
        ("nível da caixa d'água", state(json!({"scope": "topic", "topic": "water_level"}))),
        ("quanto tem de água na caixa?", state(json!({"scope": "topic", "topic": "water_level"}))),
        ("qual o ph da água", state(json!({"scope": "topic", "topic": "water_quality"}))),
        ("qual a bateria do carro", state(json!({"scope": "topic", "topic": "car"}))),
        ("o carro está trancado?", state(json!({"scope": "topic", "topic": "car"}))),
        ("quanto de autonomia tem o carro", state(json!({"scope": "topic", "topic": "car"}))),
        ("como está a impressora?", state(json!({"scope": "topic", "topic": "printer"}))),
        ("como está a impressão", state(json!({"scope": "topic", "topic": "printer"}))),
        ("vai chover hoje?", state(json!({"scope": "topic", "topic": "weather"}))),
        ("como está o tempo lá fora", state(json!({"scope": "topic", "topic": "weather"}))),
        ("a rede está ligada?", state(json!({"scope": "topic", "topic": "grid"}))),
        ("o ar do lab está ligado?", state(json!({"scope": "topic", "topic": "ac", "device": "plug-aclab"}))),
        ("qual a temperatura do quarto", state(json!({"scope": "device", "device": "ac-quarto"}))),
        ("como está o ar do quarto", state(json!({"scope": "topic", "topic": "ac", "device": "ac-quarto"}))),
        ("como está tudo?", state(json!({"scope": "all"}))),
        ("resumo", state(json!({"scope": "all"}))),
        ("status", state(json!({"scope": "all"}))),
        ("tem algum alerta?", state(json!({"scope": "alerts"}))),
        ("como está a energia?", state(json!({"scope": "energy"}))),
        ("como estão os ares?", state(json!({"scope": "climate"}))),
        ("o freezer está ligado?", state(json!({"scope": "device", "device": "plug-freezer"}))),
        ("como está a bomba do lago", state(json!({"scope": "device", "device": "plug-bomba"}))),
        ("what's the battery?", state(json!({"scope": "topic", "topic": "battery"}))),
        ("how is the battery doing", state(json!({"scope": "topic", "topic": "battery"}))),
        ("battery level", state(json!({"scope": "topic", "topic": "battery"}))),
        ("inverter temperature", state(json!({"scope": "topic", "topic": "inverter_temp"}))),
        ("how hot is the inverter", state(json!({"scope": "topic", "topic": "inverter_temp"}))),
        ("how much solar are we producing", state(json!({"scope": "topic", "topic": "solar"}))),
        ("what is the house consumption", state(json!({"scope": "topic", "topic": "consumption"}))),
        ("water tank level", state(json!({"scope": "topic", "topic": "water_level"}))),
        ("is the car locked?", state(json!({"scope": "topic", "topic": "car"}))),
        ("how is the printer", state(json!({"scope": "topic", "topic": "printer"}))),
        ("is it going to rain?", state(json!({"scope": "topic", "topic": "weather"}))),
        ("is the lab ac on?", state(json!({"scope": "topic", "topic": "ac", "device": "plug-aclab"}))),
        ("is the freezer on?", state(json!({"scope": "device", "device": "plug-freezer"}))),
        ("how's everything?", state(json!({"scope": "all"}))),
        ("status report", state(json!({"scope": "all"}))),
        ("any alerts?", state(json!({"scope": "alerts"}))),
        ("quanto o solar gerou hoje?", Hit("query_history", json!({"topic": "solar", "stat": "energy", "period": "today"}))),
        ("quanto o solar gerou ontem", Hit("query_history", json!({"topic": "solar", "stat": "energy", "period": "yesterday"}))),
        ("how much solar did we make today", Hit("query_history", json!({"topic": "solar", "stat": "energy", "period": "today"}))),
        ("how much did the solar produce yesterday", Hit("query_history", json!({"topic": "solar", "stat": "energy", "period": "yesterday"}))),
        ("geração solar de hoje", Hit("query_history", json!({"topic": "solar", "stat": "energy", "period": "today"}))),
        ("qual foi a temperatura máxima do inversor hoje", Hit("query_history", json!({"topic": "inverter_temp", "stat": "max", "period": "today"}))),
        ("bateria mínima de noite", Hit("query_history", json!({"topic": "battery", "stat": "min", "period": "overnight"}))),
        ("what was the lowest battery last night", Hit("query_history", json!({"topic": "battery", "stat": "min", "period": "overnight"}))),
        ("max inverter temperature today", Hit("query_history", json!({"topic": "inverter_temp", "stat": "max", "period": "today"}))),
        ("consumo médio hoje", Hit("query_history", json!({"topic": "consumption", "stat": "avg", "period": "today"}))),
        ("quanto consumimos hoje", Hit("query_history", json!({"topic": "consumption", "stat": "energy", "period": "today"}))),
        ("how much energy did we use today", Hit("query_history", json!({"topic": "consumption", "stat": "energy", "period": "today"}))),
        ("what happened overnight?", state(json!({"scope": "events", "period": "overnight"}))),
        ("o que aconteceu de noite?", state(json!({"scope": "events", "period": "overnight"}))),
        ("o que aconteceu enquanto eu dormia", state(json!({"scope": "events", "period": "overnight"}))),
        ("o que aconteceu hoje", state(json!({"scope": "events", "period": "today"}))),
        ("what happened yesterday", state(json!({"scope": "events", "period": "yesterday"}))),
        ("alguma novidade?", state(json!({"scope": "events", "period": "24h"}))),
        ("o que significa erro 18", Hit("library", json!({"op": "search", "code": "18"}))),
        ("o que significa o erro 18 do inversor", Hit("library", json!({"op": "search", "code": "18", "equipment": "Felicity"}))),
        ("what does fault F44 mean", Hit("library", json!({"op": "search", "code": "F44"}))),
        ("código de erro 04", Hit("library", json!({"op": "search", "code": "04"}))),
        ("falha 07 da ecoflow", Hit("library", json!({"op": "search", "code": "07", "equipment": "ecoflow"}))),
        ("o que é o alarme 12", Hit("library", json!({"op": "search", "code": "12"}))),
        ("error 18 on the inverter", Hit("library", json!({"op": "search", "code": "18", "equipment": "Felicity"}))),
        ("what is warning 02", Hit("library", json!({"op": "search", "code": "02"}))),
        ("quantos ovos hoje?", Hit("cameras", json!({"op": "count", "metric": "egg_count", "period": "today"}))),
        ("quantos ovos tem no galinheiro", Hit("cameras", json!({"op": "count", "metric": "egg_count"}))),
        ("how many eggs today", Hit("cameras", json!({"op": "count", "metric": "egg_count", "period": "today"}))),
        ("quantos ovos ontem", Hit("cameras", json!({"op": "count", "period": "yesterday"}))),
        ("teve movimento nas câmeras?", Hit("cameras", json!({"op": "events"}))),
        ("any motion on the cameras tonight", Hit("cameras", json!({"op": "events", "period": "overnight"}))),
        ("mostra a câmera do galinheiro", Hit("cameras", json!({"op": "snapshot", "camera": "cam-galinheiro"}))),
        ("tira uma foto da câmera do portão", Hit("cameras", json!({"op": "snapshot", "camera": "cam-portao"}))),
        ("show me the gate camera", Hit("cameras", json!({"op": "snapshot", "camera": "cam-portao"}))),
        ("tira uma foto da câmera", Esc),
        ("abre as câmeras", nav("cameras")),
        ("abrir câmeras", nav("cameras")),
        ("open the cameras", nav("cameras")),
        ("mostra as regras", nav("rules")),
        ("abre as automações", nav("rules")),
        ("vai para configurações", nav("settings")),
        ("go to settings", nav("settings")),
        ("abre a biblioteca", nav("library")),
        ("open the library", nav("library")),
        ("abre o sisteminha", nav("sisteminha")),
        ("abre o painel do sisteminha", nav("sisteminha-dash")),
        ("mostra o calendário", nav("sisteminha-cal")),
        ("abre os aluguéis", nav("rentals")),
        ("show devices", nav("devices")),
        ("mostra os eventos", nav("events")),
        ("vai para o início", nav("energyflow")),
        ("open energy flow", nav("energyflow")),
        ("abre o planejador solar", nav("planner")),
        ("take me to the central dashboard", nav("central")),
        ("abre a casa 3d", nav("house3d")),
        ("quais regras estão ativas?", Hit("rules", json!({"op": "list", "filter": "enabled"}))),
        ("lista as automações", Hit("rules", json!({"op": "list"}))),
        ("what rules do I have", Hit("rules", json!({"op": "list"}))),
        ("desativa a regra bateria baixa", Hit("rules", json!({"op": "disable", "rule": "bateria baixa"}))),
        ("ativa a regra bateria baixa", Hit("rules", json!({"op": "enable", "rule": "bateria baixa"}))),
        ("disable the low battery rule", Hit("rules", json!({"op": "disable", "rule": "low battery"}))),
        ("dispara a regra contagem de ovos", Hit("rules", json!({"op": "trigger", "rule": "contagem ovos"}))),
        ("apaga a regra teste", Hit("rules", json!({"op": "delete", "rule": "teste"}))),
        ("explica a regra bateria baixa", Hit("rules", json!({"op": "explain", "rule": "bateria baixa"}))),
        ("run the egg count rule", Hit("rules", json!({"op": "trigger", "rule": "egg count"}))),
        ("quantas tilápias tem?", Hit("sisteminha", json!({"op": "query", "item": "fish"}))),
        ("how many fish do we have", Hit("sisteminha", json!({"op": "query", "item": "fish"}))),
        ("quantas galinhas temos", Hit("sisteminha", json!({"op": "query", "item": "hens"}))),
        ("quais as tarefas de hoje no sisteminha", Hit("sisteminha", json!({"op": "tasks"}))),
        ("what are the farm tasks today", Hit("sisteminha", json!({"op": "tasks"}))),
        ("tem alerta no sisteminha?", Hit("sisteminha", json!({"op": "alerts"}))),
        ("como está o sisteminha", Hit("sisteminha", json!({"op": "summary"}))),
        ("farm status", Hit("sisteminha", json!({"op": "summary"}))),
        ("quem pagou o aluguel?", Hit("rentals", json!({"op": "status"}))),
        ("rent status", Hit("rentals", json!({"op": "status"}))),
        ("tem alerta de aluguel?", Hit("rentals", json!({"op": "alerts"}))),
        ("devo ligar a bomba agora ou esperar o sol?", Hit("energy_advice", json!({"device": "plug-bomba"}))),
        ("vale a pena comprar mais baterias?", Esc),
        ("why did the battery drop so fast yesterday afternoon compared to last week", Esc),
        ("me conta uma piada", Esc),
        ("what should I do to save energy this weekend", Esc),
        ("quanto custa um painel de 550 watts", Esc),
        ("", Esc),
    ]
}

#[test]
fn intent_corpus() {
    let rows = corpus();
    assert!(rows.len() >= 150);
    let mut failures = vec![];
    for (text, want) in &rows {
        let r = parse(text);
        match want {
            E::Esc => {
                if !r.escalate {
                    failures.push(format!("{text:?}: expected escalate, got {:?}", r.intent));
                }
            }
            E::Hit(tool, args) => {
                let ok = !r.escalate && r.intent.as_ref().map_or(false, |i| i.tool == *tool && matches(&i.args, args));
                if !ok {
                    failures.push(format!("{text:?}: expected {tool} {args}, got escalate={} {:?} {:?}", r.escalate, r.intent, r.reason));
                }
            }
        }
    }
    assert!(failures.is_empty(), "{} corpus failures:\n{}", failures.len(), failures.join("\n"));
}

#[test]
fn corpus_language_detection() {
    for (text, lang) in [
        ("liga o ar do lab", Lang::Pt),
        ("qual a bateria?", Lang::Pt),
        ("câmeras", Lang::Pt),
        ("turn on the lab ac", Lang::En),
        ("what happened overnight?", Lang::En),
        ("how many eggs today", Lang::En),
    ] {
        assert_eq!(parse(text).lang, lang, "{text}");
    }
}

#[test]
fn never_guesses_a_device() {
    let r = parse("liga o ar");
    assert!(r.escalate);
    assert_eq!(r.reason, Some("ambiguous_device"));
    let mut ids: Vec<String> = r.candidates.unwrap().into_iter().map(|c| c.0).collect();
    ids.sort();
    assert_eq!(ids, vec!["ac-quarto", "plug-aclab"]);
    let r = parse("liga a câmera do galinheiro");
    assert!(r.escalate);
    assert_eq!(r.reason, Some("unsupported"));
    assert!(parse("liga o old plug").escalate);
}

#[test]
fn followups_resolve_pronouns_to_the_last_device() {
    let last = || Some(("plug-aclab".to_string(), "Ac lab".to_string()));
    for (text, action) in [("desliga ele", "off"), ("liga ele de novo", "on"), ("turn it off", "off"), ("switch that on", "on")] {
        let r = parse_utterance(text, &catalog(), None, last());
        assert!(!r.escalate, "{text}");
        let i = r.intent.unwrap();
        assert_eq!(i.tool, "device_command");
        assert!(matches(&i.args, &json!({"device": "plug-aclab", "action": action})), "{text}");
    }
    assert!(parse("desliga ele").escalate);
    assert!(parse_utterance("tranca ele", &catalog(), None, last()).escalate);
    let r = parse_utterance("desliga a bomba", &catalog(), None, last());
    assert!(matches(&r.intent.unwrap().args, &json!({"device": "plug-bomba"})));
}

#[test]
fn energy_questions_go_to_the_computed_tools() {
    for (text, tool, args) in [
        ("quanto tempo a bateria dura?", "battery_runtime", json!({})),
        ("a bateria aguenta a noite?", "battery_runtime", json!({})),
        ("how long will the battery last if I turn on the bedroom AC?", "battery_runtime", json!({"device": "ac-quarto"})),
        ("quanto tempo dura a bateria com a máquina de lavar ligada?", "battery_runtime", json!({"appliance": "washing_machine"})),
        ("é uma boa hora para ligar a máquina de lavar?", "energy_advice", json!({"appliance": "washing_machine"})),
        ("can I run the clothes dryer now?", "energy_advice", json!({"appliance": "dryer"})),
        ("vale a pena ligar o ar do quarto agora?", "energy_advice", json!({"device": "ac-quarto"})),
        ("should I charge the car now or later?", "energy_advice", json!({"device": "car-song"})),
        ("melhor hora para lavar roupa?", "energy_advice", json!({"appliance": "washing_machine"})),
    ] {
        let r = parse(text);
        assert!(!r.escalate, "{text}: {:?}", r.intent);
        let i = r.intent.unwrap();
        assert_eq!(i.tool, tool, "{text}");
        assert!(matches(&i.args, &args), "{text}: {:?}", i.args);
    }
    assert_ne!(parse("vale a pena comprar mais baterias?").intent.map(|i| i.tool), Some("energy_advice"));
    assert!(parse("why does the battery last less than last week?").escalate);
    assert_eq!(parse("what was the lowest battery last night").intent.map(|i| i.tool), Some("query_history"));
}

#[test]
fn energy_maths_and_verdicts() {
    use super::energy::{advice_verdict, runtime_hours, usable_wh, Snapshot};
    assert_eq!(usable_wh(19200.0, 77.0, 10.0), 12864.0);
    assert!((runtime_hours(Some(12864.0), Some(940.0)).unwrap() - 13.69).abs() < 0.01);
    assert!(runtime_hours(Some(12864.0), Some(0.0)).is_none());
    let now = 1_000_000_000_000i64;
    let snap = |soc: f64, pv: f64, best: Option<(i64, f64)>| {
        let usable = usable_wh(19200.0, soc, 10.0);
        Snapshot {
            soc_pct: Some(soc),
            capacity_wh: Some(19200.0),
            cutoff_pct: 10.0,
            usable_wh: Some(usable),
            house_w: Some(940.0),
            pv_w: Some(pv),
            battery_w: Some(820.0),
            surplus_w: Some(pv - 940.0),
            runtime_h: runtime_hours(Some(usable), Some(940.0)),
            best_solar: best.map(|(at, w)| (at, w, "forecast")),
        }
    };
    let v = |s: &Snapshot, w: f64, on: bool| advice_verdict(s, w, on, now).0;
    assert_eq!(v(&snap(77.0, 1820.0, None), 500.0, false), "good_solar");
    assert_eq!(v(&snap(77.0, 1820.0, None), 380.0, true), "already_on");
    assert_eq!(v(&snap(77.0, 1820.0, Some((now + 22 * 3_600_000, 3200.0))), 2500.0, false), "wait");
    assert_eq!(v(&snap(95.0, 0.0, None), 500.0, false), "ok_battery");
    assert_eq!(v(&snap(25.0, 0.0, None), 2000.0, false), "avoid");
}

#[test]
fn runtime_template_quotes_both_figures() {
    let usable = 12864.0;
    let r = json!({
        "socPct": 77, "capacityWh": 19200, "cutoffPct": 10, "usableWh": usable, "houseW": 940, "pvW": 1820, "batteryW": 820,
        "surplusW": 880, "runtimeH": usable / 940.0,
        "load": {"name": "Ar Quarto", "watts": 900, "source": "typical", "deviceId": "ac-quarto"},
        "runtimeWithLoadH": usable / 1840.0
    });
    let text = render_answer_at("battery_runtime", &json!({}), &r, Lang::Pt, "America/Sao_Paulo", 0);
    assert!(text.contains("cerca de 7 h sem sol (14 h sem ele)"), "{text}");
}

#[test]
fn telegram_send_intents() {
    for (u, args) in [
        ("manda no telegram: chego às 18h", json!({"text": "chego às 18h"})),
        ("Manda pro Telegram que o portão está aberto", json!({"text": "o portão está aberto"})),
        ("envia uma mensagem no telegram dizendo Bateria cheia!", json!({"text": "Bateria cheia!"})),
        ("send to telegram the battery is full", json!({"text": "the battery is full"})),
        ("please send a message on telegram saying dinner is ready", json!({"text": "dinner is ready"})),
        ("manda \"vale a pena ligar a bomba?\" no telegram", json!({"text": "vale a pena ligar a bomba?"})),
        ("manda no telegram a foto do galinheiro", json!({"camera": "cam-galinheiro", "cameraName": "Câmera Galinheiro"})),
        ("manda a foto da câmera do portão no telegram", json!({"camera": "cam-portao", "cameraName": "Câmera Portão"})),
        ("send to telegram a picture of the printer", json!({"camera": "printer-p1s", "cameraName": "Bambu P1S"})),
        ("manda no telegram: olha os ovos, com a foto do galinheiro", json!({"text": "olha os ovos", "camera": "cam-galinheiro", "cameraName": "Câmera Galinheiro"})),
    ] {
        let r = parse(u);
        assert!(!r.escalate, "{u}: {:?}", r.intent);
        let i = r.intent.unwrap();
        assert_eq!(i.tool, "telegram_send", "{u}");
        assert_eq!(Value::Object(i.args), args, "{u}");
    }
    assert_eq!(parse("manda no telegram: devo ligar a bomba agora ou esperar o sol?").intent.map(|i| i.tool), Some("telegram_send"));
    let r = parse("manda no telegram erro 18 no inversor").intent.unwrap();
    assert_eq!(Value::Object(r.args), json!({"text": "erro 18 no inversor"}));
    assert!(parse("manda no telegram").escalate);
    assert_ne!(parse("o telegram está funcionando?").intent.map(|i| i.tool), Some("telegram_send"));
    assert_ne!(parse("como configuro o telegram?").intent.map(|i| i.tool), Some("telegram_send"));
    assert!(parse("manda no telegram a foto da câmera").escalate);

    let tz = "America/Sao_Paulo";
    assert_eq!(render_answer_at("telegram_send", &json!({}), &json!({"ok": true, "text": "oi"}), Lang::Pt, tz, 0), "Enviado para o Telegram.");
    assert_eq!(
        render_answer_at("telegram_send", &json!({}), &json!({"ok": true, "camera": {"id": "c", "name": "Câmera Galinheiro", "type": "intelbras_camera"}, "photo": true}), Lang::En, tz, 0),
        "Sent the Câmera Galinheiro picture to Telegram."
    );
    assert_eq!(
        render_answer_at("telegram_send", &json!({}), &json!({"ok": false, "error": "bot token not configured"}), Lang::Pt, tz, 0),
        "Não consegui enviar para o Telegram: bot token not configured."
    );
    assert_eq!(
        render_answer_at("telegram_send", &json!({}), &json!({"needsConfirm": true, "summary": "enviar para o Telegram: \"oi\"", "confirmToken": "t", "tool": "telegram_send", "args": {}}), Lang::Pt, tz, 0),
        "Confirma: enviar para o Telegram: \"oi\"?"
    );
}

#[test]
fn camera_photos_without_the_word_camera() {
    for (u, id) in [
        ("manda foto do galinheiro", "cam-galinheiro"),
        ("foto do portão", "cam-portao"),
        ("me manda uma imagem do galinheiro", "cam-galinheiro"),
        ("snapshot do galinheiro", "cam-galinheiro"),
        ("foto da impressora", "printer-p1s"),
        ("show me a picture of the printer", "printer-p1s"),
        ("tira uma foto da câmera do portão", "cam-portao"),
    ] {
        let r = parse(u);
        assert!(!r.escalate, "{u}");
        let i = r.intent.unwrap();
        assert_eq!(i.tool, "cameras", "{u}");
        assert!(matches(&i.args, &json!({"op": "snapshot", "camera": id})), "{u}");
    }
    assert_ne!(parse("foto do freezer").intent.map(|i| i.tool), Some("cameras"));
    assert_ne!(parse("qual a melhor foto de painel solar?").intent.map(|i| i.tool), Some("cameras"));
}

#[test]
fn solar_and_forecast_intents() {
    for (q, lang) in [
        ("quanto de energia eu produzi hoje?", Lang::Pt),
        ("quanta energia eu gerei hoje", Lang::Pt),
        ("quanto o solar gerou hoje?", Lang::Pt),
        ("qual foi a produção de hoje?", Lang::Pt),
        ("how much energy did I produce today?", Lang::En),
        ("how much energy did we generate today", Lang::En),
        ("how much solar did we make today?", Lang::En),
    ] {
        let p = parse(q);
        assert!(!p.escalate, "{q}");
        assert_eq!(p.lang, lang, "{q}");
        let i = p.intent.unwrap();
        assert_eq!(i.tool, "query_history", "{q}");
        assert!(matches(&i.args, &json!({"topic": "solar", "stat": "energy", "period": "today"})), "{q}");
    }
    assert_ne!(parse("quanto o solar está gerando agora?").intent.map(|i| i.tool), Some("query_history"));
    for (q, day) in [
        ("qual a previsão para amanhã?", "tomorrow"),
        ("quanto vou gerar amanhã?", "tomorrow"),
        ("vai chover amanhã?", "tomorrow"),
        ("previsão do tempo para depois de amanhã", "day_after"),
        ("what is the forecast for tomorrow?", "tomorrow"),
        ("will it be sunny tomorrow", "tomorrow"),
        ("qual a previsão de geração hoje?", "today"),
    ] {
        let p = parse(q);
        assert!(!p.escalate, "{q}");
        let i = p.intent.unwrap();
        assert_eq!(i.tool, "forecast", "{q}");
        assert_eq!(i.args["day"], json!(day), "{q}");
    }
}

#[test]
fn forecast_and_solar_answers() {
    let tz = "America/Sao_Paulo";
    let r = json!({"metric": "pv_power", "stat": "energy", "period": {"from": 0, "to": 1, "label": "today"}, "samples": 10, "unit": "kWh", "value": 8.2,
        "parts": [{"device": "Felicity", "kWh": 8.0}, {"device": "SRNE", "kWh": 0.2}], "expectedKwh": 17.4});
    assert_eq!(
        render_answer_at("query_history", &json!({}), &r, Lang::Pt, tz, 0),
        "Hoje, desde a meia-noite, os painéis produziram 8,2 kWh (Felicity 8 kWh, SRNE 0,2 kWh). A previsão para o dia era de 17,4 kWh."
    );
    assert_eq!(
        render_answer_at("query_history", &json!({}), &r, Lang::En, tz, 0),
        "Today, since midnight, the panels produced 8.2 kWh (Felicity 8 kWh, SRNE 0.2 kWh). The forecast for the day was 17.4 kWh."
    );
    let f = json!({"day": "tomorrow", "date": "2026-11-08", "solarKwh": 12.2, "rainProbMax": 100, "rainMm": 13.8, "weatherCode": 81, "cloudCover": 75, "tempMax": 24.6, "tempMin": 18.2});
    assert_eq!(
        render_answer_at("forecast", &json!({}), &f, Lang::Pt, tz, 0),
        "Amanhã a previsão é de gerar cerca de 12,2 kWh de solar. Tempo: pancadas de chuva, 100 % de chance de chuva (14 mm), 75 % de nuvens durante o dia, entre 18 e 25 °C."
    );
    assert_eq!(
        render_answer_at("forecast", &json!({}), &f, Lang::En, tz, 0),
        "Tomorrow the panels should make about 12.2 kWh. Weather: rain showers, 100% chance of rain (14 mm), 75% cloud cover in daylight, 18 to 25 °C."
    );
    let d = json!({"day": "day_after", "date": "2026-11-09", "rainProbMax": 10, "rainMm": 0, "weatherCode": 1, "cloudCover": 30, "tempMax": 31, "tempMin": 20});
    assert_eq!(
        render_answer_at("forecast", &json!({}), &d, Lang::Pt, tz, 0),
        "Depois de amanhã: sol com algumas nuvens, 10 % de chance de chuva, 30 % de nuvens durante o dia, entre 20 e 31 °C."
    );
    let none = json!({"day": "tomorrow", "date": "2026-11-08", "error": "forecast not available"});
    assert!(render_answer_at("forecast", &json!({}), &none, Lang::Pt, tz, 0).starts_with("Ainda não tenho a previsão"));
}

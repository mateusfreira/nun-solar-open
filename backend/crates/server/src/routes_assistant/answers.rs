//! Answer templates: tool result → one or two spoken sentences in the user's
//! language. Plain text (read aloud by TTS), no markdown.

use chrono::{TimeZone, Timelike};
use chrono_tz::Tz;
use serde_json::Value;

use super::intents::js_num;
use super::text::{t, Lang};
use super::topics::APPLIANCES;

pub fn fnum(v: &Value, k: &str) -> Option<f64> {
    v.get(k).and_then(Value::as_f64)
}
pub fn fstr<'a>(v: &'a Value, k: &str) -> Option<&'a str> {
    v.get(k).and_then(Value::as_str)
}
fn arr<'a>(v: &'a Value, k: &str) -> &'a [Value] {
    v.get(k).and_then(Value::as_array).map(Vec::as_slice).unwrap_or(&[])
}

/// JS `Number(n.toFixed(d))` printed, with a decimal comma in Portuguese.
pub fn num(n: f64, lang: Lang, digits: i32) -> String {
    let v = if digits == 0 {
        (n + 0.5).floor()
    } else {
        let m = 10f64.powi(digits);
        (n * m).round() / m
    };
    let s = js_num(if v == 0.0 { 0.0 } else { v });
    if lang == Lang::Pt {
        s.replacen('.', ",", 1)
    } else {
        s
    }
}

pub fn watts(w: f64, lang: Lang) -> String {
    let a = w.abs();
    if a >= 1000.0 {
        format!("{} kW", num(a / 1000.0, lang, 1))
    } else {
        format!("{} W", num(a, lang, 0))
    }
}

fn ago(ts: Option<f64>, lang: Lang, now: i64) -> String {
    let Some(ts) = ts.filter(|t| *t != 0.0) else { return String::new() };
    let min = ((now as f64 - ts) / 60_000.0 + 0.5).floor() as i64;
    if min < 2 {
        return String::new();
    }
    if min < 60 {
        return if lang == Lang::Pt { format!(" (há {min} min)") } else { format!(" ({min} min ago)") };
    }
    let h = (min as f64 / 60.0 + 0.5).floor() as i64;
    if lang == Lang::Pt {
        format!(" (há {h} h)")
    } else {
        format!(" ({h} h ago)")
    }
}

pub fn list(items: &[String], lang: Lang) -> String {
    if items.len() <= 1 {
        return items.join("");
    }
    format!("{} {} {}", items[..items.len() - 1].join(", "), t(lang, "e", "and"), items[items.len() - 1])
}

fn capitalize(s: &str) -> String {
    let mut c = s.chars();
    match c.next() {
        Some(f) => f.to_uppercase().collect::<String>() + c.as_str(),
        None => String::new(),
    }
}

fn tz_of(tz: &str) -> Tz {
    tz.parse().unwrap_or(chrono_tz::America::Sao_Paulo)
}

fn local(ts: i64, tz: &str) -> chrono::DateTime<Tz> {
    tz_of(tz).timestamp_millis_opt(ts).single().unwrap_or_else(|| tz_of(tz).timestamp_millis_opt(0).unwrap())
}

pub fn page_name(page: &str, lang: Lang) -> String {
    let (pt, en) = match page {
        "freira" => ("conversa com o Freira", "the Freira chat"),
        "energyflow" => ("Fluxo de energia", "Energy Flow"),
        "dashboard" => ("Dashboard", "Dashboard"),
        "central" => ("Painel central", "Central Dashboard"),
        "devicemap" => ("Mapa de dispositivos", "Device Map"),
        "floorplan" => ("Planta", "Floor Plan"),
        "house3d" => ("Casa 3D", "3D House"),
        "energy3d" => ("Energia 3D", "3D Energy"),
        "planner" => ("Planejador solar", "Solar Planner"),
        "sisteminha-dash" => ("Painel do Sisteminha", "Sisteminha Dashboard"),
        "sisteminha" => ("Sisteminha", "Sisteminha"),
        "sisteminha-cal" => ("Calendário do Sisteminha", "Sisteminha Calendar"),
        "sisteminha3d" => ("Mundo do Sisteminha", "Sisteminha World"),
        "devices" => ("Dispositivos", "Devices"),
        "library" => ("Biblioteca", "Library"),
        "cameras" => ("Câmeras", "Cameras"),
        "rentals" => ("Aluguéis", "Rentals"),
        "rules" => ("Automações", "Automation"),
        "events" => ("Eventos", "Events"),
        "settings" => ("Configurações", "Settings"),
        other => (other, other),
    };
    t(lang, pt, en).to_string()
}

fn mode_name(m: &str, lang: Lang) -> String {
    let (pt, en) = match m {
        "cool" => ("frio", "cool"),
        "auto" => ("automático", "auto"),
        "fan" => ("ventilação", "fan"),
        "dehumidify" => ("desumidificar", "dry"),
        "heat" => ("aquecimento", "heat"),
        other => (other, other),
    };
    t(lang, pt, en).to_string()
}

/// JS String(value) for a JSON value.
pub fn js_string(v: &Value) -> String {
    match v {
        Value::String(s) => s.clone(),
        Value::Number(n) => n.as_f64().map(js_num).unwrap_or_default(),
        Value::Null => "null".into(),
        Value::Bool(b) => b.to_string(),
        other => other.to_string(),
    }
}

fn js_number(v: Option<&Value>) -> f64 {
    match v {
        Some(Value::Number(n)) => n.as_f64().unwrap_or(f64::NAN),
        Some(Value::String(s)) => s.trim().parse().unwrap_or(f64::NAN),
        Some(Value::Bool(b)) => f64::from(u8::from(*b)),
        Some(Value::Null) => 0.0,
        _ => f64::NAN,
    }
}

fn num_or_nan(n: f64, lang: Lang) -> String {
    if n.is_nan() {
        "NaN".into()
    } else {
        num(n, lang, 0)
    }
}

fn device_command(r: &Value, lang: Lang) -> String {
    let name = r.get("device").and_then(|d| fstr(d, "name")).map(str::to_string).unwrap_or_else(|| t(lang, "o dispositivo", "the device").into());
    if r.get("ok").and_then(Value::as_bool) != Some(true) {
        let cands: Vec<String> = arr(r, "candidates").iter().filter_map(|c| fstr(c, "name")).map(str::to_string).collect();
        if !cands.is_empty() {
            return format!("{} {}?", t(lang, "Qual deles:", "Which one:"), list(&cands, lang));
        }
        return if lang == Lang::Pt {
            format!("Não consegui: {}.", fstr(r, "error").unwrap_or("erro"))
        } else {
            format!("That didn't work: {}.", fstr(r, "error").unwrap_or("error"))
        };
    }
    let dry = if r.get("dryRun").and_then(Value::as_bool) == Some(true) { t(lang, " (simulação, nada foi enviado)", " (dry run, nothing was sent)") } else { "" };
    let a = fstr(r, "action").unwrap_or("on");
    let value = r.get("value").filter(|v| !v.is_null());
    if matches!(a, "set_temp" | "temp_up" | "temp_down") {
        let v = num_or_nan(js_number(r.get("value")), lang);
        return if lang == Lang::Pt { format!("{name} ajustado para {v} °C{dry}.") } else { format!("{name} set to {v} °C{dry}.") };
    }
    if a == "mode" {
        let m = mode_name(&value.map(js_string).unwrap_or_else(|| "undefined".into()), lang);
        return if lang == Lang::Pt { format!("{name} no modo {m}{dry}.") } else { format!("{name} set to {m} mode{dry}.") };
    }
    if a == "on" && value.is_some() && r.get("device").and_then(|d| fstr(d, "type")) == Some("tcl_ac") {
        let v = num_or_nan(js_number(value), lang);
        return if lang == Lang::Pt { format!("Liguei {name} em {v} °C{dry}.") } else { format!("Turned on {name} at {v} °C{dry}.") };
    }
    let verb = match a {
        "on" => t(lang, "Liguei", "Turned on"),
        "off" => t(lang, "Desliguei", "Turned off"),
        "lock" => t(lang, "Tranquei", "Locked"),
        "unlock" => t(lang, "Destranquei", "Unlocked"),
        "pause" => t(lang, "Pausei", "Paused"),
        "resume" => t(lang, "Retomei", "Resumed"),
        "stop" => t(lang, "Cancelei a impressão em", "Stopped the print on"),
        "light_on" => t(lang, "Acendi a luz de", "Turned on the light of"),
        "light_off" => t(lang, "Apaguei a luz de", "Turned off the light of"),
        _ => t(lang, "Feito:", "Done:"),
    };
    format!("{verb} {name}{dry}.")
}

fn mv<'a>(r: &'a Value, m: &str) -> Option<&'a Value> {
    r.get("values").and_then(|v| v.get(m))
}
fn val(r: &Value, m: &str) -> Option<f64> {
    mv(r, m).and_then(|x| fnum(x, "value"))
}

fn joined(parts: Vec<Option<String>>, sep: &str) -> String {
    parts.into_iter().flatten().collect::<Vec<_>>().join(sep)
}

fn topic_answer(r: &Value, lang: Lang, now: i64) -> String {
    let v = |m: &str| val(r, m);
    let dev = r.get("device").and_then(|d| fstr(d, "name"));
    let pt = lang == Lang::Pt;
    match fstr(r, "topic").unwrap_or("") {
        "battery" => {
            let Some(soc) = v("battery_soc") else { return t(lang, "Não tenho leitura da bateria agora.", "I don't have a battery reading right now.").into() };
            let flow = match v("battery_power") {
                Some(p) if p.abs() >= 20.0 => {
                    if p > 0.0 {
                        format!("{}{}", t(lang, ", carregando ", ", charging "), watts(p, lang))
                    } else {
                        format!("{}{}", t(lang, ", descarregando ", ", discharging "), watts(p, lang))
                    }
                }
                _ => t(lang, ", estável", ", idle").into(),
            };
            let who = dev.map(|d| format!(" ({d})")).unwrap_or_default();
            if pt {
                format!("Bateria em {} %{flow}{who}.", num(soc, lang, 0))
            } else {
                format!("Battery at {}%{flow}{who}.", num(soc, lang, 0))
            }
        }
        "solar" => {
            let Some(pv) = v("pv_power") else { return t(lang, "Sem leitura do solar agora.", "No solar reading right now.").into() };
            let td = v("generation_today_wh").map(|w| format!(", {} kWh {}", num(w / 1000.0, lang, 1), t(lang, "hoje", "today"))).unwrap_or_default();
            if pt {
                format!("O solar está gerando {}{td}.", watts(pv, lang))
            } else {
                format!("Solar is producing {}{td}.", watts(pv, lang))
            }
        }
        "consumption" => {
            let Some(out) = v("ac_output_power") else { return t(lang, "Sem leitura de consumo agora.", "No consumption reading right now.").into() };
            let pct = v("load_percent");
            if pt {
                format!("A casa está consumindo {}{}.", watts(out, lang), pct.map(|p| format!(" ({} % da carga do inversor)", num(p, lang, 0))).unwrap_or_default())
            } else {
                format!("The house is using {}{}.", watts(out, lang), pct.map(|p| format!(" ({}% inverter load)", num(p, lang, 0))).unwrap_or_default())
            }
        }
        "inverter_temp" => {
            let all = r.get("all");
            let stage_all = all.map(|a| arr(a, "inverter_stage_temperature")).unwrap_or(&[]);
            let lines = if !stage_all.is_empty() { stage_all } else { all.map(|a| arr(a, "inverter_temperature")).unwrap_or(&[]) };
            let stage = v("inverter_stage_temperature");
            let inv = v("inverter_temperature");
            if stage.is_none() && inv.is_none() {
                return t(lang, "Não tenho a temperatura do inversor agora.", "I don't have the inverter temperature right now.").into();
            }
            if lines.len() > 1 {
                let parts: Vec<String> = lines
                    .iter()
                    .enumerate()
                    .map(|(i, x)| format!("{} {}: {} °C", t(lang, "inversor", "inverter"), i + 1, num(fnum(x, "value").unwrap_or(0.0), lang, 0)))
                    .collect();
                return format!("{} — {}.", t(lang, "Estágio de potência", "Power stage"), list(&parts, lang));
            }
            let tv = stage.or(inv).unwrap_or(0.0);
            let hot = if tv >= 70.0 { t(lang, " Está quente, de olho.", " That is hot, keep an eye on it.") } else { "" };
            if pt {
                format!("Inversor a {} °C no estágio de potência.{hot}", num(tv, lang, 0))
            } else {
                format!("Inverter power stage at {} °C.{hot}", num(tv, lang, 0))
            }
        }
        "water_level" => {
            let Some(lvl) = v("water_level") else { return t(lang, "Sem leitura do nível da água.", "No water level reading.").into() };
            let a = ago(mv(r, "water_level").and_then(|x| fnum(x, "ts")), lang, now);
            if pt {
                format!("Caixa d'água em {} %{a}.", num(lvl, lang, 0))
            } else {
                format!("Water tank at {}%{a}.", num(lvl, lang, 0))
            }
        }
        "water_quality" => {
            let (ph, tw) = (v("water_ph"), v("water_temperature"));
            if ph.is_none() && tw.is_none() {
                return t(lang, "Sem leitura da qualidade da água.", "No water quality reading.").into();
            }
            let body = joined(vec![ph.map(|p| format!("pH {}", num(p, lang, 1))), tw.map(|x| format!("{} °C", num(x, lang, 0)))], ", ");
            format!("{}: {body}.", t(lang, "Água", "Water"))
        }
        "car" => {
            let (soc, range, locked) = (v("car_soc"), v("car_range"), v("car_locked"));
            if soc.is_none() && range.is_none() && locked.is_none() {
                return t(lang, "Sem dados do carro agora.", "No car data right now.").into();
            }
            let lock_txt = match locked {
                None => "",
                Some(l) if l == 1.0 => t(lang, ", trancado", ", locked"),
                Some(_) => t(lang, ", destrancado", ", unlocked"),
            };
            let body = if pt {
                joined(vec![soc.map(|s| format!("{} % de bateria", num(s, lang, 0))), range.map(|x| format!("{} km de autonomia", num(x, lang, 0)))], ", ")
            } else {
                joined(vec![soc.map(|s| format!("{}% battery", num(s, lang, 0))), range.map(|x| format!("{} km range", num(x, lang, 0)))], ", ")
            };
            format!("{}: {body}{lock_txt}.", dev.unwrap_or(t(lang, "Carro", "Car")))
        }
        "ac" | "printer" => {
            let lines = arr(r, "devices");
            if lines.is_empty() {
                return if fstr(r, "topic") == Some("ac") {
                    t(lang, "Não achei nenhum ar-condicionado.", "I couldn't find an air conditioner.").into()
                } else {
                    t(lang, "Não achei a impressora.", "I couldn't find the printer.").into()
                };
            }
            status_lines(lines, lang)
        }
        "weather" => {
            let (tv, rain, clouds) = (v("temperature"), v("rain_prob_next_6h"), v("cloud_cover"));
            if tv.is_none() && rain.is_none() {
                return t(lang, "Sem dados do tempo agora.", "No weather data right now.").into();
            }
            let s = if pt {
                joined(
                    vec![
                        tv.map(|x| format!("Lá fora está {} °C", num(x, lang, 0))),
                        rain.map(|x| format!("chance de chuva de {} % nas próximas 6 h", num(x, lang, 0))),
                        clouds.map(|x| format!("{} % de nuvens", num(x, lang, 0))),
                    ],
                    ", ",
                )
            } else {
                joined(
                    vec![
                        tv.map(|x| format!("It's {} °C outside", num(x, lang, 0))),
                        rain.map(|x| format!("{}% chance of rain in the next 6 h", num(x, lang, 0))),
                        clouds.map(|x| format!("{}% cloud cover", num(x, lang, 0))),
                    ],
                    ", ",
                )
            };
            format!("{s}.")
        }
        "grid" => {
            let (p, volt) = (v("grid_input_power"), v("grid_voltage"));
            if p.is_none() && volt.is_none() {
                return t(lang, "Sem leitura da rede.", "No grid reading.").into();
            }
            if volt.map_or(false, |x| x < 50.0) {
                return t(lang, "A rede está desligada (sem tensão).", "The grid is down (no voltage).").into();
            }
            let body = joined(vec![volt.map(|x| format!("{} V", num(x, lang, 0))), p.map(|x| format!("{} {}", t(lang, "puxando", "drawing"), watts(x, lang)))], ", ");
            format!("{}: {body}.", t(lang, "Rede", "Grid"))
        }
        _ => device_lines(r, lang),
    }
}

/// Status texts come from device_status() in English; translate the common words.
pub fn localize_status(text: &str, lang: Lang) -> String {
    if lang == Lang::En {
        return text.to_string();
    }
    use std::sync::OnceLock;
    static RULES: OnceLock<Vec<(regex::Regex, &'static str)>> = OnceLock::new();
    let rules = RULES.get_or_init(|| {
        [
            (r"\bNo data\b", "sem dados"),
            (r"\bOffline\b", "offline"),
            (r"\bOnline\b", "online"),
            (r"\beggs\b", "ovos"),
            (r"\broom\b", "ambiente"),
            (r"\bOff\b", "desligado"),
            (r"\bOn\b", "ligado"),
            (r"\bCool\b", "frio"),
            (r"\bAuto\b", "automático"),
            (r"\bDry\b", "seco"),
            (r"\bFan\b", "ventilação"),
            (r"\bHeat\b", "aquecimento"),
            (r"\bPrinting\b", "imprimindo"),
            (r"\bPreparing\b", "preparando"),
            (r"\bPaused at\b", "pausada em"),
            (r"\bPaused\b", "pausada"),
            (r"\bFinished\b", "concluída"),
            (r"\bFailed\b", "falhou"),
            (r"\bIdle\b", "ociosa"),
            (r"\bmin left\b", "min restantes"),
            (r"\bh (\d+) left\b", "h $1 restantes"),
            (r"\blayer\b", "camada"),
            (r"\bnozzle\b", "bico"),
            (r"\bLoad on\b", "carga ligada"),
            (r"\bLoad off\b", "carga desligada"),
            (r"\bstage\b", "estágio"),
            (r"\bLevel\b", "nível"),
            (r"\(last report (\d+) (min|h) ago\)", "(última leitura há $1 $2)"),
        ]
        .into_iter()
        .map(|(p, r)| (regex::Regex::new(p).expect("regex"), r))
        .collect()
    });
    let mut s = text.to_string();
    for (re, rep) in rules {
        s = re.replace_all(&s, *rep).into_owned();
    }
    s
}

fn status_lines(lines: &[Value], lang: Lang) -> String {
    lines
        .iter()
        .map(|d| format!("{}: {}", fstr(d, "name").unwrap_or(""), localize_status(fstr(d, "text").unwrap_or(""), lang)))
        .collect::<Vec<_>>()
        .join(". ")
        + "."
}

fn device_lines(r: &Value, lang: Lang) -> String {
    let lines = arr(r, "devices");
    if lines.is_empty() {
        return t(lang, "Não encontrei dados.", "No data found.").into();
    }
    status_lines(lines, lang)
}

fn couldnt(lang: Lang, e: &str) -> String {
    if lang == Lang::Pt {
        format!("Não consegui: {e}.")
    } else {
        format!("Couldn't do that: {e}.")
    }
}

fn state_answer(r: &Value, lang: Lang, now: i64) -> String {
    if let Some(e) = fstr(r, "error") {
        return couldnt(lang, e);
    }
    let scope = fstr(r, "scope").unwrap_or("");
    let values_empty = r.get("values").and_then(Value::as_object).map_or(true, |m| m.is_empty());
    if scope == "topic" {
        if r.get("device").is_some() && arr(r, "devices").len() == 1 && values_empty {
            return device_lines(r, lang);
        }
        return topic_answer(r, lang, now);
    }
    if scope == "device" {
        return device_lines(r, lang);
    }
    let pt = lang == Lang::Pt;
    if scope == "events" {
        let c = r.get("counts").cloned().unwrap_or(Value::Null);
        let cnt = |k: &str| c.get(k).and_then(Value::as_i64).unwrap_or(0);
        let mut parts: Vec<String> = vec![];
        let label = if r.get("period").and_then(|p| fstr(p, "label")) == Some("overnight") { t(lang, "Durante a noite", "Overnight") } else { t(lang, "No período", "In that period") };
        let add = |parts: &mut Vec<String>, n: i64, ptf: &str, enf: &str| {
            if n > 0 {
                parts.push(format!("{n} {}", t(lang, ptf, enf)));
            }
        };
        add(&mut parts, cnt("rule_triggered"), "automação(ões) disparou(aram)", "automation(s) fired");
        add(&mut parts, cnt("camera_event"), "evento(s) de câmera", "camera event(s)");
        add(&mut parts, cnt("device_offline"), "dispositivo(s) ficou(aram) offline", "device(s) went offline");
        add(&mut parts, cnt("action_executed"), "comando(s) executado(s)", "command(s) ran");
        add(&mut parts, cnt("action_failed"), "falha(s) de comando", "failed command(s)");
        let b = r.get("battery");
        let bat = match b.map(|b| (fnum(b, "first"), fnum(b, "last"), fnum(b, "min"))) {
            Some((Some(first), Some(last), min)) => {
                let lo = num(min.unwrap_or(last), lang, 0);
                if pt {
                    format!(" A bateria foi de {} % para {} % (mínimo {lo} %).", num(first, lang, 0), num(last, lang, 0))
                } else {
                    format!(" Battery went from {}% to {}% (low {lo}%).", num(first, lang, 0), num(last, lang, 0))
                }
            }
            _ => String::new(),
        };
        let notable: Vec<&str> = arr(r, "events")
            .iter()
            .filter(|e| matches!(fstr(e, "type"), Some("rule_triggered" | "device_offline" | "action_failed")))
            .take(3)
            .filter_map(|e| fstr(e, "message"))
            .collect();
        let extra = if notable.is_empty() { String::new() } else { format!(" {}: {}.", t(lang, "Destaques", "Highlights"), notable.join("; ")) };
        if parts.is_empty() {
            return format!("{label}: {}{bat}", t(lang, "nada fora do normal.", "nothing unusual."));
        }
        return format!("{label}: {}.{bat}{extra}", list(&parts, lang));
    }
    if scope == "alerts" {
        let a: Vec<&str> = arr(r, "alerts").iter().filter_map(Value::as_str).collect();
        if a.is_empty() {
            return t(lang, "Nenhum alerta ativo.", "No active alerts.").into();
        }
        let shown = a.iter().take(4).copied().collect::<Vec<_>>().join("; ");
        return format!("{} {}: {shown}.", a.len(), t(lang, "alerta(s)", "alert(s)"));
    }
    let mut parts: Vec<String> = vec![];
    let v = |m: &str| val(r, m);
    if scope == "all" || scope == "energy" {
        if let Some(x) = v("battery_soc") {
            parts.push(if pt { format!("bateria {} %", num(x, lang, 0)) } else { format!("battery {}%", num(x, lang, 0)) });
        }
        if let Some(x) = v("pv_power") {
            parts.push(format!("solar {}", watts(x, lang)));
        }
        if let Some(x) = v("ac_output_power") {
            parts.push(format!("{} {}", t(lang, "consumo", "load"), watts(x, lang)));
        }
    }
    if scope == "all" {
        if let Some(x) = v("water_level") {
            parts.push(if pt { format!("caixa d'água {} %", num(x, lang, 0)) } else { format!("water tank {}%", num(x, lang, 0)) });
        }
        if let Some(x) = v("car_soc") {
            parts.push(if pt { format!("carro {} %", num(x, lang, 0)) } else { format!("car {}%", num(x, lang, 0)) });
        }
        let on: Vec<String> = arr(r, "devices")
            .iter()
            .filter(|d| fstr(d, "status") == Some("on") && fstr(d, "type").map_or(false, |ty| ty == "tcl_ac" || ty.starts_with("tuya_")))
            .filter_map(|d| fstr(d, "name").map(str::to_string))
            .collect();
        if !on.is_empty() {
            parts.push(format!("{}: {}", t(lang, "ligados", "on"), list(&on[..on.len().min(5)], lang)));
        }
        let a = arr(r, "alerts").len();
        parts.push(if a > 0 { format!("{a} {}", t(lang, "alerta(s)", "alert(s)")) } else { t(lang, "sem alertas", "no alerts").into() });
        return capitalize(&parts.join(", ")) + ".";
    }
    if !parts.is_empty() {
        return capitalize(&parts.join(", ")) + ".";
    }
    device_lines(r, lang)
}

fn period_name(label: &str, lang: Lang) -> &'static str {
    match label {
        "now" => t(lang, "agora", "now"),
        "yesterday" => t(lang, "ontem", "yesterday"),
        "overnight" => t(lang, "durante a noite", "overnight"),
        "24h" => t(lang, "nas últimas 24 h", "in the last 24 h"),
        "7d" => t(lang, "nos últimos 7 dias", "in the last 7 days"),
        _ => t(lang, "hoje", "today"),
    }
}

fn metric_spoken(metric: &str, lang: Lang) -> String {
    let p = match metric {
        "battery_soc" => ("bateria", "battery"),
        "pv_power" => ("solar", "solar"),
        "ac_output_power" => ("consumo", "load"),
        "inverter_stage_temperature" | "inverter_temperature" => ("temperatura do inversor", "inverter temperature"),
        "water_level" => ("nível da caixa d'água", "water level"),
        "car_soc" => ("bateria do carro", "car battery"),
        "temperature" => ("temperatura externa", "outside temperature"),
        "ac_room_temp" => ("temperatura ambiente", "room temperature"),
        "grid_input_power" => ("rede", "grid"),
        other => (other, other),
    };
    t(lang, p.0, p.1).to_string()
}

fn fmt_metric(metric: &str, value: f64, unit: Option<&str>, lang: Lang) -> String {
    if unit == Some("W") || metric.contains("power") {
        return watts(value, lang);
    }
    if unit == Some("%") || metric.contains("soc") || metric.contains("level") || metric.contains("percent") {
        return format!("{} %", num(value, lang, 0));
    }
    if metric.contains("temp") {
        return format!("{} °C", num(value, lang, 0));
    }
    format!("{}{}", num(value, lang, 1), unit.map(|u| format!(" {u}")).unwrap_or_default())
}

fn time_at(ts: Option<f64>, lang: Lang, tz: &str) -> String {
    let Some(ts) = ts.filter(|t| *t != 0.0) else { return String::new() };
    let d = local(ts as i64, tz);
    format!("{} {:02}:{:02}", t(lang, " às", " at"), d.hour(), d.minute())
}

fn history_answer(r: &Value, lang: Lang, tz: &str) -> String {
    let label = r.get("period").and_then(|p| fstr(p, "label")).unwrap_or("today");
    let when = period_name(label, lang);
    if let Some(e) = fstr(r, "error") {
        return couldnt(lang, e);
    }
    let value = fnum(r, "value");
    let metric = fstr(r, "metric").unwrap_or("");
    let stat = fstr(r, "stat").unwrap_or("");
    if stat == "energy" {
        let Some(value) = value else { return format!("{} {when}.", t(lang, "Sem dados de energia", "No energy data")) };
        if metric != "pv_power" {
            return format!("{} {} kWh {when}.", t(lang, "A casa consumiu", "The house used"), num(value, lang, 1));
        }
        let kwh = format!("{} kWh", num(value, lang, 1));
        let head = match label {
            "today" => {
                if lang == Lang::Pt {
                    format!("Hoje, desde a meia-noite, os painéis produziram {kwh}")
                } else {
                    format!("Today, since midnight, the panels produced {kwh}")
                }
            }
            "yesterday" => {
                if lang == Lang::Pt {
                    format!("Ontem os painéis produziram {kwh} no dia todo")
                } else {
                    format!("Yesterday the panels produced {kwh} over the whole day")
                }
            }
            _ => {
                if lang == Lang::Pt {
                    format!("Os painéis produziram {kwh} {when}")
                } else {
                    format!("The panels produced {kwh} {when}")
                }
            }
        };
        let shares: Vec<String> = arr(r, "parts")
            .iter()
            .filter(|p| fnum(p, "kWh").unwrap_or(0.0) >= 0.05)
            .map(|p| format!("{} {} kWh", fstr(p, "device").unwrap_or(""), num(fnum(p, "kWh").unwrap_or(0.0), lang, 1)))
            .collect();
        let split = if shares.len() > 1 { format!(" ({})", shares.join(", ")) } else { String::new() };
        let expected = match (label, fnum(r, "expectedKwh")) {
            ("today", Some(x)) => {
                if lang == Lang::Pt {
                    format!(" A previsão para o dia era de {} kWh.", num(x, lang, 1))
                } else {
                    format!(" The forecast for the day was {} kWh.", num(x, lang, 1))
                }
            }
            _ => String::new(),
        };
        return format!("{head}{split}.{expected}");
    }
    let samples = fnum(r, "samples").unwrap_or(0.0);
    let Some(value) = value.filter(|_| samples != 0.0) else { return format!("{} {when}.", t(lang, "Sem leituras", "No readings")) };
    let name = metric_spoken(metric, lang);
    let stat_name = match stat {
        "max" => t(lang, "máxima", "max").to_string(),
        "min" => t(lang, "mínima", "min").to_string(),
        "avg" => t(lang, "média", "average").to_string(),
        "now" => t(lang, "atual", "current").to_string(),
        other => other.to_string(),
    };
    let v = fmt_metric(metric, value, fstr(r, "unit"), lang);
    let at = if stat != "avg" { time_at(fnum(r, "at"), lang, tz) } else { String::new() };
    format!("{} {stat_name} {when}: {v}{at}.", capitalize(&name))
}

fn sky(code: Option<f64>, lang: Lang) -> Option<&'static str> {
    let c = code?;
    let (pt, en) = if c == 0.0 {
        ("céu limpo", "clear sky")
    } else if c <= 2.0 {
        ("sol com algumas nuvens", "sun with some clouds")
    } else if c == 3.0 {
        ("nublado", "overcast")
    } else if c <= 48.0 {
        ("neblina", "fog")
    } else if c <= 57.0 {
        ("garoa", "drizzle")
    } else if c <= 67.0 {
        ("chuva", "rain")
    } else if c <= 77.0 {
        ("neve", "snow")
    } else if c <= 82.0 {
        ("pancadas de chuva", "rain showers")
    } else {
        ("tempestade", "thunderstorms")
    };
    Some(t(lang, pt, en))
}

fn forecast_answer(r: &Value, lang: Lang) -> String {
    let day = match fstr(r, "day") {
        Some("today") => t(lang, "Hoje", "Today"),
        Some("tomorrow") => t(lang, "Amanhã", "Tomorrow"),
        Some("day_after") => t(lang, "Depois de amanhã", "The day after tomorrow"),
        _ => "undefined",
    };
    let solar = fnum(r, "solarKwh");
    let rain_p = fnum(r, "rainProbMax");
    if r.get("error").map_or(false, |e| !e.is_null()) && solar.is_none() && rain_p.is_none() {
        return t(lang, "Ainda não tenho a previsão para esse dia (ela é atualizada algumas vezes por dia).", "I don't have the forecast for that day yet (it updates a few times a day).").into();
    }
    let pt = lang == Lang::Pt;
    let mut parts: Vec<String> = vec![];
    if let Some(s) = solar {
        parts.push(if pt { format!("{day} a previsão é de gerar cerca de {} kWh de solar", num(s, lang, 1)) } else { format!("{day} the panels should make about {} kWh", num(s, lang, 1)) });
    }
    let mut weather: Vec<String> = vec![];
    if let Some(s) = sky(fnum(r, "weatherCode"), lang) {
        weather.push(s.into());
    }
    if let Some(p) = rain_p {
        let mm = fnum(r, "rainMm").filter(|m| *m >= 1.0).map(|m| format!(" ({} mm)", num(m, lang, if m < 10.0 { 1 } else { 0 }))).unwrap_or_default();
        weather.push(if pt { format!("{} % de chance de chuva{mm}", num(p, lang, 0)) } else { format!("{}% chance of rain{mm}", num(p, lang, 0)) });
    }
    if let Some(c) = fnum(r, "cloudCover") {
        weather.push(if pt { format!("{} % de nuvens durante o dia", num(c, lang, 0)) } else { format!("{}% cloud cover in daylight", num(c, lang, 0)) });
    }
    if let Some(mx) = fnum(r, "tempMax") {
        weather.push(match fnum(r, "tempMin") {
            Some(mn) => {
                if pt {
                    format!("entre {} e {} °C", num(mn, lang, 0), num(mx, lang, 0))
                } else {
                    format!("{} to {} °C", num(mn, lang, 0), num(mx, lang, 0))
                }
            }
            None => {
                if pt {
                    format!("máxima de {} °C", num(mx, lang, 0))
                } else {
                    format!("high of {} °C", num(mx, lang, 0))
                }
            }
        });
    }
    if !weather.is_empty() {
        let w = weather.join(", ");
        parts.push(if !parts.is_empty() { format!("{}: {w}", t(lang, "Tempo", "Weather")) } else { format!("{day}: {w}") });
    }
    if parts.is_empty() {
        return t(lang, "Ainda não tenho a previsão para esse dia.", "I don't have the forecast for that day yet.").into();
    }
    format!("{}.", parts.join(". "))
}

fn library_answer(r: &Value, lang: Lang) -> String {
    if let Some(e) = fstr(r, "error") {
        return if lang == Lang::Pt { format!("A biblioteca não respondeu: {e}.") } else { format!("The library failed: {e}.") };
    }
    let hits = arr(r, "hits");
    let code = fstr(r, "code");
    let codes: Vec<&Value> = hits.iter().filter(|h| h.get("codeTableEntry").map_or(false, |c| !c.is_null())).collect();
    if !codes.is_empty() {
        return codes
            .iter()
            .take(2)
            .map(|h| {
                let c = &h["codeTableEntry"];
                let src = joined(
                    vec![fstr(h, "manual").or_else(|| fstr(h, "equipment")).map(str::to_string), fnum(h, "page").filter(|p| *p != 0.0).map(|p| format!("p. {}", js_num(p)))],
                    ", ",
                );
                let kind = if fstr(c, "kind") == Some("warning") { t(lang, "Aviso", "Warning") } else { t(lang, "Código", "Code") };
                let mut parts = vec![format!(
                    "{kind} {}{}: {}",
                    fstr(c, "code").unwrap_or(""),
                    if src.is_empty() { String::new() } else { format!(" ({src})") },
                    fstr(c, "meaning").unwrap_or("?")
                )];
                if let Some(cause) = fstr(c, "cause").filter(|s| !s.is_empty()) {
                    parts.push(format!("{}: {cause}", t(lang, "Causa", "Cause")));
                }
                if let Some(action) = fstr(c, "action").filter(|s| !s.is_empty()) {
                    parts.push(format!("{}: {action}", t(lang, "O que fazer", "What to do")));
                }
                parts.join(". ").replace("..", ".") + "."
            })
            .collect::<Vec<_>>()
            .join(" ");
    }
    if let Some(h) = hits.first() {
        let text = fstr(h, "text").unwrap_or("").split_whitespace().collect::<Vec<_>>().join(" ");
        let snippet: String = text.chars().take(260).collect();
        let manual = fstr(h, "manual").or_else(|| fstr(h, "equipment")).unwrap_or("manual");
        let page = fnum(h, "page").map(js_num).unwrap_or_else(|| "?".into());
        return if lang == Lang::Pt {
            format!("Não achei {} na tabela de códigos; o trecho mais próximo ({manual}, p. {page}): {snippet}…", code.map(|c| format!("o código {c}")).unwrap_or_else(|| "isso".into()))
        } else {
            format!("I didn't find {} in a code table; closest passage ({manual}, p. {page}): {snippet}…", code.map(|c| format!("code {c}")).unwrap_or_else(|| "that".into()))
        };
    }
    if lang == Lang::Pt {
        format!("Não encontrei {} nos manuais da biblioteca.", code.map(|c| format!("o código {c}")).unwrap_or_else(|| "isso".into()))
    } else {
        format!("I couldn't find {} in the library's manuals.", code.map(|c| format!("code {c}")).unwrap_or_else(|| "that".into()))
    }
}

fn cameras_answer(r: &Value, lang: Lang, args: &Value, tz: &str) -> String {
    if let Some(e) = fstr(r, "error") {
        return couldnt(lang, e);
    }
    let pt = lang == Lang::Pt;
    match fstr(r, "op") {
        Some("count") => {
            let c = arr(r, "counts");
            if c.is_empty() {
                return t(lang, "Nenhuma câmera está contando ovos.", "No camera is counting eggs.").into();
            }
            let when = period_name(&args.get("period").map(js_string).unwrap_or_else(|| "today".into()), lang);
            c.iter()
                .map(|x| {
                    let device = fstr(x, "device").unwrap_or("");
                    let Some(value) = fnum(x, "value") else {
                        return if pt { format!("{device}: sem contagem ainda.") } else { format!("{device}: no count yet.") };
                    };
                    let max = fnum(x, "max").filter(|m| *m != value).map(|m| if pt { format!(" (máximo {when}: {})", js_num(m)) } else { format!(" (max {when}: {})", js_num(m)) }).unwrap_or_default();
                    let at = time_at(fnum(x, "at"), lang, tz);
                    let vs = js_num(value);
                    if pt {
                        format!("{device}: {vs} {} na última contagem{at}{max}.", if value == 1.0 { "ovo" } else { "ovos" })
                    } else {
                        format!("{device}: {vs} {} at the last count{at}{max}.", if value == 1.0 { "egg" } else { "eggs" })
                    }
                })
                .collect::<Vec<_>>()
                .join(" ")
        }
        Some("events") => {
            let e = arr(r, "events");
            let Some(first) = e.first() else { return t(lang, "Nenhum movimento registrado.", "No motion recorded.").into() };
            let at = time_at(fnum(first, "ts"), lang, tz);
            let msg = fstr(first, "message").unwrap_or("");
            if pt {
                format!("{} evento(s) de câmera; o último: {msg}{at}.", e.len())
            } else {
                format!("{} camera event(s); latest: {msg}{at}.", e.len())
            }
        }
        Some("snapshot") => {
            let name = r.get("device").and_then(|d| fstr(d, "name"));
            if pt {
                format!("Aqui está {}.", name.unwrap_or("a câmera"))
            } else {
                format!("Here is {}.", name.unwrap_or("the camera"))
            }
        }
        _ => format!("{} {}.", arr(r, "cameras").len(), t(lang, "câmera(s)", "camera(s)")),
    }
}

fn rules_answer(r: &Value, lang: Lang) -> String {
    if let Some(e) = fstr(r, "error") {
        return couldnt(lang, e);
    }
    let rule = r.get("rule");
    let name = rule.and_then(|x| fstr(x, "name")).unwrap_or("");
    let pt = lang == Lang::Pt;
    let ok = r.get("ok").and_then(Value::as_bool) == Some(true);
    match fstr(r, "op").unwrap_or("") {
        "list" => {
            let rs = arr(r, "rules");
            if rs.is_empty() {
                return t(lang, "Nenhuma automação.", "No automations.").into();
            }
            let on = rs.iter().filter(|x| x.get("enabled").and_then(Value::as_bool) == Some(true)).count();
            let names: Vec<String> = rs
                .iter()
                .take(6)
                .map(|x| {
                    let en = x.get("enabled").and_then(Value::as_bool) == Some(true);
                    format!("{}{}", fstr(x, "name").unwrap_or(""), if en { "" } else { t(lang, " (desativada)", " (disabled)") })
                })
                .collect();
            if pt {
                format!("{} automação(ões), {on} ativa(s): {}.", rs.len(), list(&names, lang))
            } else {
                format!("{} automation(s), {on} enabled: {}.", rs.len(), list(&names, lang))
            }
        }
        "enable" => if pt { format!("Automação \"{name}\" ativada.") } else { format!("Automation \"{name}\" enabled.") },
        "disable" => if pt { format!("Automação \"{name}\" desativada.") } else { format!("Automation \"{name}\" disabled.") },
        "delete" => if pt { format!("Automação \"{name}\" apagada.") } else { format!("Automation \"{name}\" deleted.") },
        "explain" => {
            let summary = rule.and_then(|x| fstr(x, "summary")).unwrap_or("");
            let off = if rule.and_then(|x| x.get("enabled")).and_then(Value::as_bool) == Some(false) { t(lang, " (desativada)", " (disabled)") } else { "" };
            format!("{name}: {summary}{off}.")
        }
        "test" => {
            if ok {
                if pt { format!("A condição de \"{name}\" é verdadeira agora.") } else { format!("\"{name}\" condition is true right now.") }
            } else if pt {
                format!("A condição de \"{name}\" é falsa agora.")
            } else {
                format!("\"{name}\" condition is false right now.")
            }
        }
        "trigger" => {
            let dry = if r.get("dryRun").and_then(Value::as_bool) == Some(true) { t(lang, " (simulação)", " (dry run)") } else { "" };
            if ok {
                if pt { format!("Automação \"{name}\" executada{dry}.") } else { format!("Automation \"{name}\" ran{dry}.") }
            } else {
                let errs: Vec<String> = arr(r, "results")
                    .iter()
                    .filter(|x| x.get("ok").and_then(Value::as_bool) != Some(true))
                    .map(|x| fstr(x, "error").unwrap_or("").to_string())
                    .collect();
                if pt {
                    format!("Automação \"{name}\" falhou: {}.", errs.join("; "))
                } else {
                    format!("Automation \"{name}\" failed: {}.", errs.join("; "))
                }
            }
        }
        _ => t(lang, "Feito.", "Done.").into(),
    }
}

fn sisteminha_answer(r: &Value, lang: Lang) -> String {
    if let Some(e) = fstr(r, "error") {
        return format!("Sisteminha: {e}.");
    }
    // The open backend has no Sisteminha data source: the tool always answers with an error.
    t(lang, "Feito.", "Done.").into()
}

fn rentals_answer(r: &Value, lang: Lang) -> String {
    if let Some(e) = fstr(r, "error") {
        return if lang == Lang::Pt { format!("Aluguéis: {e}.") } else { format!("Rentals: {e}.") };
    }
    // The open backend has no rentals data source: the tool always answers with an error.
    t(lang, "Nenhum imóvel cadastrado.", "No rental properties.").into()
}

pub fn hours_text(h: f64, lang: Lang) -> String {
    if h < 1.0 {
        return format!("{} min", ((h * 60.0 + 0.5).floor() as i64).max(1));
    }
    format!("{} h", num(h, lang, if h < 3.0 { 1 } else { 0 }))
}

fn clock(ts: i64, lang: Lang, now: i64, tz: &str) -> String {
    let d = local(ts, tz);
    let same_day = d.date_naive() == local(now, tz).date_naive();
    let hh = format!("{:02}h", d.hour());
    match (same_day, lang) {
        (true, Lang::Pt) => format!("hoje às {hh}"),
        (true, Lang::En) => format!("today at {hh}"),
        (false, Lang::Pt) => format!("amanhã às {hh}"),
        (false, Lang::En) => format!("tomorrow at {hh}"),
    }
}

fn load_name(l: &Value, lang: Lang) -> String {
    let name = fstr(l, "name").unwrap_or("");
    if l.get("deviceId").and_then(Value::as_str).map_or(false, |s| !s.is_empty()) {
        return name.into();
    }
    match APPLIANCES.iter().find(|a| a.en == name || a.pt == name) {
        Some(a) => t(lang, a.pt, a.en).into(),
        None => name.into(),
    }
}

fn load_watts(l: &Value, lang: Lang) -> String {
    let w = watts(fnum(l, "watts").unwrap_or(0.0), lang);
    if fstr(l, "source") == Some("typical") {
        format!("~{w}")
    } else {
        w
    }
}

fn runtime_answer(r: &Value, lang: Lang) -> String {
    let soc_v = fnum(r, "socPct");
    if fstr(r, "error").is_some() || fnum(r, "usableWh").is_none() || soc_v.is_none() {
        return if lang == Lang::Pt {
            format!("Não consigo calcular a autonomia: {}.", fstr(r, "error").unwrap_or("sem dados da bateria"))
        } else {
            format!("I can't work out the runtime: {}.", fstr(r, "error").unwrap_or("no battery data"))
        };
    }
    let soc = num(soc_v.unwrap_or(0.0), lang, 0);
    let sun = if fnum(r, "surplusW").map_or(false, |s| s > 50.0) {
        t(lang, " Agora o solar cobre a casa e ainda carrega a bateria.", " Right now solar covers the house and is charging the battery.")
    } else {
        ""
    };
    let load = r.get("load").filter(|l| l.is_object());
    let already_on = load.map_or(false, |l| l.get("alreadyOn").and_then(Value::as_bool) == Some(true));
    let runtime_h = fnum(r, "runtimeH");
    if let Some(l) = load.filter(|_| !already_on) {
        let Some(with_h) = fnum(r, "runtimeWithLoadH") else { return t(lang, "Sem leitura de consumo para calcular.", "No load reading to work it out.").into() };
        let base = runtime_h.map(|h| if lang == Lang::Pt { format!(" ({} sem ele)", hours_text(h, lang)) } else { format!(" ({} without it)", hours_text(h, lang)) }).unwrap_or_default();
        return if lang == Lang::Pt {
            format!("Com {} ligado ({}) a bateria em {soc} % dura cerca de {} sem sol{base}.{sun}", load_name(l, lang), load_watts(l, lang), hours_text(with_h, Lang::Pt))
        } else {
            format!("With the {} on ({}) the battery at {soc}% lasts about {} without sun{base}.{sun}", load_name(l, lang), load_watts(l, lang), hours_text(with_h, Lang::En))
        };
    }
    let Some(rt) = runtime_h else {
        return if lang == Lang::Pt {
            format!("Bateria em {soc} %; o consumo agora é baixo demais para estimar.")
        } else {
            format!("Battery at {soc}%; the load is too low right now to estimate.")
        };
    };
    let already = match load.filter(|_| already_on) {
        Some(l) => {
            let n = fstr(l, "name").unwrap_or("");
            if lang == Lang::Pt {
                format!(" ({n} já está ligado e incluído)")
            } else {
                format!(" ({n} is already on and included)")
            }
        }
        None => String::new(),
    };
    let house = fnum(r, "houseW").unwrap_or(0.0);
    if lang == Lang::Pt {
        format!("A bateria em {soc} % dura cerca de {} no consumo atual de {}, sem sol{already}.{sun}", hours_text(rt, Lang::Pt), watts(house, Lang::Pt))
    } else {
        format!("The battery at {soc}% lasts about {} at the current {} load, without sun{already}.{sun}", hours_text(rt, Lang::En), watts(house, Lang::En))
    }
}

fn advice_answer(r: &Value, lang: Lang, now: i64, tz: &str) -> String {
    if let Some(e) = fstr(r, "error") {
        return if lang == Lang::Pt { format!("Não consigo avaliar agora: {e}.") } else { format!("I can't tell right now: {e}.") };
    }
    let l = r.get("load").cloned().unwrap_or(Value::Null);
    let name = load_name(&l, lang);
    let w = load_watts(&l, lang);
    let pv = fnum(r, "pvW").map(|x| watts(x, lang)).unwrap_or_else(|| "?".into());
    let surplus = fnum(r, "surplusW").map(|x| watts(x.max(0.0), lang)).unwrap_or_else(|| "?".into());
    let soc = fnum(r, "socPct").map(|x| num(x, lang, 0)).unwrap_or_else(|| "?".into());
    let rt = fnum(r, "runtimeWithLoadH").map(|x| hours_text(x, lang)).unwrap_or_else(|| "?".into());
    let best = r.get("bestSolar").filter(|b| b.is_object());
    let best_txt = best.and_then(|b| fnum(b, "at")).map(|at| clock(at as i64, lang, now, tz));
    let pt = lang == Lang::Pt;
    match fstr(r, "verdict").unwrap_or("avoid") {
        "already_on" => {
            if pt {
                format!("{name} já está ligado agora ({w}); o solar gera {pv} e sobram {surplus}, pode deixar.")
            } else {
                format!("The {name} is already on ({w}); solar makes {pv} with {surplus} to spare, you can leave it on.")
            }
        }
        "good_solar" => {
            if pt {
                format!("Sim, boa hora: o solar está gerando {pv} e sobram {surplus}, o que cobre {name} ({w}).")
            } else {
                format!("Yes, good time: solar is making {pv} with {surplus} to spare, which covers the {name} ({w}).")
            }
        }
        "ok_battery" => {
            if pt {
                format!("Pode, mas vai puxar da bateria: sobram só {surplus} de solar para {name} ({w}); a bateria está em {soc} % e duraria {rt} com ele ligado.")
            } else {
                format!("You can, but it will draw from the battery: only {surplus} of solar to spare for the {name} ({w}); the battery is at {soc}% and would last {rt} with it on.")
            }
        }
        "wait" => {
            let more = match (&best_txt, best.and_then(|b| fnum(b, "watts"))) {
                (Some(bt), Some(bw)) => {
                    if pt {
                        format!(" Mais sol {bt} (~{}).", watts(bw, Lang::Pt))
                    } else {
                        format!(" More sun {bt} (~{}).", watts(bw, Lang::En))
                    }
                }
                _ => String::new(),
            };
            if pt {
                format!("Melhor esperar: agora sobram só {surplus} de solar e {name} usa {w}, então puxaria da bateria ({soc} %).{more}")
            } else {
                format!("Better wait: only {surplus} of solar to spare now and the {name} needs {w}, so it would drain the battery ({soc}%).{more}")
            }
        }
        _ => {
            if pt {
                format!("Agora não: a bateria está em {soc} % e duraria só {rt} com {name} ({w}) ligado, sem sol à vista.")
            } else {
                format!("Not now: the battery is at {soc}% and would last only {rt} with the {name} ({w}) on, and no sun soon.")
            }
        }
    }
}

pub fn is_needs_confirm(r: &Value) -> bool {
    r.get("needsConfirm").and_then(Value::as_bool) == Some(true)
}

pub fn confirm_question(summary: &str, lang: Lang) -> String {
    format!("{}: {summary}?", t(lang, "Confirma", "Confirm"))
}

fn telegram_answer(r: &Value, lang: Lang) -> String {
    if r.get("ok").and_then(Value::as_bool) != Some(true) {
        return if lang == Lang::Pt {
            format!("Não consegui enviar para o Telegram: {}.", fstr(r, "error").unwrap_or("erro desconhecido"))
        } else {
            format!("Couldn't send to Telegram: {}.", fstr(r, "error").unwrap_or("unknown error"))
        };
    }
    let dry = if r.get("dryRun").and_then(Value::as_bool) == Some(true) { t(lang, " (simulação)", " (dry run)") } else { "" };
    if let Some(cam) = r.get("camera").filter(|c| c.is_object()) {
        let n = fstr(cam, "name").unwrap_or("");
        return if lang == Lang::Pt { format!("Enviei a foto de {n} no Telegram{dry}.") } else { format!("Sent the {n} picture to Telegram{dry}.") };
    }
    format!("{}{dry}.", t(lang, "Enviado para o Telegram", "Sent to Telegram"))
}

/// One spoken answer for a tool result.
pub fn render_answer(tool: &str, args: &Value, result: &Value, lang: Lang, tz: &str) -> String {
    let now = nunsolar_core::now_ms();
    render_answer_at(tool, args, result, lang, tz, now)
}

pub fn render_answer_at(tool: &str, args: &Value, r: &Value, lang: Lang, tz: &str, now: i64) -> String {
    if is_needs_confirm(r) {
        return confirm_question(fstr(r, "summary").unwrap_or(""), lang);
    }
    if let (Some(e), Some(o)) = (fstr(r, "error"), r.as_object()) {
        if tool != "device_command" && tool != "telegram_send" && o.len() <= 2 {
            return couldnt(lang, e);
        }
    }
    match tool {
        "device_command" => device_command(r, lang),
        "get_state" => state_answer(r, lang, now),
        "query_history" => history_answer(r, lang, tz),
        "library" => library_answer(r, lang),
        "cameras" => cameras_answer(r, lang, args, tz),
        "rules" => rules_answer(r, lang),
        "sisteminha" => sisteminha_answer(r, lang),
        "rentals" => rentals_answer(r, lang),
        "battery_runtime" => runtime_answer(r, lang),
        "forecast" => forecast_answer(r, lang),
        "energy_advice" => advice_answer(r, lang, now, tz),
        "telegram_send" => telegram_answer(r, lang),
        "navigate" => format!("{} {}.", t(lang, "Abrindo", "Opening"), page_name(fstr(r, "page").unwrap_or(""), lang)),
        _ => t(lang, "Feito.", "Done.").into(),
    }
}

/// "Which one?" when a device name fits several, for when no model can take over.
pub fn clarify_device(candidates: &[(String, String)], lang: Lang) -> String {
    if candidates.is_empty() {
        return t(lang, "Não achei esse dispositivo.", "I couldn't find that device.").into();
    }
    let names: Vec<String> = candidates.iter().map(|(_, n)| n.clone()).collect();
    format!("{} {}?", t(lang, "Qual deles:", "Which one:"), list(&names, lang))
}

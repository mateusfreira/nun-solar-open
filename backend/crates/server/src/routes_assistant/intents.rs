//! Tier 1 intent engine: pt-BR + English grammar → { tool, args, confidence }.
//! No model, well under a millisecond per utterance. Anything it does not
//! recognise, or a device name that fits two devices, escalates — it never
//! guesses a device.

use std::sync::OnceLock;

use regex::Regex;
use serde_json::{json, Map, Value};

use super::catalog::{devices_of_type, is_filler, resolve_device, score_devices, Catalog, CatalogDevice, Resolution, TypePred};
use super::text::{detect_lang, first_number, fold, has_phrase, Lang};
use super::topics::{find_appliance, find_page, find_topic, topic, Topic, TOPICS};

pub const CONFIDENCE_THRESHOLD: f64 = 0.8;

#[derive(Debug, Clone)]
pub struct Intent {
    pub tool: &'static str,
    pub args: Map<String, Value>,
    pub confidence: f64,
}

#[derive(Debug, Clone)]
pub struct ParseResult {
    pub lang: Lang,
    pub intent: Option<Intent>,
    pub escalate: bool,
    pub reason: Option<&'static str>,
    pub candidates: Option<Vec<(String, String)>>,
}

impl ParseResult {
    pub fn no_match(lang: Lang) -> Self {
        ParseResult { lang, intent: None, escalate: true, reason: Some("no_match"), candidates: None }
    }
}

/* ── word lists (folded) ─────────────────────────────────────────────── */

const PREFIXES: &[&str] = &[
    "ok", "ei", "hey", "oi", "ola", "nun", "por favor", "please", "pode", "voce pode", "vc pode", "poderia", "consegue",
    "can you", "could you", "would you", "will you", "quero que voce", "eu quero", "quero", "i want to", "i want you to", "me",
    "agora", "now", "ai", "so", "just", "tipo", "entao", "so",
];
const ON_VERBS: &[&str] = &["liga", "ligar", "ligue", "liguem", "acende", "acender", "acenda", "ativa", "ativar", "ative", "turn on", "switch on", "power on"];
const OFF_VERBS: &[&str] = &["desliga", "desligar", "desligue", "apaga", "apagar", "apague", "desativa", "desativar", "desative", "turn off", "switch off", "power off", "shut off", "shut down"];
const LOCK_VERBS: &[&str] = &["tranca", "trancar", "tranque", "trava", "travar", "trave", "lock", "fecha o carro", "fechar o carro", "feche o carro"];
const UNLOCK_VERBS: &[&str] = &["destranca", "destrancar", "destranque", "destrava", "destravar", "destrave", "unlock", "abre o carro", "abrir o carro", "abra o carro"];
const PAUSE_VERBS: &[&str] = &["pausa", "pausar", "pause", "pausar a impressao"];
const RESUME_VERBS: &[&str] = &["retoma", "retomar", "retome", "continua", "continuar", "continue", "resume", "despausa", "despausar"];
const STOP_VERBS: &[&str] = &["cancela", "cancelar", "cancele", "aborta", "abortar", "aborte", "stop", "para", "parar", "pare", "cancel", "abort"];
const PRINTER_WORDS: &[&str] = &["impressora", "impressao", "printer", "print", "imprimir", "impressao 3d", "printing"];
const SET_VERBS: &[&str] = &["coloca", "colocar", "coloque", "poe", "ponha", "ajusta", "ajustar", "ajuste", "muda", "mudar", "mude", "deixa", "deixar", "deixe", "bota", "botar", "set", "put", "change", "configura", "regula", "regular", "seta", "setar", "turn"];
const TEMP_UP: &[&str] = &["aumenta", "aumentar", "aumente", "sobe", "subir", "suba", "increase", "raise", "warmer", "mais quente", "turn up"];
const TEMP_DOWN: &[&str] = &["diminui", "diminuir", "diminua", "abaixa", "abaixar", "abaixe", "baixa", "baixar", "decrease", "lower", "cooler", "mais frio", "turn down"];
const TEMP_WORDS: &[&str] = &["temperatura", "temp", "grau", "graus", "temperature", "degrees", "quente", "esquentando", "aquecendo", "hot", "calor", "frio", "fria"];
const MODE_WORDS: &[(&[&str], &str)] = &[
    (&["frio", "refrigerar", "resfriar", "gelar", "cool", "cooling", "cold"], "cool"),
    (&["automatico", "auto", "automatic"], "auto"),
    (&["ventilar", "ventilacao", "ventilador", "ventilando", "fan", "ventilation"], "fan"),
    (&["seco", "desumidificar", "desumidificador", "umidade", "dry", "dehumidify"], "dehumidify"),
    (&["quente", "aquecer", "aquecimento", "calor", "heat", "heating", "warm"], "heat"),
];
const NAV_VERBS: &[&str] = &[
    "abre", "abrir", "abra", "mostra", "mostrar", "mostre", "exibe", "exibir", "exiba", "vai para", "va para", "vai pra", "va pra",
    "vamos para", "ir para", "ir pra", "leva para", "leva pra", "me leva", "navega", "navegar", "open", "show", "go to", "take me to",
    "navigate to", "switch to", "display", "bring up", "pull up", "ver", "see",
];
const RULE_WORDS: &[&str] = &["regra", "regras", "automacao", "automacoes", "rule", "rules", "automation", "automations"];
const RULE_OPS: &[(&str, &[&str])] = &[
    ("delete", &["apaga", "apagar", "apague", "exclui", "excluir", "exclua", "deleta", "deletar", "delete", "remove", "remover", "remova"]),
    ("disable", &["desativa", "desativar", "desative", "desabilita", "desabilitar", "desabilite", "desliga", "desligar", "disable", "turn off", "switch off", "pausa", "pausar"]),
    ("enable", &["ativa", "ativar", "ative", "habilita", "habilitar", "habilite", "liga", "ligar", "enable", "turn on", "switch on", "reativa", "reativar"]),
    ("trigger", &["dispara", "disparar", "dispare", "executa", "executar", "execute", "roda", "rodar", "rode", "trigger", "run", "fire", "force"]),
    ("test", &["testa", "testar", "teste", "test", "check", "verifica", "verificar"]),
    ("explain", &["explica", "explicar", "explique", "o que faz", "what does", "explain", "como funciona", "describe", "descreve"]),
];
const RULE_LIST_WORDS: &[&str] = &["quais", "lista", "listar", "liste", "list", "quantas", "tenho", "which", "what", "ativas", "active", "enabled", "existem", "minhas", "my"];
const LIBRARY_WORDS: &[&str] = &["erro", "error", "falha", "fault", "codigo", "code", "alarme", "alarm", "warning", "aviso", "alerta"];
const MEANING_WORDS: &[&str] = &["significa", "quer dizer", "mean", "means", "o que e", "que e", "what is", "whats", "meaning", "significado"];
const EGG_WORDS: &[&str] = &["ovo", "ovos", "egg", "eggs", "botaram", "botou", "botar", "botando", "postura", "laying", "lay", "laid"];
const MOTION_WORDS: &[&str] = &["movimento", "motion", "alguem", "someone", "anybody", "pessoa", "pessoas", "person", "people", "intruso", "detectou", "detected"];
const SNAPSHOT_WORDS: &[&str] = &["foto", "fotografia", "snapshot", "imagem", "picture", "photo", "image", "print da camera"];
const CAMERA_WORDS: &[&str] = &["camera", "cameras", "cam", "cams"];
const HAPPENED_WORDS: &[&str] = &["aconteceu", "acontecido", "rolou", "houve", "novidade", "novidades", "happened", "happen", "whats new", "what is new", "news", "perdi", "missed"];
const SISTEMINHA_WORDS: &[&str] = &[
    "sisteminha", "tilapia", "tilapias", "peixe", "peixes", "fish", "alevino", "alevinos", "galinha", "galinhas", "hens", "chickens",
    "codorna", "codornas", "quail", "coelho", "coelhos", "rabbit", "rabbits", "horta", "canteiro", "minhoca", "minhocas", "minhocario",
    "compostagem", "composteira", "biodigestor", "lemna", "fazenda", "farm", "racao", "feed", "larvas", "porco", "porcos", "pig", "pigs",
    "tarefa", "tarefas", "tasks", "chores", "afazeres",
];
const SISTEMINHA_ITEMS: &[(&[&str], &str)] = &[
    (&["tilapia", "tilapias", "peixe", "peixes", "fish", "alevino", "alevinos"], "fish"),
    (&["galinha", "galinhas", "hens", "chickens", "chicken", "frango", "frangos"], "hens"),
    (&["codorna", "codornas", "quail"], "quail"),
    (&["coelho", "coelhos", "rabbit", "rabbits"], "rabbits"),
    (&["porco", "porcos", "pig", "pigs"], "pigs"),
    (&["racao", "feed"], "feed"),
];
const RENTAL_WORDS: &[&str] = &["aluguel", "alugueis", "aluguer", "inquilino", "inquilinos", "rent", "rental", "rentals", "tenant", "tenants", "imovel", "imoveis", "iptu"];
const ALL_WORDS: &[&str] = &["como esta tudo", "como ta tudo", "como estao as coisas", "status geral", "resumo", "resumo geral", "status", "situacao", "how is everything", "hows everything", "how are things", "status report", "summary", "overview", "relatorio", "tudo certo", "tudo ok", "everything ok"];
const ENERGY_SCOPE: &[&str] = &["energia", "energy", "sistema solar", "sistema de energia", "power system"];
const ALERT_WORDS: &[&str] = &["alerta", "alertas", "alert", "alerts", "alarme", "alarmes", "problema", "problemas", "warnings", "avisos", "problems", "issues", "anything wrong", "algo errado"];
const CLIMATE_WORDS: &[&str] = &["ares", "ares condicionados", "climatizacao", "climate", "acs", "air conditioners"];
const STAT_WORDS: &[(&str, &[&str])] = &[
    ("max", &["maxima", "maximo", "max", "maximum", "highest", "mais alta", "mais alto", "pico", "peak", "maior"]),
    ("min", &["minima", "minimo", "min", "minimum", "lowest", "mais baixa", "mais baixo", "menor"]),
    ("avg", &["media", "medio", "average", "avg"]),
];
const PAST_ENERGY: &[&str] = &["gerou", "gerado", "geramos", "gerada", "produziu", "produzimos", "produzida", "produced", "generated", "produce", "generate", "kwh", "make", "made", "fez"];
const CONSUMED: &[&str] = &["consumi", "consumimos", "consumiu", "consumido", "gastei", "gastamos", "gastou", "used", "consumed", "use"];
const QUESTION_WORDS: &[&str] = &[
    "qual", "quais", "quanto", "quanta", "quantos", "quantas", "como", "esta", "estao", "ta", "tao", "tem", "ha", "e", "o que", "que",
    "what", "whats", "how", "is", "are", "much", "many", "status", "nivel", "level", "current", "atual", "agora", "now", "hoje",
    "today", "de", "the", "estado", "situacao", "tell", "diz", "me diz", "fala", "me fala", "mostra", "show", "ainda", "still", "nos",
    "temos", "we", "have", "there", "do", "does", "did", "esta ligado", "ligado", "ligada", "desligado", "desligada", "on", "off",
    "funcionando", "working", "running", "rodando", "valor", "value", "reading", "leitura", "percent", "porcentagem", "por cento", "em",
    "quantos graus", "graus", "degrees", "meu", "amigo", "aqui", "ai", "la", "cade", "where",
];
const UNSUPPORTED: &[&str] = &["tudo", "everything", "todos", "todas", "all"];
const OPEN_QUESTION: &[&str] = &[
    "por que", "porque", "pq", "why", "vale a pena", "devo", "deveria", "should i", "should we", "custa", "cost", "costs", "preco",
    "price", "compare", "comparado", "compared", "recomenda", "recommend", "sugere", "suggest", "explica por que", "explain why",
    "piada", "joke", "ou esperar", "or wait", "melhor hora", "best time",
];

/* ── helpers ─────────────────────────────────────────────────────────── */

fn has(f: &str, words: &[&str]) -> bool {
    words.iter().any(|w| has_phrase(f, w))
}

fn first_of<'a>(f: &str, words: &[&'a str]) -> Option<&'a str> {
    words.iter().copied().find(|w| has_phrase(f, w))
}

fn remove(f: &str, words: &[&str]) -> String {
    let mut out = format!(" {f} ");
    let mut sorted: Vec<&str> = words.to_vec();
    sorted.sort_by(|a, b| b.len().cmp(&a.len()));
    for w in sorted {
        out = out.replace(&format!(" {w} "), " ");
    }
    out.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn cat(lists: &[&[&'static str]]) -> Vec<&'static str> {
    lists.iter().flat_map(|l| l.iter().copied()).collect()
}

fn meaningful(s: &str) -> String {
    s.split(' ').filter(|w| !w.is_empty() && !is_filler(w)).collect::<Vec<_>>().join(" ")
}

fn strip_prefixes(f: &str) -> String {
    let mut out = f.to_string();
    let mut changed = true;
    while changed {
        changed = false;
        for p in PREFIXES {
            if out == *p {
                continue;
            }
            if out.starts_with(&format!("{p} ")) {
                out = out[p.len() + 1..].to_string();
                changed = true;
            }
        }
    }
    out
}

pub fn detect_period(f: &str) -> Option<&'static str> {
    if has(f, &["noite", "madrugada", "overnight", "last night", "tonight", "night", "de noite", "a noite", "enquanto dormia", "while i slept", "while i was asleep"]) {
        return Some("overnight");
    }
    if has(f, &["ontem", "yesterday"]) {
        return Some("yesterday");
    }
    if has(f, &["24h", "24 horas", "24 hours", "ultimas 24", "last 24"]) {
        return Some("24h");
    }
    if has(f, &["semana", "week", "7 dias", "7 days"]) {
        return Some("7d");
    }
    if has(f, &["hoje", "today", "hj"]) {
        return Some("today");
    }
    None
}

fn switchable(t: &str) -> bool {
    matches!(t, "tuya_plug" | "tuya_switch" | "tcl_ac" | "bambu_printer" | "srne_controller")
}
fn lockable(t: &str) -> bool {
    t == "byd_car"
}
fn printer_t(t: &str) -> bool {
    t == "bambu_printer"
}
fn ac_t(t: &str) -> bool {
    t == "tcl_ac"
}
fn camera_t(t: &str) -> bool {
    matches!(t, "intelbras_camera" | "onvif_camera" | "nest_camera")
}
fn cam_or_printer(t: &str) -> bool {
    camera_t(t) || printer_t(t)
}

fn refs<'a, I: IntoIterator<Item = &'a CatalogDevice>>(it: I) -> Vec<(String, String)> {
    it.into_iter().map(|d| (d.id.clone(), d.name.clone())).collect()
}

pub fn obj(v: Value) -> Map<String, Value> {
    match v {
        Value::Object(m) => m,
        _ => Map::new(),
    }
}

fn with(mut args: Map<String, Value>, extra: Value) -> Map<String, Value> {
    for (k, v) in obj(extra) {
        args.insert(k, v);
    }
    args
}

struct Ctx<'a> {
    f: String,
    lang: Lang,
    catalog: &'a Catalog,
    last_device: Option<(String, String)>,
}

const PRONOUNS: &[&str] = &["ele", "ela", "dele", "dela", "isso", "isto", "esse", "essa", "aquele", "aquela", "it", "that", "this", "him", "her", "one", "again", "novo", "tambem", "also"];

fn is_pronoun(w: &str) -> bool {
    PRONOUNS.contains(&w)
}

fn pronoun_target<'a>(ctx: &Ctx<'a>, words: &[&str], pred: TypePred) -> Option<&'a CatalogDevice> {
    let (id, _) = ctx.last_device.as_ref()?;
    if words.is_empty() || !words.iter().all(|w| is_pronoun(w)) {
        return None;
    }
    let catalog: &'a Catalog = ctx.catalog;
    catalog.devices.iter().find(|x| &x.id == id).filter(|d| pred(&d.kind))
}

fn ok(lang: Lang, tool: &'static str, args: Map<String, Value>, confidence: f64) -> ParseResult {
    ParseResult { lang, intent: Some(Intent { tool, args, confidence }), escalate: confidence < CONFIDENCE_THRESHOLD, reason: None, candidates: None }
}

fn esc(lang: Lang, reason: &'static str, candidates: Option<Vec<(String, String)>>, intent: Option<(&'static str, Map<String, Value>, f64)>) -> ParseResult {
    ParseResult { lang, intent: intent.map(|(tool, args, confidence)| Intent { tool, args, confidence }), escalate: true, reason: Some(reason), candidates }
}

fn dev_args(d: &CatalogDevice) -> Value {
    json!({"device": d.id, "deviceName": d.name})
}

/// Resolve the device a command talks about; an empty phrase is fine when exactly one device can do it.
fn command_target(ctx: &Ctx, phrase: &str, pred: TypePred, tool: &'static str, args: Map<String, Value>, grammar_conf: f64) -> ParseResult {
    let words: Vec<&str> = phrase.split(' ').filter(|w| !w.is_empty() && !is_filler(w)).collect();
    let pron_words: Vec<&str> = phrase.split(' ').filter(|w| !w.is_empty() && (is_pronoun(w) || !is_filler(w))).collect();
    if let Some(back) = pronoun_target(ctx, &pron_words, pred) {
        return ok(ctx.lang, tool, with(args, dev_args(back)), grammar_conf.min(0.9));
    }
    if !words.is_empty() && words.iter().all(|w| UNSUPPORTED.contains(w)) {
        return esc(ctx.lang, "unsupported", None, Some((tool, args, 0.3)));
    }
    if words.is_empty() {
        let able = devices_of_type(ctx.catalog, pred);
        if able.len() == 1 {
            return ok(ctx.lang, tool, with(args, dev_args(able[0])), grammar_conf.min(0.9));
        }
        let reason = if able.is_empty() { "unknown_device" } else { "ambiguous_device" };
        return esc(ctx.lang, reason, Some(refs(able.into_iter().take(4))), Some((tool, args, 0.4)));
    }
    let joined = words.join(" ");
    match resolve_device(&joined, ctx.catalog, Some(pred)) {
        Resolution::Found(d, conf) => ok(ctx.lang, tool, with(args, dev_args(&d)), grammar_conf.min(conf)),
        Resolution::Ambiguous(c) => esc(ctx.lang, "ambiguous_device", Some(refs(&c)), Some((tool, args, 0.45))),
        Resolution::None => {
            // The name may exist but not support the action (e.g. "liga a câmera").
            match resolve_device(&joined, ctx.catalog, None) {
                Resolution::Found(d, _) => {
                    esc(ctx.lang, "unsupported", Some(refs([&d])), Some((tool, with(args, json!({"phrase": joined})), 0.3)))
                }
                _ => esc(ctx.lang, "unknown_device", None, Some((tool, with(args, json!({"phrase": joined})), 0.3))),
            }
        }
    }
}

macro_rules! re {
    ($name:ident, $pat:expr) => {
        fn $name() -> &'static Regex {
            static R: OnceLock<Regex> = OnceLock::new();
            R.get_or_init(|| Regex::new($pat).expect("regex"))
        }
    };
}

/* ── grammar steps (first match wins) ────────────────────────────────── */

re!(re_lib_code, r"\b(?:erro|error|falha|fault|codigo|code|alarme|alarm|warning|aviso|alerta)\s+(?:de\s+|do\s+|code\s+|codigo\s+|numero\s+|n\s+|no\s+)?([a-z]{0,2}\s?\d{1,3})\b");
re!(re_lib_short, r"\b([a-z]{1,2}\d{1,3})\b");

fn library(ctx: &Ctx, original: &str) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    let m = re_lib_code().captures(f).or_else(|| if has(f, MEANING_WORDS) { re_lib_short().captures(f) } else { None })?;
    if !has(f, LIBRARY_WORDS) && !has(f, MEANING_WORDS) {
        return None;
    }
    let code: String = m[1].chars().filter(|c| !c.is_whitespace()).collect::<String>().to_uppercase();
    let equipment = first_of(f, &["felicity", "inversor", "inverter", "ecoflow", "delta", "srne", "controlador", "controller", "bateria", "battery", "bambu", "impressora", "printer"]);
    let mut args = obj(json!({"op": "search", "query": original.trim(), "code": code}));
    if let Some(e) = equipment {
        let mapped = match e {
            "inversor" | "inverter" => "Felicity",
            "controlador" | "controller" => "SRNE",
            "impressora" | "printer" => "Bambu",
            "delta" => "EcoFlow",
            other => other,
        };
        args.insert("equipment".into(), json!(mapped));
    }
    Some(ok(ctx.lang, "library", args, 0.9))
}

fn rules(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    if !has(f, RULE_WORDS) {
        return None;
    }
    let found = RULE_OPS.iter().find(|(_, words)| has(f, words));
    let Some((op, op_words)) = found else {
        if has(f, NAV_VERBS) && find_page(f) == Some("rules") && !has(f, RULE_LIST_WORDS) {
            return None; // "abre as regras" → navigate
        }
        let mut args = obj(json!({"op": "list"}));
        if has(f, &["ativas", "active", "enabled", "ligadas"]) {
            args.insert("filter".into(), json!("enabled"));
        }
        return Some(ok(ctx.lang, "rules", args, 0.88));
    };
    let used: Vec<&str> = op_words.iter().copied().filter(|w| has_phrase(f, w)).collect();
    let extra = ["chamada", "called", "named", "de", "da", "do", "the", "a", "o", "que", "que se chama", "agora", "now", "por favor", "please"];
    let name = meaningful(&remove(f, &[used.as_slice(), RULE_WORDS, &extra].concat()));
    if name.is_empty() {
        return Some(esc(ctx.lang, "no_match", None, Some(("rules", obj(json!({"op": op})), 0.5))));
    }
    Some(ok(ctx.lang, "rules", obj(json!({"op": op, "rule": name})), 0.86))
}

fn lock_unlock(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    let unlock = first_of(f, UNLOCK_VERBS);
    let lock = if unlock.is_some() { None } else { first_of(f, LOCK_VERBS) };
    if unlock.is_none() && lock.is_none() {
        return None;
    }
    let phrase = remove(f, &cat(&[UNLOCK_VERBS, LOCK_VERBS, &["porta", "portas", "doors", "door"]]));
    let action = if unlock.is_some() { "unlock" } else { "lock" };
    Some(command_target(ctx, &phrase, &lockable, "device_command", obj(json!({"action": action})), 0.92))
}

fn navigate(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    if !has(f, NAV_VERBS) {
        return None;
    }
    let page = find_page(f)?;
    if page == "cameras" {
        let noise = ["tela", "pagina", "aba", "screen", "page", "tab", "de", "das", "da", "do", "as", "a", "the", "ao vivo", "live"];
        let rest = meaningful(&remove(f, &cat(&[NAV_VERBS, CAMERA_WORDS, &noise])));
        if !rest.is_empty() {
            if let Resolution::Found(d, conf) = resolve_device(&rest, ctx.catalog, Some(&camera_t)) {
                return Some(ok(ctx.lang, "cameras", obj(json!({"op": "snapshot", "camera": d.id, "deviceName": d.name})), conf.min(0.9)));
            }
        }
    }
    Some(ok(ctx.lang, "navigate", obj(json!({"page": page})), 0.93))
}

fn printer(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    let printer_ctx = has(f, PRINTER_WORDS);
    let action = if has(f, PAUSE_VERBS) && (printer_ctx || !has(f, RULE_WORDS)) {
        "pause"
    } else if has(f, RESUME_VERBS) && printer_ctx {
        "resume"
    } else if has(f, STOP_VERBS) && printer_ctx {
        "stop"
    } else {
        return None;
    };
    if !printer_ctx && action == "pause" && devices_of_type(ctx.catalog, &printer_t).len() != 1 {
        return None;
    }
    let phrase = remove(f, &cat(&[PAUSE_VERBS, RESUME_VERBS, STOP_VERBS, &["impressao", "impressao 3d", "print", "printing", "a impressao", "job", "trabalho"]]));
    Some(command_target(ctx, &phrase, &printer_t, "device_command", obj(json!({"action": action})), 0.9))
}

re!(re_temp_value, r"\d+(\.\d+)?\s?°?c?\b");

fn climate(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    if has(f, &["modo", "mode", "no modo", "em modo"]) {
        if let Some((words, mode)) = MODE_WORDS.iter().find(|(w, _)| has(f, w)) {
            let phrase = remove(f, &cat(&[SET_VERBS, ON_VERBS, &["modo", "mode", "no", "em", "to", "para", "pra"], words]));
            return Some(command_target(ctx, &phrase, &ac_t, "device_command", obj(json!({"action": "mode", "value": mode})), 0.9));
        }
    }
    let temp_ctx = has(f, TEMP_WORDS) || has(f, &["ar", "ac", "ar condicionado", "aircon"]);
    if temp_ctx && (has(f, TEMP_UP) || has(f, TEMP_DOWN)) && !has(f, &["qual", "quanto", "what", "how"]) {
        let up = has(f, TEMP_UP);
        let phrase = remove(f, &cat(&[TEMP_UP, TEMP_DOWN, TEMP_WORDS, &["a", "um", "pouco", "bit", "little", "the", "one", "um grau", "one degree"]]));
        return Some(command_target(ctx, &phrase, &ac_t, "device_command", obj(json!({"action": if up { "temp_up" } else { "temp_down" }})), 0.88));
    }
    let n = first_number(f)?;
    let set_verb = has(f, SET_VERBS);
    let on_verb = has(f, ON_VERBS);
    let ns = js_num(n);
    let unit_words = [format!("{ns}°"), format!("{ns}°c"), format!("{ns}c")];
    let preps = ["em", "para", "pra", "to", "at", "a", "graus", "grau", "degrees", "°"];
    let has_prep = has(f, &preps) || unit_words.iter().any(|w| has_phrase(f, w));
    if (10.0..=40.0).contains(&n) && (set_verb || on_verb) && has_prep {
        let stripped = re_temp_value().replace_all(f, " ").replace('°', " ");
        let phrase = remove(&stripped, &cat(&[SET_VERBS, ON_VERBS, TEMP_WORDS, &["em", "para", "pra", "to", "at", "a", "graus", "grau", "degrees", "celsius"]]));
        let action = if on_verb && !set_verb { "on" } else { "set_temp" };
        return Some(command_target(ctx, &phrase, &ac_t, "device_command", obj(json!({"action": action, "value": num_value(n)})), 0.9));
    }
    None
}

/// A number as JavaScript prints it (23 not 23.0).
pub fn js_num(n: f64) -> String {
    if n.fract() == 0.0 && n.abs() < 1e15 {
        format!("{}", n as i64)
    } else {
        format!("{n}")
    }
}

/// JSON number: integer when whole (so `23` round-trips as 23, like JS).
pub fn num_value(n: f64) -> Value {
    if n.fract() == 0.0 && n.abs() < 9e15 {
        json!(n as i64)
    } else {
        json!(n)
    }
}

re!(re_en_onoff, r"^(?:turn|switch|power)\s+(.+)\s+(on|off)$");

fn on_off(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    let (action, phrase) = if let Some(m) = re_en_onoff().captures(f) {
        (if &m[2] == "on" { "on" } else { "off" }, m[1].to_string())
    } else if has(f, OFF_VERBS) {
        ("off", remove(f, OFF_VERBS))
    } else if has(f, ON_VERBS) {
        ("on", remove(f, ON_VERBS))
    } else {
        return None;
    };
    Some(command_target(ctx, &phrase, &switchable, "device_command", obj(json!({"action": action})), 0.92))
}

const SNAPSHOT_NOISE: &[&str] = &["tira", "tire", "take", "grab", "manda", "mande", "envia", "envie", "send", "me", "uma", "um", "a", "of", "from", "da", "do", "de", "agora", "now", "atual", "current"];

fn snapshot_rest(f: &str) -> String {
    meaningful(&remove(f, &cat(&[SNAPSHOT_WORDS, CAMERA_WORDS, NAV_VERBS, SNAPSHOT_NOISE])))
}

const TG_VERB: &str = r"(?:manda|mande|mandar|envia|envie|enviar|send|post|posta|poste)";
const TG_WHERE: &str = r"(?:no|pro|pra|para\s+o|para|ao|pelo|via|on|to|in|over|through)";
const TG_PREFIX: &str = r"^\s*(?:(?:ei|oi|ok|hey)[\s,]+)?(?:freira[\s,]+)?(?:por\s+favor[\s,]+|please[\s,]+)?";

fn tg_lead() -> &'static Regex {
    static R: OnceLock<Regex> = OnceLock::new();
    R.get_or_init(|| {
        Regex::new(&format!(
            r"(?i){TG_PREFIX}{TG_VERB}\s+(?:(?:uma|a|an?)\s+)?(?:(?:mensagem|msg|message|recado)\s+)?{TG_WHERE}\s+(?:o\s+|the\s+)?telegram\b[\s:,\-–—]*(?:(?:dizendo|falando|avisando|com\s+o\s+texto|que|saying|that)\s+)?([\s\S]*)$"
        ))
        .expect("regex")
    })
}
fn tg_tail() -> &'static Regex {
    static R: OnceLock<Regex> = OnceLock::new();
    R.get_or_init(|| Regex::new(&format!(r"(?i){TG_PREFIX}{TG_VERB}\s+([\s\S]+?)\s+{TG_WHERE}\s+(?:o\s+|the\s+)?telegram[\s.!]*$")).expect("regex"))
}
re!(
    tg_with_photo,
    r"(?i)^([\s\S]*?)[\s,]*(?:com|with|e|and)\s+(?:a\s+|the\s+|uma\s+)?(?:foto|imagem|fotografia|snapshot|picture|photo|image)\s+(?:d[aeo]s?\s+|of\s+(?:the\s+)?|from\s+(?:the\s+)?)?([\s\S]+)$"
);
re!(re_quotes, r#"^["“'«]+|["”'»]+$"#);
re!(re_trailing_punct, r"[\s,;:]+$");

fn telegram(ctx: &Ctx, original: &str) -> Option<ParseResult> {
    if !has_phrase(&ctx.f, "telegram") {
        return None;
    }
    let m = tg_lead().captures(original).or_else(|| tg_tail().captures(original))?;
    let mut text = re_quotes().replace_all(m[1].trim(), "").trim().to_string();
    let mut camera: Option<CatalogDevice> = None;
    let tf = fold(&text);
    if has(&tf, SNAPSHOT_WORDS) {
        let rest = snapshot_rest(&tf);
        if rest.is_empty() {
            let cams = devices_of_type(ctx.catalog, &camera_t);
            if cams.len() != 1 {
                return Some(esc(ctx.lang, "ambiguous_device", Some(refs(cams.into_iter().take(4))), Some(("telegram_send", Map::new(), 0.4))));
            }
            return Some(ok(ctx.lang, "telegram_send", obj(json!({"camera": cams[0].id, "cameraName": cams[0].name})), 0.88));
        }
        let whole = resolve_device(&rest, ctx.catalog, Some(&cam_or_printer));
        match whole {
            Resolution::Found(d, _) => {
                camera = Some(d);
                text.clear();
            }
            whole => {
                let w = tg_with_photo().captures(&text).map(|c| (c[1].to_string(), c[2].to_string()));
                let cam = w.as_ref().map(|(_, tail)| resolve_device(&snapshot_rest(&fold(tail)), ctx.catalog, Some(&cam_or_printer)));
                match (w, cam) {
                    (Some((head, _)), Some(Resolution::Found(d, _))) => {
                        camera = Some(d);
                        text = head.trim().to_string();
                    }
                    (_, cam) => {
                        let amb = match (&whole, &cam) {
                            (Resolution::Ambiguous(c), _) => Some(c.clone()),
                            (_, Some(Resolution::Ambiguous(c))) => Some(c.clone()),
                            _ => None,
                        };
                        if let Some(c) = amb {
                            return Some(esc(ctx.lang, "ambiguous_device", Some(refs(&c)), Some(("telegram_send", obj(json!({"text": text})), 0.4))));
                        }
                    }
                }
            }
        }
    }
    let text = re_trailing_punct().replace(&text, "").to_string();
    if text.is_empty() && camera.is_none() {
        return Some(esc(ctx.lang, "no_match", None, Some(("telegram_send", Map::new(), 0.3))));
    }
    let mut args = Map::new();
    if !text.is_empty() {
        args.insert("text".into(), json!(text));
    }
    if let Some(c) = camera {
        args.insert("camera".into(), json!(c.id));
        args.insert("cameraName".into(), json!(c.name));
    }
    Some(ok(ctx.lang, "telegram_send", args, 0.9))
}

fn cameras(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    if has(f, EGG_WORDS) {
        let period = detect_period(f).unwrap_or("today");
        return Some(ok(ctx.lang, "cameras", obj(json!({"op": "count", "metric": "egg_count", "period": period})), 0.9));
    }
    let cam_ctx = has(f, CAMERA_WORDS);
    if has(f, MOTION_WORDS) && (cam_ctx || has(f, &["quintal", "portao", "entrada", "galinheiro", "garagem", "yard", "gate"])) {
        return Some(ok(ctx.lang, "cameras", obj(json!({"op": "events", "period": detect_period(f).unwrap_or("today")})), 0.86));
    }
    if has(f, SNAPSHOT_WORDS) && !cam_ctx {
        let rest = snapshot_rest(f);
        if rest.is_empty() {
            return None;
        }
        let Resolution::Found(d, conf) = resolve_device(&rest, ctx.catalog, Some(&cam_or_printer)) else { return None };
        return Some(ok(ctx.lang, "cameras", obj(json!({"op": "snapshot", "camera": d.id, "deviceName": d.name})), conf.min(0.88)));
    }
    if has(f, SNAPSHOT_WORDS) && cam_ctx {
        let rest = snapshot_rest(f);
        if rest.is_empty() {
            let cams = devices_of_type(ctx.catalog, &camera_t);
            if cams.len() == 1 {
                return Some(ok(ctx.lang, "cameras", obj(json!({"op": "snapshot", "camera": cams[0].id, "deviceName": cams[0].name})), 0.88));
            }
            return Some(esc(ctx.lang, "ambiguous_device", Some(refs(cams.into_iter().take(4))), Some(("cameras", obj(json!({"op": "snapshot"})), 0.4))));
        }
        return Some(match resolve_device(&rest, ctx.catalog, Some(&camera_t)) {
            Resolution::Found(d, conf) => ok(ctx.lang, "cameras", obj(json!({"op": "snapshot", "camera": d.id, "deviceName": d.name})), conf.min(0.9)),
            Resolution::Ambiguous(c) => esc(ctx.lang, "ambiguous_device", Some(refs(&c)), None),
            Resolution::None => esc(ctx.lang, "unknown_device", None, None),
        });
    }
    None
}

fn events(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    if !has(f, HAPPENED_WORDS) {
        return None;
    }
    let period = detect_period(f).unwrap_or(if has(f, &["enquanto", "while"]) { "overnight" } else { "24h" });
    Some(ok(ctx.lang, "get_state", obj(json!({"scope": "events", "period": period})), 0.88))
}

fn sisteminha(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    if !has(f, SISTEMINHA_WORDS) {
        return None;
    }
    if has(f, &["tarefa", "tarefas", "tasks", "task", "chores", "afazeres", "fazer hoje", "to do", "todo"]) {
        return Some(ok(ctx.lang, "sisteminha", obj(json!({"op": "tasks", "period": detect_period(f).unwrap_or("today")})), 0.88));
    }
    if has(f, ALERT_WORDS) {
        return Some(ok(ctx.lang, "sisteminha", obj(json!({"op": "alerts"})), 0.88));
    }
    if let Some((_, item)) = SISTEMINHA_ITEMS.iter().find(|(w, _)| has(f, w)) {
        if has(f, &["quantos", "quantas", "quanto", "quanta", "how many", "how much", "numero", "number", "tem", "temos", "total", "count"]) {
            return Some(ok(ctx.lang, "sisteminha", obj(json!({"op": "query", "item": item})), 0.88));
        }
    }
    if has(f, &["sisteminha", "fazenda", "farm"]) {
        return Some(ok(ctx.lang, "sisteminha", obj(json!({"op": "summary"})), 0.86));
    }
    None
}

fn rentals(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    if !has(f, RENTAL_WORDS) {
        return None;
    }
    Some(ok(ctx.lang, "rentals", obj(json!({"op": if has(f, ALERT_WORDS) { "alerts" } else { "status" }})), 0.86))
}

fn inverter_temp(f: &str) -> Option<&'static Topic> {
    if has(f, TEMP_WORDS) && has(f, &["inversor", "inversores", "inverter", "inverters", "felicity"]) {
        return topic("inverter_temp");
    }
    None
}

const DAY_AFTER: &[&str] = &["depois de amanha", "day after tomorrow"];
const TOMORROW: &[&str] = &["amanha", "tomorrow"];
const FORECAST_WORDS: &[&str] = &["previsao", "forecast", "previsto", "esperado", "expected"];
const FORECAST_SUBJECT: &[&str] = &[
    "tempo", "clima", "chuva", "chover", "sol", "solar", "nublado", "nuvens", "ensolarado", "gerar", "gerado", "produzir", "producao",
    "geracao", "energia", "kwh", "painel", "paineis", "weather", "rain", "sun", "sunny", "cloudy", "clouds", "generate", "produce",
    "production", "generation", "energy", "panels", "temperatura", "temperature", "calor", "frio", "hot", "cold",
];

fn forecast(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    if has(f, &["liga", "ligar", "desliga", "desligar", "turn on", "turn off", "switch on", "switch off", "coloca", "colocar", "ajusta", "set"]) {
        return None;
    }
    let day = if has(f, DAY_AFTER) {
        Some("day_after")
    } else if has(f, TOMORROW) {
        Some("tomorrow")
    } else {
        None
    };
    if let Some(day) = day {
        if has(f, FORECAST_WORDS) || has(f, FORECAST_SUBJECT) {
            return Some(ok(ctx.lang, "forecast", obj(json!({"day": day})), 0.9));
        }
    }
    let past = detect_period(f);
    if has(f, FORECAST_WORDS) && matches!(past, None | Some("today") | Some("now")) {
        return Some(ok(ctx.lang, "forecast", obj(json!({"day": "today"})), 0.86));
    }
    None
}

const PRODUCED: &[&str] = &[
    "produzi", "produzimos", "produziu", "produzido", "produzida", "gerei", "geramos", "gerou", "gerado", "gerada", "produced", "generated",
    "produce", "generate", "producao", "geracao", "production", "generation",
];
const ENERGY_WORDS: &[&str] = &["energia", "energy", "kwh", "quilowatt", "kilowatt", "quanto", "quanta", "how much", "total"];

fn history(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    let tp = inverter_temp(f).or_else(|| find_topic(f));
    let period = detect_period(f);
    let live = has(f, &["agora", "now", "gerando", "producing", "generating", "produzindo", "neste momento", "right now"]);
    let produced_energy = has(f, PRODUCED) && has(f, ENERGY_WORDS) && !has(f, CONSUMED) && !live;
    let solar_topic = tp.map_or(false, |t| t.key == "solar") || has(f, &["energia solar", "solar energy"]);
    if produced_energy || (solar_topic && (has(f, PAST_ENERGY) || (period.is_some() && !live))) {
        return Some(ok(ctx.lang, "query_history", obj(json!({"topic": "solar", "metric": "pv_power", "stat": "energy", "period": period.unwrap_or("today")})), 0.9));
    }
    if has(f, CONSUMED) && (has(f, &["quanto", "quanta", "how much", "energia", "energy", "kwh"]) || period.is_some()) {
        return Some(ok(ctx.lang, "query_history", obj(json!({"topic": "consumption", "metric": "ac_output_power", "stat": "energy", "period": period.unwrap_or("today")})), 0.86));
    }
    let stat = STAT_WORDS.iter().find(|(_, w)| has(f, w)).map(|(s, _)| *s);
    if let (Some(stat), Some(tp)) = (stat, tp) {
        return Some(ok(ctx.lang, "query_history", obj(json!({"topic": tp.key, "metric": tp.metrics[0], "stat": stat, "period": period.unwrap_or("today")})), 0.88));
    }
    None
}

fn status(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    let tp = inverter_temp(f).or_else(|| find_topic(f));
    let all_topic_words: Vec<&str> = TOPICS.iter().flat_map(|t| t.words.iter().copied()).collect();
    let residual = meaningful(&remove(f, &cat(&[QUESTION_WORDS, &all_topic_words, TEMP_WORDS])));

    if let Some(tp) = tp {
        let topic_args = || obj(json!({"scope": "topic", "topic": tp.key}));
        if residual.is_empty() {
            return Some(ok(ctx.lang, "get_state", topic_args(), 0.9));
        }
        let res_words: Vec<&str> = residual.split(' ').collect();
        let device_words: Vec<&str> = res_words.iter().copied().filter(|w| !score_devices(w, ctx.catalog, None).is_empty()).collect();
        if res_words.len() - device_words.len() > 2 {
            return None;
        }
        if device_words.is_empty() {
            return Some(ok(ctx.lang, "get_state", topic_args(), 0.85));
        }
        let dev = resolve_device(&device_words.join(" "), ctx.catalog, None);
        if let Resolution::Found(d, conf) = &dev {
            return Some(ok(ctx.lang, "get_state", with(topic_args(), dev_args(d)), conf.min(0.9)));
        }
        let kind_word = res_words.iter().all(|w| {
            tp.types.iter().any(|t| t.contains(w) || (w.chars().count() > 3 && t.contains(&w.chars().take(4).collect::<String>())))
        });
        if kind_word {
            return Some(ok(ctx.lang, "get_state", topic_args(), 0.85));
        }
        if let Resolution::Ambiguous(c) = dev {
            return Some(esc(ctx.lang, "ambiguous_device", Some(refs(&c)), Some(("get_state", topic_args(), 0.5))));
        }
        return Some(esc(ctx.lang, "unknown_device", None, Some(("get_state", topic_args(), 0.6))));
    }

    if has(f, ALERT_WORDS) {
        return Some(ok(ctx.lang, "get_state", obj(json!({"scope": "alerts"})), 0.86));
    }
    if has(f, CLIMATE_WORDS) {
        return Some(ok(ctx.lang, "get_state", obj(json!({"scope": "climate"})), 0.86));
    }
    if has(f, ALL_WORDS) {
        return Some(ok(ctx.lang, "get_state", obj(json!({"scope": "all"})), 0.86));
    }
    if has(f, ENERGY_SCOPE) && has(f, &["como", "how", "status", "situacao", "resumo", "summary"]) {
        return Some(ok(ctx.lang, "get_state", obj(json!({"scope": "energy"})), 0.86));
    }
    if has(f, CAMERA_WORDS) && has(f, &["como", "how", "status", "online", "funcionando", "working"]) {
        return Some(ok(ctx.lang, "get_state", obj(json!({"scope": "cameras"})), 0.85));
    }
    let questiony = has(f, QUESTION_WORDS) || f.ends_with('?');
    if !residual.is_empty() && questiony {
        match resolve_device(&residual, ctx.catalog, None) {
            Resolution::Found(d, conf) => {
                return Some(ok(ctx.lang, "get_state", obj(json!({"scope": "device", "device": d.id, "deviceName": d.name})), conf.min(0.88)))
            }
            Resolution::Ambiguous(c) => {
                return Some(esc(ctx.lang, "ambiguous_device", Some(refs(&c)), Some(("get_state", obj(json!({"scope": "device"})), 0.5))))
            }
            Resolution::None => {}
        }
    }
    None
}

/* ── energy questions ────────────────────────────────────────────────── */

const RUNTIME_WORDS: &[&str] = &[
    "quanto tempo", "por quanto tempo", "ate quando", "vai durar", "dura", "durar", "aguenta", "aguentar", "segura", "how long",
    "until when", "battery last", "batteries last", "last until", "last the night", "last tonight", "lasts", "make it through", "runtime", "autonomia da bateria", "quantas horas", "how many hours",
];
const BATTERY_WORDS: &[&str] = &["bateria", "baterias", "battery", "batteries", "banco", "bank", "energia armazenada"];
const WITH_LOAD: &[&str] = &[
    "se eu ligar", "se ligar", "se eu usar", "se usar", "ligando", "com o", "com a", "if i turn on", "if i run", "if i use",
    "if i switch on", "with the", "with", "running the", "se eu deixar", "deixando",
];
const GOOD_TIME: &[&str] = &["boa hora", "bom momento", "hora boa", "melhor hora", "melhor horario", "good time", "best time", "right time", "good moment"];
const MAY_I: &[&str] = &["vale a pena", "posso", "devo", "da para", "da pra", "compensa", "e bom", "should i", "can i", "could i", "is it ok to", "is it okay to", "ok to", "should we", "can we"];
const RUN_VERBS: &[&str] = &["ligar", "usar", "rodar", "colocar", "por", "bater", "lavar", "secar", "carregar", "passar", "tomar", "run", "use", "turn on", "start", "charge", "do", "switch on"];
const ENERGY_NOISE: &[&str] = &[
    "agora", "now", "ou esperar o sol", "ou esperar", "esperar o sol", "esperar", "or wait", "or later", "wait", "later", "depois",
    "hoje", "today", "right", "it", "is", "a", "o", "the", "para", "pra", "to", "uma", "um", "e", "pelo", "sol", "sun", "please",
    "enquanto", "while", "tem", "sol",
];
const PURCHASE: &[&str] = &["comprar", "buy", "instalar", "install", "trocar", "replace", "custa", "cost"];

fn load_args(ctx: &Ctx, phrase: &str) -> Option<Map<String, Value>> {
    let words = meaningful(phrase);
    if words.is_empty() {
        return Some(Map::new());
    }
    let not_load = |t: &str| t != "felicity_inverter" && t != "virtual" && t != "tuya_sensor";
    let res = resolve_device(&words, ctx.catalog, Some(&not_load));
    if let Resolution::Found(d, _) = res {
        return Some(obj(dev_args(&d)));
    }
    find_appliance(phrase).or_else(|| find_appliance(&words)).map(|a| obj(json!({"appliance": a.key})))
}

fn energy(ctx: &Ctx) -> Option<ParseResult> {
    let f = ctx.f.as_str();
    if has(f, PURCHASE) || has(f, &["por que", "porque", "why", "last night", "last week", "ontem", "yesterday"]) {
        return None;
    }
    if STAT_WORDS.iter().any(|(_, w)| has(f, w)) {
        return None;
    }
    if has(f, RUNTIME_WORDS) && has(f, BATTERY_WORDS) && !has(f, &["carro", "car", "byd"]) {
        let padded = format!(" {f} ");
        let with_idx = WITH_LOAD.iter().filter_map(|w| padded.find(&format!(" {w} "))).min();
        let Some(idx) = with_idx else { return Some(ok(ctx.lang, "battery_runtime", Map::new(), 0.9)) };
        let tail = remove(
            padded[idx..].trim(),
            &cat(&[WITH_LOAD, ENERGY_NOISE, BATTERY_WORDS, RUNTIME_WORDS, &["a noite", "tonight", "night", "noite", "on", "ligado", "ligada", "all"]]),
        );
        return Some(match load_args(ctx, &tail) {
            Some(load) => {
                let conf = if load.is_empty() { 0.9 } else { 0.88 };
                ok(ctx.lang, "battery_runtime", load, conf)
            }
            None => esc(ctx.lang, "unknown_device", None, Some(("battery_runtime", obj(json!({"phrase": tail})), 0.5))),
        });
    }
    let good_time = has(f, GOOD_TIME);
    let may_run = has(f, MAY_I) && has(f, RUN_VERBS);
    if !good_time && !may_run {
        return None;
    }
    let phrase = remove(f, &cat(&[GOOD_TIME, MAY_I, RUN_VERBS, ENERGY_NOISE, &["e uma", "is it a", "is this a", "for", "para ligar", "de", "do", "da", "my", "meu", "minha"]]));
    let load = load_args(ctx, &phrase).or_else(|| find_appliance(f).map(|a| obj(json!({"appliance": a.key}))))?;
    if load.is_empty() {
        let app = find_appliance(f);
        return Some(match app {
            Some(a) => ok(ctx.lang, "energy_advice", obj(json!({"appliance": a.key})), 0.88),
            None => ok(ctx.lang, "energy_advice", Map::new(), 0.82),
        });
    }
    Some(ok(ctx.lang, "energy_advice", load, 0.88))
}

/// Parse one utterance. `lang` is the UI hint; `last_device` resolves "ele" / "it".
pub fn parse_utterance(text: &str, catalog: &Catalog, lang_hint: Option<Lang>, last_device: Option<(String, String)>) -> ParseResult {
    let lang = detect_lang(text, lang_hint.unwrap_or(Lang::Pt));
    let f = strip_prefixes(&fold(text));
    if f.is_empty() {
        return ParseResult::no_match(lang);
    }
    let ctx = Ctx { f: f.clone(), lang, catalog, last_device };
    if let Some(r) = telegram(&ctx, text) {
        return r;
    }
    let ectx = Ctx { f: f.clone(), lang, catalog, last_device: None };
    if let Some(r) = energy(&ectx) {
        return r;
    }
    if has(&f, OPEN_QUESTION) {
        return ParseResult::no_match(lang);
    }
    let steps: [&dyn Fn(&Ctx, &str) -> Option<ParseResult>; 14] = [
        &|c, o| library(c, o),
        &|c, _| rules(c),
        &|c, _| lock_unlock(c),
        &|c, _| navigate(c),
        &|c, _| printer(c),
        &|c, _| forecast(c),
        &|c, _| climate(c),
        &|c, _| on_off(c),
        &|c, _| cameras(c),
        &|c, _| events(c),
        &|c, _| sisteminha(c),
        &|c, _| rentals(c),
        &|c, _| history(c),
        &|c, _| status(c),
    ];
    for step in steps {
        if let Some(r) = step(&ctx, text) {
            return r;
        }
    }
    ParseResult::no_match(lang)
}

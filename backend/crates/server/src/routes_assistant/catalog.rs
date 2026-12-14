//! Device catalog: every device with the words that can name it (its own name,
//! Portuguese/English synonyms, words for its kind, user aliases from
//! metadata.aliases) and a scorer that picks a device from a spoken phrase —
//! or refuses when two devices fit equally well. Never guesses.

use std::collections::{HashMap, HashSet};
use std::sync::OnceLock;

use nunsolar_core::Device;
use serde_json::Value;

use super::text::{fold, similar_word, tokens};

#[derive(Debug, Clone)]
pub struct CatalogDevice {
    pub id: String,
    pub name: String,
    pub kind: String,
    pub name_words: Vec<String>,
    pub kind_words: Vec<String>,
    pub aliases: Vec<String>,
}

#[derive(Debug, Clone, Default)]
pub struct Catalog {
    pub devices: Vec<CatalogDevice>,
}

pub fn kind_words(kind: &str) -> &'static [&'static str] {
    match kind {
        "tcl_ac" => &["ar", "ac", "arcondicionado", "condicionado", "aircon", "air", "conditioner", "split", "climatizador"],
        "byd_car" => &["carro", "car", "byd", "veiculo", "vehicle", "song", "automovel"],
        "bambu_printer" => &["impressora", "printer", "impressao", "print", "3d", "bambu", "luz", "light"],
        "felicity_inverter" => &["inversor", "inverter", "felicity"],
        "srne_controller" => &["controlador", "controller", "srne", "carga", "load", "mppt"],
        "ecoflow_delta" => &["ecoflow", "delta", "estacao", "station", "powerstation"],
        "intelbras_camera" | "onvif_camera" => &["camera", "cameras", "cam"],
        "nest_camera" => &["camera", "cameras", "cam", "nest"],
        "tuya_plug" => &["tomada", "plug", "outlet"],
        "tuya_switch" => &["interruptor", "switch", "chave"],
        "tuya_sensor" => &["sensor"],
        "lifepo4_battery" => &["bateria", "battery", "banco"],
        "jbd_bms" => &["bateria", "battery", "bms", "xiaoxiang"],
        "unipower_bms" => &["bateria", "battery", "banco", "bank", "bms", "unipower"],
        "battery_bank" => &["banco", "bank", "bateria", "battery"],
        _ => &[],
    }
}

const SYNONYMS: &[&[&str]] = &[
    &["ar", "ac", "arcondicionado", "condicionado", "aircon", "air", "conditioner", "climatizador"],
    &["lab", "laboratorio", "laboratory", "oficina", "workshop"],
    &["quarto", "bedroom", "room", "dormitorio", "suite"],
    &["sala", "living", "lounge"],
    &["cozinha", "kitchen"],
    &["escritorio", "office"],
    &["banheiro", "bathroom"],
    &["garagem", "garage"],
    &["lago", "lake", "pond", "tanque", "tank"],
    &["bomba", "pump"],
    &["luz", "light", "lights", "lampada", "lamp", "iluminacao"],
    &["galinheiro", "coop", "galinhas", "chicken", "chickens", "hens", "aviario"],
    &["agua", "water"],
    &["caixa", "reservatorio", "cisterna"],
    &["carro", "car", "veiculo", "vehicle", "automovel"],
    &["impressora", "printer"],
    &["camera", "cam", "cameras"],
    &["tomada", "plug", "outlet"],
    &["geladeira", "fridge", "refrigerator"],
    &["freezer", "congelador"],
    &["portao", "gate"],
    &["ventilador", "fan"],
    &["aquecedor", "heater"],
    &["varanda", "porch", "balcony"],
    &["quintal", "yard", "backyard"],
    &["jardim", "garden", "horta"],
    &["entrada", "entrance", "front"],
    &["fundos", "back", "rear"],
    &["inversor", "inverter"],
    &["controlador", "controller"],
    &["bateria", "battery"],
];

fn syn_index() -> &'static HashMap<&'static str, HashSet<&'static str>> {
    static S: OnceLock<HashMap<&'static str, HashSet<&'static str>>> = OnceLock::new();
    S.get_or_init(|| {
        let mut m: HashMap<&'static str, HashSet<&'static str>> = HashMap::new();
        for group in SYNONYMS {
            for w in group.iter() {
                m.entry(w).or_default().extend(group.iter().copied());
            }
        }
        m
    })
}

fn synonyms_has(word: &str, other: &str) -> bool {
    match syn_index().get(word) {
        Some(set) => set.contains(other),
        None => word == other,
    }
}

const FILLER_WORDS: &[&str] = &[
    "o", "a", "os", "as", "do", "da", "dos", "das", "de", "no", "na", "nos", "nas", "em", "um", "uma", "meu", "minha", "seu", "sua",
    "the", "my", "of", "in", "on", "at", "to", "for", "please", "por", "favor", "agora", "now", "ai", "la", "aqui", "pra", "para",
    "that", "this", "esse", "essa", "este", "esta", "aquele", "aquela", "e", "and", "nun", "hey", "ok", "oi", "ola", "ei",
    "pode", "voce", "can", "you", "could", "would", "will", "eu", "quero", "queria", "want", "i", "me", "tambem", "also",
    "all", "todo", "toda", "todos", "todas", "up", "down", "gentileza", "rapidinho", "just", "so", "only",
];

/// Function words skipped when matching a device phrase.
pub fn is_filler(w: &str) -> bool {
    static S: OnceLock<HashSet<&'static str>> = OnceLock::new();
    S.get_or_init(|| FILLER_WORDS.iter().copied().collect()).contains(w)
}

pub fn build_catalog(devices: &[Device]) -> Catalog {
    Catalog {
        devices: devices
            .iter()
            .filter(|d| d.enabled)
            .map(|d| {
                let aliases = d
                    .metadata
                    .as_ref()
                    .and_then(|m| m.get("aliases"))
                    .and_then(Value::as_array)
                    .map(|a| a.iter().filter_map(Value::as_str).map(fold).collect())
                    .unwrap_or_default();
                CatalogDevice {
                    id: d.id.clone(),
                    name: d.name.clone(),
                    kind: d.kind.clone(),
                    name_words: tokens(&d.name).into_iter().filter(|w| !is_filler(w)).collect(),
                    kind_words: kind_words(&d.kind).iter().map(|s| s.to_string()).collect(),
                    aliases,
                }
            })
            .collect(),
    }
}

#[derive(Debug, Clone)]
pub struct DeviceMatch {
    pub device: CatalogDevice,
    pub score: f64,
    pub matched: usize,
    pub total: usize,
    pub name_coverage: f64,
}

fn word_matches<S: AsRef<str>>(word: &str, vocab: &[S]) -> bool {
    vocab.iter().any(|v| {
        let v = v.as_ref();
        synonyms_has(word, v) || similar_word(word, v) || synonyms_has(v, word)
    })
}

pub type TypePred<'a> = &'a dyn Fn(&str) -> bool;

/// Score every device for a phrase like "ar do lab"; name hits weigh more than kind hits.
pub fn score_devices(phrase: &str, catalog: &Catalog, types: Option<TypePred>) -> Vec<DeviceMatch> {
    let folded = fold(phrase);
    let words: Vec<String> = tokens(phrase).into_iter().filter(|w| !is_filler(w)).collect();
    if words.is_empty() {
        return vec![];
    }
    let mut out = vec![];
    for d in &catalog.devices {
        if let Some(p) = types {
            if !p(&d.kind) {
                continue;
            }
        }
        let exact = fold(&d.name) == folded || d.aliases.contains(&folded);
        let (mut matched, mut name_hits) = (0usize, 0usize);
        for w in &words {
            let in_name = word_matches(w, &d.name_words)
                || d.aliases.iter().any(|a| word_matches(w, &a.split(' ').collect::<Vec<_>>()));
            let in_kind = !in_name && word_matches(w, &d.kind_words);
            if in_name {
                matched += 1;
                name_hits += 1;
            } else if in_kind {
                matched += 1;
            }
        }
        if matched == 0 && !exact {
            continue;
        }
        let name_coverage = if d.name_words.is_empty() { 0.0 } else { (name_hits as f64 / d.name_words.len() as f64).min(1.0) };
        let score = if exact { 10.0 } else { matched as f64 / words.len() as f64 + name_hits as f64 * 0.15 + name_coverage * 0.1 };
        out.push(DeviceMatch { device: d.clone(), score, matched, total: words.len(), name_coverage: if exact { 1.0 } else { name_coverage } });
    }
    out.sort_by(|a, b| b.score.partial_cmp(&a.score).unwrap_or(std::cmp::Ordering::Equal));
    out
}

pub enum Resolution {
    Found(CatalogDevice, f64),
    Ambiguous(Vec<CatalogDevice>),
    None,
}

/// Pick one device for a phrase: found only when the best device explains every
/// meaningful word (or all but one of 3+) and clearly beats the runner-up.
pub fn resolve_device(phrase: &str, catalog: &Catalog, types: Option<TypePred>) -> Resolution {
    let scored = score_devices(phrase, catalog, types);
    let Some(best) = scored.first() else { return Resolution::None };
    let second = scored.get(1);
    if best.score >= 10.0 && second.map_or(true, |s| s.score < 10.0) {
        return Resolution::Found(best.device.clone(), 0.97);
    }
    let missing = best.total - best.matched;
    let full_enough = missing == 0 || (best.total >= 3 && missing == 1);
    if !full_enough {
        return if best.matched > 0 { Resolution::Ambiguous(scored.iter().take(3).map(|s| s.device.clone()).collect()) } else { Resolution::None };
    }
    let tie = second.map_or(false, |s| best.score - s.score < 0.12 || (s.matched == best.matched && best.name_coverage < 1.0));
    if tie {
        return Resolution::Ambiguous(
            scored.iter().filter(|s| best.score - s.score < 0.12 || s.matched == best.matched).take(4).map(|s| s.device.clone()).collect(),
        );
    }
    Resolution::Found(best.device.clone(), if missing == 0 { 0.93 } else { 0.82 })
}

/// Devices of some types, e.g. every camera.
pub fn devices_of_type<'a>(catalog: &'a Catalog, pred: TypePred) -> Vec<&'a CatalogDevice> {
    catalog.devices.iter().filter(|d| pred(&d.kind)).collect()
}

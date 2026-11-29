//! Text helpers shared by the catalog and the grammar: accent folding,
//! tokenizing, a cheap language guess and an edit distance for typos.

use std::collections::HashSet;
use std::sync::OnceLock;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Lang {
    Pt,
    En,
}

impl Lang {
    pub fn as_str(self) -> &'static str {
        match self {
            Lang::Pt => "pt",
            Lang::En => "en",
        }
    }
    pub fn parse(v: Option<&str>) -> Option<Lang> {
        match v {
            Some("pt") => Some(Lang::Pt),
            Some("en") => Some(Lang::En),
            _ => None,
        }
    }
}

/// `pick(lang, pt, en)`.
pub fn t<'a>(lang: Lang, pt: &'a str, en: &'a str) -> &'a str {
    if lang == Lang::Pt {
        pt
    } else {
        en
    }
}

fn strip_accent(c: char) -> char {
    match c {
        'à' | 'á' | 'â' | 'ã' | 'ä' | 'å' | 'ā' => 'a',
        'ç' | 'ć' | 'č' => 'c',
        'è' | 'é' | 'ê' | 'ë' | 'ē' | 'ě' => 'e',
        'ì' | 'í' | 'î' | 'ï' | 'ī' => 'i',
        'ñ' | 'ń' => 'n',
        'ò' | 'ó' | 'ô' | 'õ' | 'ö' | 'ō' => 'o',
        'ù' | 'ú' | 'û' | 'ü' | 'ū' | 'ů' => 'u',
        'ý' | 'ÿ' => 'y',
        'š' => 's',
        'ž' => 'z',
        other => other,
    }
}

/// "Câmeras do Galinheiro!" → "cameras do galinheiro" (no accents, lowercase, punctuation → space).
pub fn fold(s: &str) -> String {
    // NFD + drop combining marks, lowercase, drop apostrophes, keep [a-z0-9.,°%\s-].
    let mut a: Vec<char> = Vec::with_capacity(s.len());
    for c in s.chars().flat_map(char::to_lowercase) {
        let c = strip_accent(c);
        if ('\u{300}'..='\u{36f}').contains(&c) {
            continue;
        }
        if matches!(c, '’' | '\'' | '`' | '´') {
            continue;
        }
        let keep = c.is_ascii_lowercase() || c.is_ascii_digit() || matches!(c, '.' | ',' | '°' | '%' | '-') || c.is_whitespace();
        a.push(if keep { c } else { ' ' });
    }
    // (\d)[.,](\d) → $1.$2 (global, non-overlapping)
    let mut i = 0;
    while i + 2 < a.len() {
        if a[i].is_ascii_digit() && (a[i + 1] == '.' || a[i + 1] == ',') && a[i + 2].is_ascii_digit() {
            a[i + 1] = '.';
            i += 3;
        } else {
            i += 1;
        }
    }
    // commas → space
    for c in a.iter_mut() {
        if *c == ',' {
            *c = ' ';
        }
    }
    // a dot survives only between two digits
    let b: Vec<char> = (0..a.len())
        .map(|i| {
            if a[i] == '.' {
                let prev = i > 0 && a[i - 1].is_ascii_digit();
                let next = i + 1 < a.len() && a[i + 1].is_ascii_digit();
                if prev && next {
                    '.'
                } else {
                    ' '
                }
            } else if a[i] == '-' {
                ' '
            } else {
                a[i]
            }
        })
        .collect();
    let s: String = b.into_iter().collect();
    s.split_whitespace().collect::<Vec<_>>().join(" ")
}

pub fn tokens(s: &str) -> Vec<String> {
    fold(s).split(' ').filter(|w| !w.is_empty()).map(str::to_string).collect()
}

fn set(words: &[&'static str]) -> HashSet<&'static str> {
    words.iter().copied().collect()
}

fn pt_markers() -> &'static HashSet<&'static str> {
    static S: OnceLock<HashSet<&'static str>> = OnceLock::new();
    S.get_or_init(|| {
        set(&[
            "o", "os", "as", "do", "da", "dos", "das", "de", "no", "na", "em", "para", "pra", "qual", "quais", "quanto", "quantos",
            "quantas", "como", "esta", "estao", "tem", "liga", "desliga", "ligar", "desligar", "abre", "abrir", "mostra", "que", "significa",
            "aconteceu", "noite", "hoje", "ontem", "bateria", "carro", "tranca", "destranca", "temperatura", "inversor", "ovos", "regras",
            "regra", "agua", "caixa", "nivel", "erro", "falha", "por", "favor", "pode", "voce", "meu", "minha", "ar", "impressora", "pausa",
            "coloca", "poe", "acende", "apaga", "vai", "ir", "tarefas", "alerta", "alertas", "consumo", "gerou", "gerando", "tudo", "e",
            "bom", "boa", "dia", "tarde", "oi", "ola", "obrigado", "obrigada", "sim", "nao", "tchau", "quero", "preciso", "agora",
            "porque", "quando", "onde", "cade", "ta", "isso", "aqui", "ligado", "desligado", "painel", "casa",
        ])
    })
}

fn en_markers() -> &'static HashSet<&'static str> {
    static S: OnceLock<HashSet<&'static str>> = OnceLock::new();
    S.get_or_init(|| {
        set(&[
            "the", "what", "whats", "how", "is", "are", "turn", "on", "off", "switch", "open", "show", "lock", "unlock", "my", "of", "to",
            "battery", "car", "temperature", "inverter", "eggs", "rules", "rule", "water", "tank", "level", "error", "fault", "code", "mean",
            "does", "happened", "overnight", "night", "today", "yesterday", "please", "can", "you", "set", "pause", "resume", "stop", "printer",
            "go", "many", "much", "tasks", "alerts", "status", "did", "solar", "produce", "with", "and", "everything", "light", "lights",
            "good", "morning", "afternoon", "evening", "hi", "hello", "hey", "thanks", "thank", "yes", "yeah", "nope", "bye", "why",
            "when", "where", "now", "want", "need", "right", "this", "that", "here", "panel", "house", "charging",
        ])
    })
}

/// Accents or more Portuguese marker words → pt; otherwise en when English markers win; else the hint.
pub fn detect_lang(text: &str, hint: Lang) -> Lang {
    if text.chars().flat_map(char::to_lowercase).any(|c| "ãõçáéíóúâêô".contains(c)) {
        return Lang::Pt;
    }
    let (mut pt, mut en) = (0, 0);
    for t in tokens(text) {
        if pt_markers().contains(t.as_str()) {
            pt += 1;
        }
        if en_markers().contains(t.as_str()) {
            en += 1;
        }
    }
    if pt > en {
        Lang::Pt
    } else if en > pt {
        Lang::En
    } else {
        hint
    }
}

fn pt_reply() -> &'static HashSet<&'static str> {
    static S: OnceLock<HashSet<&'static str>> = OnceLock::new();
    S.get_or_init(|| {
        set(&[
            "o", "os", "as", "do", "da", "dos", "das", "de", "em", "na", "nas", "nos", "para", "pra", "com", "uma", "um", "que", "e", "nao",
            "esta", "estao", "tem", "voce", "mas", "se", "muito", "mais", "agora", "pode", "sim", "por", "ao", "sao", "ser", "foi", "vai",
            "hoje", "horas", "cerca", "ainda", "quando", "isso", "bateria", "carregando", "ligar", "ligado", "desligado", "sol", "boa", "hora",
        ])
    })
}

fn en_reply() -> &'static HashSet<&'static str> {
    static S: OnceLock<HashSet<&'static str>> = OnceLock::new();
    S.get_or_init(|| {
        set(&[
            "the", "is", "it", "you", "your", "with", "and", "not", "now", "but", "can", "will", "be", "this", "that", "are", "to", "for",
            "of", "in", "yes", "have", "should", "about", "hours", "battery", "charging", "on", "off", "good", "time", "today", "its",
            "there", "run", "would", "still", "when", "at", "from", "than", "until", "wait", "sun",
        ])
    })
}

/// Marker-word counts of a reply, for "did the model answer in the right language?".
pub fn language_score(text: &str) -> (usize, usize) {
    let (mut pt, mut en) = (0, 0);
    for t in tokens(text) {
        if pt_reply().contains(t.as_str()) {
            pt += 1;
        }
        if en_reply().contains(t.as_str()) {
            en += 1;
        }
    }
    (pt, en)
}

/// true when a reply is clearly in the other language (short / neutral replies pass).
pub fn wrong_language(text: &str, lang: Lang) -> bool {
    let (pt, en) = language_score(text);
    match lang {
        Lang::Pt => en >= 2 && en as f64 > pt as f64 * 1.5,
        Lang::En => pt >= 2 && pt as f64 > en as f64 * 1.5,
    }
}

/// Levenshtein distance, capped (returns cap+1 once exceeded).
pub fn edit_distance(a: &str, b: &str, cap: usize) -> usize {
    let a: Vec<char> = a.chars().collect();
    let b: Vec<char> = b.chars().collect();
    if a.len().abs_diff(b.len()) > cap {
        return cap + 1;
    }
    let mut prev: Vec<usize> = (0..=b.len()).collect();
    for i in 1..=a.len() {
        let mut cur = vec![i];
        let mut row_min = i;
        for j in 1..=b.len() {
            let v = (prev[j] + 1).min(cur[j - 1] + 1).min(prev[j - 1] + usize::from(a[i - 1] != b[j - 1]));
            cur.push(v);
            row_min = row_min.min(v);
        }
        if row_min > cap {
            return cap + 1;
        }
        prev = cur;
    }
    prev[b.len()]
}

/// Same word, allowing a typo on longer words and a plural "s".
pub fn similar_word(a: &str, b: &str) -> bool {
    if a == b {
        return true;
    }
    let (la, lb) = (a.chars().count(), b.chars().count());
    if la >= 3 && lb >= 3 && (a == format!("{b}s") || b == format!("{a}s") || a == format!("{b}es") || b == format!("{a}es")) {
        return true;
    }
    if la >= 5 && lb >= 5 {
        return edit_distance(a, b, 1) <= 1;
    }
    false
}

/// First number in the text ("23", "23,5" → 23.5), not glued to a preceding letter.
pub fn first_number(text: &str) -> Option<f64> {
    let f: Vec<char> = fold(text).chars().collect();
    for i in 0..f.len() {
        if !f[i].is_ascii_digit() || (i > 0 && f[i - 1].is_ascii_lowercase()) {
            continue;
        }
        let mut j = i;
        while j < f.len() && f[j].is_ascii_digit() {
            j += 1;
        }
        if j + 1 < f.len() && f[j] == '.' && f[j + 1].is_ascii_digit() {
            j += 1;
            while j < f.len() && f[j].is_ascii_digit() {
                j += 1;
            }
        }
        return f[i..j].iter().collect::<String>().parse().ok();
    }
    None
}

/// `" folded "` contains `" phrase "`.
pub fn has_phrase(folded: &str, phrase: &str) -> bool {
    format!(" {folded} ").contains(&format!(" {phrase} "))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn folds_accents_and_punctuation() {
        assert_eq!(fold("Câmeras do Galinheiro!"), "cameras do galinheiro");
        assert_eq!(fold("Nível da Caixa d'Água"), "nivel da caixa dagua");
        assert_eq!(fold("põe em 24°"), "poe em 24°");
        assert_eq!(fold("23,5 graus."), "23.5 graus");
        assert_eq!(fold("ar-condicionado"), "ar condicionado");
        assert_eq!(first_number("coloca em 23,5"), Some(23.5));
        assert_eq!(first_number("F44 code"), Some(4.0));
    }

    #[test]
    fn detect_lang_on_voice_transcripts() {
        let pt = [
            "Qual a bateria?", "qual a bateria", "Por que a bateria está carregando agora?", "porque a bateria esta carregando agora",
            "Bom dia", "Bom dia, tudo bem?", "Boa tarde", "Oi", "Sim", "Não", "nao", "Obrigado", "Liga o ar do lab",
            "Quanto o painel gerou hoje", "Desliga a bomba", "Tranca o carro, por favor",
        ];
        let en = [
            "What's the battery?", "what is the battery level right now", "Why is the battery charging right now?", "Good morning",
            "Good morning, how are you?", "Hello", "Yes", "Thanks", "Turn on the lab air conditioner", "Switch off the pump",
            "How much did the solar panels produce today?", "Lock the car, please",
        ];
        for s in pt {
            assert_eq!(detect_lang(s, Lang::En), Lang::Pt, "{s}");
        }
        for s in en {
            assert_eq!(detect_lang(s, Lang::Pt), Lang::En, "{s}");
        }
        assert_eq!(detect_lang("ok", Lang::En), Lang::En);
        assert_eq!(detect_lang("ok", Lang::Pt), Lang::Pt);
        assert_eq!(detect_lang("Ac lab", Lang::En), Lang::En);
    }

    #[test]
    fn wrong_language_flags_only_clear_cases() {
        assert!(wrong_language("The battery is charging because the solar is higher than the house load.", Lang::Pt));
        assert!(!wrong_language("A bateria está carregando porque o solar gera mais do que a casa usa.", Lang::Pt));
        assert!(!wrong_language("Câmera Galinheiro: 11 eggs at the last count.", Lang::En));
        assert!(!wrong_language("Sim.", Lang::En));
    }
}

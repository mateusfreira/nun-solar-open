//! Offgrid Library text helpers: language detection, the FTS5 query, fault
//! code keys, PDF page chunking, code-table detection/parsing and the "Ask"
//! prompt shaping. Pure functions, unit-tested below.

use std::collections::HashSet;
use std::sync::OnceLock;

use fancy_regex::Regex as FRegex;
use regex::Regex;
use serde::{Deserialize, Serialize};

fn re(cell: &'static OnceLock<Regex>, pat: &str) -> &'static Regex {
    cell.get_or_init(|| Regex::new(pat).expect("regex"))
}
fn fre(cell: &'static OnceLock<FRegex>, pat: &str) -> &'static FRegex {
    cell.get_or_init(|| FRegex::new(pat).expect("regex"))
}

/// Lowercase, accents stripped ("Tilápia" → "tilapia"), one char per char.
pub fn fold(s: &str) -> String {
    s.chars().map(fold_char).collect()
}

fn fold_char(c: char) -> char {
    let l = c.to_lowercase().next().unwrap_or(c);
    match l {
        'à' | 'á' | 'â' | 'ã' | 'ä' | 'å' => 'a',
        'ç' => 'c',
        'è' | 'é' | 'ê' | 'ë' => 'e',
        'ì' | 'í' | 'î' | 'ï' => 'i',
        'ñ' => 'n',
        'ò' | 'ó' | 'ô' | 'õ' | 'ö' => 'o',
        'ù' | 'ú' | 'û' | 'ü' => 'u',
        'ý' | 'ÿ' => 'y',
        x => x,
    }
}

const PT_WORDS: &[&str] = &[
    "de", "do", "da", "dos", "das", "que", "para", "como", "qual", "quais", "não", "nao", "uma", "um", "com", "meu", "minha", "é", "são", "ser", "está",
    "esta", "tem", "pode", "quando", "onde", "porque", "por", "ao", "na", "no", "nos", "nas", "se", "ou", "mais", "muito", "também", "água", "agua", "devo",
    "fazer", "faço", "faco", "quanto", "quantos", "ideal", "em",
];
const EN_WORDS: &[&str] = &[
    "the", "what", "how", "which", "is", "are", "for", "with", "of", "my", "water", "and", "to", "in", "on", "at", "does", "do", "should", "can", "when",
    "where", "why", "this", "that", "it", "a", "an", "be", "from", "by", "or", "not", "many", "much", "long", "best", "i",
];
const FTS_STOP: &[&str] = &[
    "de", "do", "da", "dos", "das", "que", "para", "como", "qual", "quais", "não", "nao", "uma", "um", "com", "meu", "minha", "é", "são", "ser", "está",
    "esta", "tem", "pode", "quando", "onde", "porque", "por", "ao", "na", "no", "nos", "nas", "se", "ou", "mais", "muito", "também", "devo", "em", "os", "as",
    "eu", "the", "what", "how", "which", "is", "are", "for", "with", "of", "my", "and", "to", "in", "on", "at", "does", "should", "can", "when", "where", "why",
    "this", "that", "it", "an", "be", "from", "by", "or", "not", "i", "do",
];

/// "pt", "en" or "" (undecided).
pub fn detect_language(text: &str) -> &'static str {
    static W: OnceLock<Regex> = OnceLock::new();
    let lower = text.to_lowercase();
    let (mut pt, mut en) = (0, 0);
    for w in re(&W, r"\p{L}+").find_iter(&lower) {
        let w = w.as_str();
        if PT_WORDS.contains(&w) {
            pt += 1;
        } else if EN_WORDS.contains(&w) {
            en += 1;
        }
        if w.chars().any(|c| "ãõçáéíóúâêô".contains(c)) {
            pt += 1;
        }
    }
    if pt == en {
        ""
    } else if pt > en {
        "pt"
    } else {
        "en"
    }
}

/// Free text → a safe FTS5 query: quoted terms joined with OR.
pub fn to_fts_query(text: &str) -> Option<String> {
    static T: OnceLock<Regex> = OnceLock::new();
    let lower = text.to_lowercase();
    let mut unique: Vec<String> = Vec::new();
    for m in re(&T, r"[\p{L}\p{N}]+").find_iter(&lower) {
        let t = m.as_str();
        if (t.chars().count() > 1 || t.chars().any(|c| c.is_ascii_digit())) && !unique.iter().any(|u| u == t) {
            unique.push(t.to_string());
        }
    }
    let content: Vec<&String> = unique.iter().filter(|t| !FTS_STOP.contains(&t.as_str())).collect();
    let picked: Vec<&String> = if content.len() >= 2 { content } else { unique.iter().collect() };
    let picked: Vec<String> = picked.into_iter().take(24).map(|t| format!("\"{t}\"")).collect();
    (!picked.is_empty()).then(|| picked.join(" OR "))
}

/// "01" → "1", "F-08" → "F8", "err 44" → "ERR44".
pub fn normalize_code(code: &str) -> String {
    let compact: String = code.to_uppercase().chars().filter(|c| c.is_ascii_uppercase() || c.is_ascii_digit() || *c == '~').collect();
    let letters: String = compact.chars().take_while(|c| c.is_ascii_uppercase()).collect();
    let rest = &compact[letters.len()..];
    if !rest.is_empty() && rest.chars().all(|c| c.is_ascii_digit()) {
        let digits = rest.trim_start_matches('0');
        let digits = if digits.is_empty() { "0" } else { digits };
        format!("{letters}{digits}")
    } else {
        compact
    }
}

/// Code keys a question may refer to, most specific first.
pub fn code_keys_in_text(text: &str) -> Vec<String> {
    static CW: OnceLock<Regex> = OnceLock::new();
    static A: OnceLock<Regex> = OnceLock::new();
    static B: OnceLock<FRegex> = OnceLock::new();
    let mut keys: Vec<String> = Vec::new();
    let mut push = |k: String| {
        if !k.is_empty() && !keys.contains(&k) {
            keys.push(k);
        }
    };
    let t = re(&CW, r"(?i)\b(?:fault|error|err|warning|alarm|alarme|code|falha|erro|c[óo]digo|aviso|advert[êe]ncia|e)\b").replace_all(text, " ");
    for c in re(&A, r"\b([A-Za-z]{1,4})[-\s]?(\d{1,3})\b").captures_iter(&t) {
        push(normalize_code(&format!("{}{}", &c[1], &c[2])));
        push(normalize_code(&c[2]));
    }
    for c in fre(&B, r"(?<![A-Za-z0-9.,])(\d{1,3})(?![A-Za-z0-9.,%])").captures_iter(&t).flatten() {
        push(normalize_code(c.get(1).map_or("", |m| m.as_str())));
    }
    keys
}

/// "54~65" → every key in the range (≤64 wide); anything else → its own key.
pub fn expand_code_keys(code: &str) -> Vec<String> {
    static R: OnceLock<Regex> = OnceLock::new();
    if let Some(m) = re(&R, r"(?i)^([A-Za-z]*)\s*0*(\d{1,3})\s*(?:~|-|–|to|a|até)\s*([A-Za-z]*)0*(\d{1,3})$").captures(code) {
        let from: i64 = m[2].parse().unwrap_or(0);
        let to: i64 = m[4].parse().unwrap_or(0);
        if to > from && to - from <= 64 {
            let prefix = if m[1].is_empty() { m[3].to_uppercase() } else { m[1].to_uppercase() };
            return (from..=to).map(|n| format!("{prefix}{n}")).collect();
        }
    }
    vec![normalize_code(code)]
}

// ── PDF pages ───────────────────────────────────────────────────────────────

pub const MIN_CHARS_PER_PAGE: usize = 20;

pub fn looks_scanned(pages: &[String]) -> bool {
    let total: usize = pages.iter().map(|p| p.chars().filter(|c| !c.is_whitespace()).count()).sum();
    pages.is_empty() || (total as f64 / pages.len() as f64) < MIN_CHARS_PER_PAGE as f64
}

fn trim_end_chars(l: &[char]) -> &[char] {
    let mut n = l.len();
    while n > 0 && l[n - 1].is_whitespace() {
        n -= 1;
    }
    &l[..n]
}

/// Splits a two-column page (booklet spread or two-column book) on its blank gutter.
pub fn split_spread(layout_text: &str) -> Vec<String> {
    let lines: Vec<Vec<char>> = layout_text.split('\n').map(|l| l.chars().collect()).collect();
    let lens: Vec<usize> = lines.iter().map(|l| trim_end_chars(l).len()).collect();
    let width = lens.iter().copied().max().unwrap_or(0);
    let long = lens.iter().filter(|&&n| n as f64 > width as f64 * 0.7).count();
    if width < 90 || long < 4 {
        return vec![layout_text.to_string()];
    }
    let blank = |col: usize| {
        let reaching: Vec<&Vec<char>> = lines.iter().zip(&lens).filter(|(_, &n)| n > col).map(|(l, _)| l).collect();
        reaching.len() >= 4 && reaching.iter().filter(|l| l[col] == ' ').count() as f64 >= reaching.len() as f64 * 0.9
    };
    let mut best: Option<(usize, usize)> = None;
    let mut c = (width as f64 * 0.3).floor() as usize;
    let end_c = (width as f64 * 0.7).ceil() as usize;
    while c < end_c {
        if blank(c) {
            let mut end = c;
            while end < width && blank(end) {
                end += 1;
            }
            if best.map_or(true, |(_, len)| end - c > len) {
                best = Some((c, end - c));
            }
            c = end;
        }
        c += 1;
    }
    let Some((start, len)) = best.filter(|(_, len)| *len >= 3) else { return vec![layout_text.to_string()] };
    let slice = |l: &[char], a: usize, b: usize| -> String { l[a.min(l.len())..b.min(l.len())].iter().collect() };
    let crosses = |l: &[char]| !slice(l, start, start + len).trim().is_empty();
    let left: Vec<String> = lines
        .iter()
        .map(|l| if crosses(l) { trim_end_chars(l).iter().collect() } else { slice(l, 0, start).trim_end().to_string() })
        .collect();
    let right: Vec<String> = lines.iter().map(|l| if crosses(l) { String::new() } else { slice(l, start + len, l.len()).trim_end().to_string() }).collect();
    if !left.iter().any(|s| !s.is_empty()) || !right.iter().any(|s| !s.is_empty()) {
        return vec![layout_text.to_string()];
    }
    vec![left.join("\n"), right.join("\n")]
}

#[derive(Debug, Clone, PartialEq)]
pub struct Chunk {
    pub page: i64,
    pub content: String,
}

/// ~1200-char chunks per page on line boundaries, overlapping 150 chars.
pub fn chunk_pages(pages: &[String]) -> Vec<Chunk> {
    chunk_pages_sized(pages, 1200, 150)
}

pub fn chunk_pages_sized(pages: &[String], size: usize, overlap: usize) -> Vec<Chunk> {
    static WS: OnceLock<Regex> = OnceLock::new();
    let mut out = Vec::new();
    for (i, raw_page) in pages.iter().enumerate() {
        let raw = split_spread(raw_page).join("\n");
        let text: Vec<String> =
            raw.split('\n').map(|l| re(&WS, r"\s+").replace_all(l, " ").trim().to_string()).filter(|l| !l.is_empty()).collect();
        let text: Vec<char> = text.join("\n").chars().collect();
        if text.is_empty() {
            continue;
        }
        let page = i as i64 + 1;
        if text.len() <= size {
            out.push(Chunk { page, content: text.iter().collect() });
            continue;
        }
        let mut start = 0usize;
        while start < text.len() {
            let mut end = text.len().min(start + size);
            if end < text.len() {
                let upto = end.min(text.len() - 1);
                if let Some(nl) = (0..=upto).rev().find(|&k| text[k] == '\n') {
                    if nl > start + size / 2 {
                        end = nl;
                    }
                }
            }
            out.push(Chunk { page, content: text[start..end].iter().collect::<String>().trim().to_string() });
            if end >= text.len() {
                break;
            }
            start = (end.saturating_sub(overlap)).max(start + 1);
        }
    }
    out
}

// ── Code tables ─────────────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct CodeInput {
    pub page: i64,
    pub kind: String,
    pub code: String,
    #[serde(default)]
    pub table_title: String,
    #[serde(default)]
    pub meaning: String,
    #[serde(default)]
    pub cause: String,
    #[serde(default)]
    pub action: String,
    #[serde(default = "vision")]
    pub source: String,
}
fn vision() -> String {
    "vision".into()
}

pub const MAX_CODE_PAGES: usize = 12;

const ROW_START: &str = r"(?i)^\s*(?:(?:fault|error|err|warning|alarm|code|falha|erro|c[óo]digo)\s*[:#]?\s*)?([A-Za-z]{1,3}-?\d{1,3}|\d{2,3}(?:\s*[~–-]\s*\d{2,3})?)(?![\d.,%°])";

fn row_start() -> &'static FRegex {
    static R: OnceLock<FRegex> = OnceLock::new();
    fre(&R, ROW_START)
}

/// 1-based pages that look like they hold an error/fault code table.
pub fn find_code_table_pages(pages: &[String], max: usize) -> Vec<i64> {
    static K: OnceLock<Regex> = OnceLock::new();
    static RM: OnceLock<Regex> = OnceLock::new();
    static CW: OnceLock<Regex> = OnceLock::new();
    static TW: OnceLock<Regex> = OnceLock::new();
    let keyword = re(&K, r"(?i)\b(faults?|falhas?|errors?|erros?|alarms?|alarmes?|warnings?|advert[êe]ncias?|avisos?|c[óo]digos?|codes?|troubleshoot(?:ing)?|solu[çc][ãa]o de problemas|resolu[çc][ãa]o de problemas)\b");
    let remedy = re(&RM, r"(?i)\b(reinicie|reiniciar|verifique|verificar|substitua|substituir|contate|entre em contato|restart|reboot|check|replace|contact|reduce|reduza)\b");
    let code_word = re(&CW, r"(?i)\b(c[óo]digos?|codes?)\b");
    let table_word = re(&TW, r"(?i)\b(tabela|table|list[ae]?)\b");
    let mut scored: Vec<(i64, i64)> = pages
        .iter()
        .enumerate()
        .filter_map(|(i, text)| {
            let keywords = keyword.find_iter(text).count() as i64;
            let remedies = remedy.find_iter(text).count() as i64;
            let rows = text.split('\n').filter(|l| row_start().is_match(l).unwrap_or(false) && l.trim().chars().count() > 12).count() as i64;
            let mentions = code_word.is_match(text);
            let score = keywords + 2 * rows + 2 * remedies + if mentions && table_word.is_match(text) { 4 } else { 0 };
            let candidate = score >= 14 || (rows >= 4 && keywords + remedies >= 2) || (mentions && keywords >= 6);
            candidate.then_some((i as i64 + 1, score))
        })
        .collect();
    scored.sort_by(|a, b| b.1.cmp(&a.1));
    let mut pages: Vec<i64> = scored.into_iter().take(max).map(|s| s.0).collect();
    pages.sort();
    pages
}

fn kind_from_heading(line: &str, fallback: &str) -> String {
    let l = line.to_lowercase();
    if l.contains("warning") || l.contains("advert") || l.contains("aviso") {
        "warning".into()
    } else if l.contains("alarm") {
        "alarm".into()
    } else if l.contains("fault") || l.contains("falha") {
        "fault".into()
    } else if l.contains("error") || l.contains("erro") {
        "error".into()
    } else {
        fallback.into()
    }
}

/// "first sentence. Rest…" on `.`/`;` followed by whitespace and an uppercase letter or digit.
fn split_sentences(s: &str) -> Vec<String> {
    let chars: Vec<char> = s.chars().collect();
    let mut out = Vec::new();
    let mut cur = String::new();
    let mut i = 0;
    while i < chars.len() {
        let c = chars[i];
        if c.is_whitespace() && i > 0 && (chars[i - 1] == '.' || chars[i - 1] == ';') {
            let mut j = i;
            while j < chars.len() && chars[j].is_whitespace() {
                j += 1;
            }
            if j < chars.len() && (chars[j].is_uppercase() || chars[j].is_ascii_digit()) {
                out.push(std::mem::take(&mut cur));
                i = j;
                continue;
            }
        }
        cur.push(c);
        i += 1;
    }
    out.push(cur);
    out
}

/// Deterministic parse of simple "E10   Solar panel over-voltage …" rows.
pub fn parse_code_rows(page_text: &str, page: i64) -> Vec<CodeInput> {
    static WS: OnceLock<Regex> = OnceLock::new();
    static H1: OnceLock<Regex> = OnceLock::new();
    static H2: OnceLock<Regex> = OnceLock::new();
    static LEAD: OnceLock<Regex> = OnceLock::new();
    static L3: OnceLock<Regex> = OnceLock::new();
    static L2: OnceLock<Regex> = OnceLock::new();
    static UNIT: OnceLock<Regex> = OnceLock::new();
    let mut out = Vec::new();
    let mut kind = "fault".to_string();
    let mut table_title = String::new();
    for block in split_spread(page_text) {
        for raw in block.split('\n') {
            let line = re(&WS, r"\s+").replace_all(raw, " ").trim().to_string();
            if line.is_empty() {
                continue;
            }
            let is_row = row_start().is_match(&line).unwrap_or(false);
            if line.chars().count() < 50
                && line.split(' ').count() <= 6
                && !line.ends_with(['.', ';', ':'])
                && !is_row
                && re(&H1, r"(?i)fault|falha|error|erro|alarm|warning|advert|aviso|c[óo]digo|code").is_match(&line)
                && !re(&H2, r"(?i)meaning|description|descri[çc][ãa]o|information|informa[çc][õo]es|troubleshoot|resolu[çc][ãa]o|solu[çc][ãa]o").is_match(&line)
            {
                table_title = line.clone();
                kind = kind_from_heading(&line, &kind);
                continue;
            }
            let Ok(Some(m)) = row_start().captures(&line) else { continue };
            let whole = m.get(0).unwrap();
            let code: String = m.get(1).unwrap().as_str().chars().filter(|c| !c.is_whitespace()).collect();
            let after = &line[whole.end()..];
            if code.chars().all(|c| c.is_ascii_digit()) && after.starts_with('.') {
                continue;
            }
            let rest = re(&LEAD, r"^[\s:：|–—-]+").replace(after, "").trim().to_string();
            if rest.chars().count() < 8 || !re(&L3, r"[A-Za-zÀ-ÿ]{3}").is_match(&rest) || re(&UNIT, r"(?i)^(kwh|kw|wh|w|v|vdc|vac|a|ah|hz|°c|%|mm|cm|kg|ms|s|min|h)\b").is_match(&rest) {
                continue;
            }
            if re(&L2, r"[A-Za-zÀ-ÿ]{2,}").find_iter(&rest).count() < 2 {
                continue;
            }
            let sentences = split_sentences(&rest);
            out.push(CodeInput {
                page,
                kind: kind.clone(),
                code,
                table_title: table_title.clone(),
                source: "text".into(),
                meaning: sentences[0].trim().to_string(),
                cause: String::new(),
                action: sentences[1..].join(" ").trim().to_string(),
            });
        }
    }
    out
}

pub fn kind_label(kind: &str) -> &'static str {
    match kind {
        "fault" => "Fault code / Código de falha / erro",
        "warning" => "Warning code / Código de advertência / aviso",
        "alarm" => "Alarm code / Código de alarme / alarme",
        "error" => "Error code / Código de erro",
        _ => "Code / Código",
    }
}

/// Searchable chunks made from code rows (so FTS finds them too).
pub fn code_chunks(codes: &[CodeInput]) -> Vec<Chunk> {
    codes
        .iter()
        .map(|c| {
            let title = if c.table_title.is_empty() { String::new() } else { format!(" ({})", c.table_title) };
            let first = format!("{} {}{}: {}", kind_label(&c.kind), c.code, title, c.meaning);
            let content = [first, c.cause.clone(), c.action.clone()].into_iter().filter(|s| !s.is_empty()).collect::<Vec<_>>().join("\n");
            Chunk { page: c.page, content }
        })
        .collect()
}

// ── Ask ─────────────────────────────────────────────────────────────────────

pub const GENERIC_WORDS: &[&str] = &[
    "solar", "inverter", "inversor", "battery", "bateria", "baterias", "controller", "controlador", "smart", "generic", "home", "pump", "bomba", "sensor",
    "manual", "user", "guide", "series", "parallel", "paralelo", "plus", "pro", "mini", "max", "what", "does", "mean", "this", "that", "with", "from", "como",
    "qual", "quais", "erro", "error", "fault", "falha", "code", "codigo", "para", "meu", "minha", "esta", "este", "sobre", "when", "should",
];

fn alnum_words(s: &str) -> Vec<String> {
    static W: OnceLock<Regex> = OnceLock::new();
    re(&W, r"[a-z0-9]+").find_iter(s).map(|m| m.as_str().to_string()).collect()
}

/// Indices of the items a question names by name, brand or model.
pub fn items_mentioned_in(question: &str, items: &[(String, String, String)]) -> Vec<usize> {
    let words: HashSet<String> = alnum_words(&fold(question)).into_iter().filter(|w| w.len() >= 3).collect();
    items
        .iter()
        .enumerate()
        .filter(|(_, (name, brand, model))| {
            alnum_words(&fold(&format!("{name} {brand} {model}")))
                .into_iter()
                .filter(|t| t.len() >= 4 && !GENERIC_WORDS.contains(&t.as_str()) && !t.chars().all(|c| c.is_ascii_digit()))
                .any(|t| words.contains(&t) || words.iter().any(|w| w.len() >= 4 && (t.starts_with(w.as_str()) || w.starts_with(t.as_str()))))
        })
        .map(|(i, _)| i)
        .collect()
}

pub const ASK_SYSTEM: &str = "You answer questions about off-grid solar equipment (inverters, charge controllers, batteries, power stations) using ONLY the manual excerpts provided.
Rules:
- Base every statement on the excerpts. Cite each fact like [1] or [2, p.37] using the excerpt numbers given.
- Excerpts marked \"CODE TABLE ENTRY\" are exact rows of the manual's fault/warning/alarm code table (read from the printed table, so trust them over scrambled page text). For a question about a code, answer from those entries: what the code means, the cause, and the steps the manual recommends. If the same number exists in two tables (e.g. fault code 04 and warning code 04), explain which is which or pick the one the question's wording points to.
- If the excerpts don't contain the answer, say clearly that the manuals in the library don't cover it, and suggest what manual might.
- Be concise and practical. Reply in the same language as the question (English or Brazilian Portuguese).
- Plain text, short paragraphs or simple \"- \" lists. No markdown headings or tables.";

pub const ASK_SYSTEM_LOCAL: &str = "You answer questions about off-grid solar equipment using ONLY the manual excerpts given. Cite the excerpt number like [1].
Excerpts marked \"CODE TABLE ENTRY\" are exact rows of the manual's fault/warning code table: for a question about a code, give its meaning, the cause and the action the manual recommends, from those rows.
If the excerpts don't cover the question, say the library's manuals don't cover it.
Reply in the language of the question (English or Brazilian Portuguese). Plain text, short, no markdown.";

pub fn system_for(provider: &str) -> &'static str {
    if provider == "ollama" {
        ASK_SYSTEM_LOCAL
    } else {
        ASK_SYSTEM
    }
}

#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Excerpt {
    pub doc_id: String,
    pub item_id: String,
    pub page: i64,
    pub doc_title: String,
    pub item_name: String,
    pub snippet: String,
    #[serde(skip)]
    pub content: String,
}

pub const CLAUDE_LIMIT: usize = 12;
const LOCAL_TOTAL: usize = 2400;
const LOCAL_MAX_CODES: usize = 6;
const LOCAL_MAX_FTS: usize = 3;
const LOCAL_FTS_CHARS: usize = 700;

pub fn anchor_words(question: &str) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    for w in alnum_words(&fold(question)) {
        if w.len() >= 4 && !GENERIC_WORDS.contains(&w.as_str()) && !out.contains(&w) {
            out.push(w);
        }
    }
    out
}

fn find_from(hay: &[char], needle: &[char], from: usize) -> Option<usize> {
    if needle.is_empty() || needle.len() > hay.len() {
        return None;
    }
    (from..=hay.len() - needle.len()).find(|&i| hay[i..i + needle.len()] == *needle)
}

/// Cut `content` to ~`max_chars` around the question's anchor words.
pub fn trim_around(content: &str, question: &str, max_chars: usize) -> String {
    let chars: Vec<char> = content.chars().collect();
    if chars.len() <= max_chars {
        return content.to_string();
    }
    let folded: Vec<char> = chars.iter().map(|&c| fold_char(c)).collect();
    let anchors: Vec<Vec<char>> = anchor_words(question).into_iter().map(|w| w.chars().collect()).collect();
    let mut positions: Vec<usize> = Vec::new();
    for w in &anchors {
        let mut i = find_from(&folded, w, 0);
        while let Some(p) = i {
            if positions.len() >= 200 {
                break;
            }
            positions.push(p);
            i = find_from(&folded, w, p + w.len());
        }
    }
    positions.sort();
    let (mut at, mut best): (Option<usize>, usize) = (None, 0);
    for &p in &positions {
        let from = p.saturating_sub(max_chars / 3);
        let to = from + max_chars;
        let hits = anchors.iter().filter(|w| find_from(&folded, w, from).map_or(false, |i| i + w.len() <= to)).count();
        if hits > best {
            best = hits;
            at = Some(p);
        }
    }
    let mut start = at.map_or(0, |p| p.saturating_sub(max_chars / 3));
    let mut end = chars.len().min(start + max_chars);
    if end == chars.len() {
        start = end.saturating_sub(max_chars);
    }
    if start > 0 {
        if let Some(ws) = find_from(&chars, &[' '], start) {
            if ws < start + 40 {
                start = ws + 1;
            }
        }
    }
    if end < chars.len() {
        if let Some(ws) = (0..=end).rev().find(|&k| chars[k] == ' ') {
            if ws + 40 > end {
                end = ws;
            }
        }
    }
    let body: String = chars[start..end].iter().collect();
    format!("{}{}{}", if start > 0 { "…" } else { "" }, body.trim(), if end < chars.len() { "…" } else { "" })
}

/// Which excerpts go into the prompt (code rows first; compact for the local model).
pub fn select_excerpts(code_sources: &[Excerpt], fts_sources: &[Excerpt], provider: &str, question: &str) -> Vec<Excerpt> {
    let fts: Vec<Excerpt> = fts_sources
        .iter()
        .filter(|s| {
            !code_sources.iter().any(|c| {
                let line = c.content.split('\n').nth(1).unwrap_or("\u{0}");
                c.doc_id == s.doc_id && c.page == s.page && s.content.contains(line)
            })
        })
        .cloned()
        .collect();
    if provider != "ollama" {
        return code_sources.iter().cloned().chain(fts).take(CLAUDE_LIMIT).collect();
    }
    let mut out: Vec<Excerpt> = code_sources.iter().take(LOCAL_MAX_CODES).cloned().collect();
    let mut used: usize = out.iter().map(|e| e.content.chars().count()).sum();
    let mut taken = 0;
    let anchors = anchor_words(question);
    let mut ranked: Vec<(usize, usize, Excerpt)> = fts
        .into_iter()
        .enumerate()
        .map(|(i, e)| {
            let f = fold(&e.content);
            (anchors.iter().filter(|w| f.contains(w.as_str())).count(), i, e)
        })
        .collect();
    ranked.sort_by(|a, b| b.0.cmp(&a.0).then(a.1.cmp(&b.1)));
    for (_, _, hit) in ranked {
        if taken >= LOCAL_MAX_FTS {
            break;
        }
        let must = out.is_empty();
        if used >= LOCAL_TOTAL && !must {
            break;
        }
        let mut content = trim_around(&hit.content, question, LOCAL_FTS_CHARS);
        let room = LOCAL_TOTAL.saturating_sub(used);
        if content.chars().count() > room && !must {
            if room < 200 {
                break;
            }
            content = trim_around(&content, question, room);
        }
        used += content.chars().count();
        out.push(Excerpt { content, ..hit });
        taken += 1;
    }
    out
}

pub fn render_prompt(excerpts: &[Excerpt], question: &str) -> String {
    let body = excerpts
        .iter()
        .enumerate()
        .map(|(i, s)| format!("[{}] {} — \"{}\", page {}\n{}", i + 1, s.item_name, s.doc_title, s.page, s.content))
        .collect::<Vec<_>>()
        .join("\n\n---\n\n");
    format!("Manual excerpts:\n\n{body}\n\nQuestion: {question}")
}

// ── Query translation ───────────────────────────────────────────────────────

pub fn translate_system(target: &str) -> String {
    let name = if target == "en" { "English" } else { "Brazilian Portuguese" };
    format!("Translate the user's question into {name} search keywords for a keyword search over technical manuals and books. Give 5 to 10 words: the nouns and technical terms of the question plus the synonyms such texts use (for example ideal → optimum, optimal; raise → culture, farming, growth). Keep units, model names and numbers. Output only the keywords separated by spaces, one line, no quotes, no explanation.")
}

/// Strip quotes, "Translation:" prefixes and extra lines from a model's reply.
pub fn clean_translation(text: &str) -> Option<String> {
    static TH: OnceLock<Regex> = OnceLock::new();
    static PF: OnceLock<Regex> = OnceLock::new();
    let t = re(&TH, r"(?s)<think>.*?</think>").replace_all(text, "").trim().to_string();
    let t = t.lines().map(str::trim).find(|l| !l.is_empty()).unwrap_or("").to_string();
    let t = re(&PF, r"(?i)^(?:translation|tradução|translated question)\s*:\s*").replace(&t, "").to_string();
    let q: &[char] = &['"', '\'', '“', '”', '‘', '’', '«', '»'];
    let t = t.trim_matches(q).trim().to_string();
    (!t.is_empty() && t.chars().count() <= 300).then_some(t)
}

pub fn translation_target(question_lang: &str, doc_langs: &HashSet<String>) -> Option<&'static str> {
    if question_lang == "pt" && doc_langs.contains("en") {
        Some("en")
    } else if question_lang == "en" && doc_langs.contains("pt") {
        Some("pt")
    } else {
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn s(v: &[&str]) -> Vec<String> {
        v.iter().map(|x| x.to_string()).collect()
    }

    #[test]
    fn builds_a_safe_fts_query() {
        assert_eq!(to_fts_query("What is F44 (fault)?").unwrap(), "\"f44\" OR \"fault\"");
        assert_eq!(to_fts_query("what is it").unwrap(), "\"what\" OR \"is\" OR \"it\"");
        assert_eq!(
            to_fts_query("Qual a temperatura ideal da água para a tilápia? What is the ideal water temperature for tilapia?").unwrap(),
            "\"temperatura\" OR \"ideal\" OR \"água\" OR \"tilápia\" OR \"water\" OR \"temperature\" OR \"tilapia\""
        );
        assert_eq!(to_fts_query("\"; DROP").unwrap(), "\"drop\"");
        assert_eq!(to_fts_query("?? !!"), None);
    }

    #[test]
    fn chunks_long_pages_and_keeps_page_numbers() {
        let long = (0..60).map(|i| format!("line {i} {}", "x".repeat(40))).collect::<Vec<_>>().join("\n");
        let chunks = chunk_pages(&[String::from("short page"), long]);
        assert_eq!(chunks[0], Chunk { page: 1, content: "short page".into() });
        assert!(chunks.len() > 2);
        assert!(chunks[1..].iter().all(|c| c.page == 2 && c.content.chars().count() <= 1200));
    }

    #[test]
    fn flags_scanned_pages() {
        assert!(looks_scanned(&s(&["", " ", "12"])));
        assert!(!looks_scanned(&s(&["A real manual page with plenty of words on it, more than twenty characters."])));
    }

    #[test]
    fn splits_a_two_page_spread() {
        let left = [
            "Etapa 1: Ligue todas as unidades e configure o programa 28 do LCD",
            "Etapa 2: desligue todas as unidades",
            "Etapa 3: Ligue todas as unidades sequencialmente",
            "Etapa 4: Ligue todos os disjuntores CA",
        ];
        let right = [
            "Tabela de códigos de falha",
            "A tensão do barramento está muito alta",
            "Falha no soft start do barramento",
            "Reinicie a unidade; se o erro ocorrer novamente",
        ];
        let page = left
            .iter()
            .zip(right)
            .map(|(l, r)| format!("{}{}{}", l, " ".repeat(80 - l.chars().count() + 10), r))
            .collect::<Vec<_>>()
            .join("\n");
        let halves = split_spread(&page);
        assert_eq!(halves.len(), 2);
        assert_eq!(halves[0].split('\n').map(str::trim).collect::<Vec<_>>(), left);
        assert_eq!(halves[1].split('\n').map(str::trim).collect::<Vec<_>>(), right);
        assert_eq!(split_spread("short page\nwith two lines"), vec!["short page\nwith two lines".to_string()]);
        assert!(chunk_pages(&[page])[0].content.contains("Tabela de códigos de falha\nA tensão do barramento está muito alta"));
    }

    const SRNE: &str = "13. System alarms\nSystem alarms   Meaning   Description\nE0   Normal system   No action\nE1   Battery over-discharge   Turn off load output, after the battery voltage rises restore load output\nE2   Battery over-voltage   Stop charging, check and find out the cause of high battery voltage.\nE4   Load short-circuited   Turn off load output\nE10   Solar panel over-voltage   Charging is stopped and resumed when the solar panel voltage is below the safety limit\n1. Check the wiring\n12. Replace the fuse\n99 kWh produced";

    #[test]
    fn normalizes_codes_and_finds_question_codes() {
        assert_eq!(normalize_code("01"), "1");
        assert_eq!(normalize_code("F-08"), "F8");
        assert_eq!(normalize_code("err 44"), "ERR44");
        assert_eq!(normalize_code("54~65"), "54~65");
        assert_eq!(code_keys_in_text("o que e o erro 44 no meu felicity solar?"), s(&["44"]));
        assert_eq!(code_keys_in_text("What does fault F08 mean?"), s(&["F8", "8"]));
        assert_eq!(code_keys_in_text("alarme E10 do SRNE"), s(&["E10", "10"]));
        assert_eq!(code_keys_in_text("código 01 e 2024 e 48V"), s(&["1"]));
        assert!(code_keys_in_text("how do I set the charge voltage?").is_empty());
        assert_eq!(expand_code_keys("54~56"), s(&["54", "55", "56"]));
    }

    #[test]
    fn picks_code_table_pages() {
        let felicity = s(&[
            "Inversor solar\nInstalação\nConecte os cabos da bateria.",
            "Tabela de códigos de falha\nQuando ocorrer um evento de falha, o inversor cortará a saída e o LED de falha ficará aceso.\nCódigo de Falha   Informações da falha   Resolução de Problemas\nA tensão do barramento está muito alta   Reinicie a unidade; se o erro ocorrer novamente, retorne ao centro de reparos.\nFalha no soft start do barramento   Reinicie a unidade; se o erro ocorrer novamente, retorne ao centro de reparos.\nVerifique se a fiação está bem conectada. Substitua o ventilador. Verifique o fluxo de ar.",
            "Especificações\n5000 VA\n48 V\n99 kWh",
        ]);
        assert_eq!(find_code_table_pages(&felicity, MAX_CODE_PAGES), vec![2]);
        assert_eq!(find_code_table_pages(&s(&[SRNE]), MAX_CODE_PAGES), vec![1]);
        assert!(find_code_table_pages(&s(&["Just a page about installation."]), MAX_CODE_PAGES).is_empty());
    }

    #[test]
    fn parses_text_rows() {
        let rows = parse_code_rows(SRNE, 7);
        assert_eq!(rows.iter().map(|r| r.code.as_str()).collect::<Vec<_>>(), vec!["E0", "E1", "E2", "E4", "E10"]);
        assert_eq!((rows[1].page, rows[1].source.as_str(), rows[1].table_title.as_str(), rows[1].kind.as_str()), (7, "text", "13. System alarms", "alarm"));
        assert!(rows[4].meaning.contains("Solar panel over-voltage"));
        assert!(code_chunks(&rows)[4].content.starts_with("Alarm code / Código de alarme / alarme E10 (13. System alarms): Solar panel over-voltage"));
    }

    #[test]
    fn matches_named_equipment() {
        let items = vec![
            ("Felicity IVEM5048 (×2 in parallel)".to_string(), "Felicity Solar".to_string(), "IVEM5048".to_string()),
            ("SRNE Shiner2460 MPPT controller".to_string(), "SRNE".to_string(), "Shiner2460".to_string()),
        ];
        assert_eq!(items_mentioned_in("o que e o erro 44 no meu felicity solar?", &items), vec![0]);
        assert_eq!(items_mentioned_in("alarme E10 no shiner", &items), vec![1]);
        assert!(items_mentioned_in("erro 44 no inversor solar", &items).is_empty());
    }

    #[test]
    fn detects_language_and_translation_target() {
        assert_eq!(detect_language("Qual a temperatura ideal da água?"), "pt");
        assert_eq!(detect_language("What is the ideal water temperature?"), "en");
        assert_eq!(detect_language("erro 44"), "");
        let en: HashSet<String> = ["en".to_string()].into();
        assert_eq!(translation_target("pt", &en), Some("en"));
        assert_eq!(translation_target("en", &en), None);
        assert_eq!(translation_target("", &en), None);
    }

    #[test]
    fn cleans_translations() {
        assert_eq!(clean_translation("Translation: \"optimum water temperature tilapia\"\nextra").unwrap(), "optimum water temperature tilapia");
        assert_eq!(clean_translation("<think>hmm</think>\n  growth tilapia  "), Some("growth tilapia".into()));
        assert_eq!(clean_translation("   "), None);
    }

    fn ex(content: &str, page: i64) -> Excerpt {
        Excerpt { doc_id: "d".into(), item_id: "i".into(), page, doc_title: "T".into(), item_name: "I".into(), snippet: String::new(), content: content.into() }
    }

    #[test]
    fn trims_around_the_question_words() {
        let content = format!("{} tilapia optimum temperature 25 to 30 degrees {}", "intro ".repeat(200), "tail ".repeat(200));
        let cut = trim_around(&content, "tilapia temperature", 120);
        assert!(cut.contains("optimum temperature"));
        assert!(cut.starts_with('…') && cut.ends_with('…'));
        assert!(cut.chars().count() <= 124);
        assert_eq!(trim_around("short", "x", 100), "short");
    }

    #[test]
    fn local_selection_puts_codes_first_within_budget() {
        let codes = vec![ex("CODE TABLE ENTRY — fault code 44\nMeaning: firmware", 2)];
        let fts: Vec<Excerpt> = (0..6).map(|i| ex(&format!("firmware {} {}", i, "word ".repeat(300)), 3 + i)).collect();
        let local = select_excerpts(&codes, &fts, "ollama", "erro 44 firmware");
        assert!(local[0].content.starts_with("CODE TABLE ENTRY"));
        assert!(local.len() <= 1 + 3);
        assert!(local.iter().map(|e| e.content.chars().count()).sum::<usize>() <= 2400 + 10);
        let claude = select_excerpts(&codes, &fts, "claude", "erro 44");
        assert_eq!(claude.len(), 7);
        assert!(render_prompt(&claude[..1], "q?").starts_with("Manual excerpts:\n\n[1] I — \"T\", page 2\nCODE TABLE ENTRY"));
    }
}

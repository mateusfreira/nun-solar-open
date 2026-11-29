//! Guards for model answers: strip leaked reasoning, check the language, catch
//! "asking back", pick the read-only tool to ground a question before the
//! model speaks. Also markdown → plain text for speech / chat messages.

use std::sync::OnceLock;

use regex::Regex;
use serde_json::{json, Map, Value};

use super::intents::ParseResult;
use super::text::{fold, t, wrong_language, Lang};
use super::topics::find_topic;

macro_rules! re {
    ($name:ident, $pat:expr) => {
        fn $name() -> &'static Regex {
            static R: OnceLock<Regex> = OnceLock::new();
            R.get_or_init(|| Regex::new($pat).expect("regex"))
        }
    };
}

/// JSON.stringify of an args map (keys in insertion order are not preserved; sorted).
fn js_json(v: &Map<String, Value>) -> String {
    serde_json::to_string(v).unwrap_or_default()
}

/// A short hint for the model from what Tier 1 half-recognised.
pub fn hint_for(p: &ParseResult) -> Option<String> {
    if let Some(c) = p.candidates.as_ref().filter(|c| !c.is_empty()) {
        return Some(format!("the device may be one of: {}", c.iter().map(|(_, n)| n.as_str()).collect::<Vec<_>>().join(", ")));
    }
    if let Some(it) = p.intent.as_ref().filter(|i| i.confidence >= 0.4) {
        return Some(format!("maybe {} {}", it.tool, js_json(&it.args)));
    }
    None
}

re!(re_think_block, r"<think>[\s\S]*?</think>");

/// Drop reasoning a model leaks: <think>…</think> blocks, or everything before a lone </think>.
pub fn clean_reply(text: &str) -> String {
    let mut s = re_think_block().replace_all(text, "").into_owned();
    if let Some(i) = s.rfind("</think>") {
        s = s[i + "</think>".len()..].to_string();
    }
    s.replace("**", "").trim().to_string()
}

re!(re_user_ref, r"(?i)\b(the user|o usu[aá]rio|user is asking|user wants|user asks)\b");
re!(re_lead, r"(?i)^(okay|ok|alright|hmm+|so|well|let me|let's|first|we need|i need|i should|i will|wait)\b[,.\s]");
re!(re_plan, r"(?i)\b(let me|i need to|we need to|i should|i will check|i'll check)\b");

/// "Okay, the user is asking…" — reasoning written as the answer.
pub fn is_reasoning_leak(text: &str) -> bool {
    if re_user_ref().is_match(text) {
        return true;
    }
    re_lead().is_match(text) && re_plan().is_match(text)
}

re!(re_claim_pt, r"^(ok[,.!]?\s+)?(pronto[,.!]?\s+)?(liguei|desliguei|acendi|apaguei|tranquei|destranquei|travei|destravei|pausei|retomei|cancelei|ajustei|coloquei|mudei|ativei|desativei)\b");
re!(re_claim_en, r"\b(turned (on|off)|switched (on|off)|i (locked|unlocked|paused|resumed|stopped|set|changed|enabled|disabled))\b");
re!(re_claim_done, r"^(done|ok)[,.!]?\s+(turned|switched|locked|unlocked)\b");

/// "Desliguei o ar", "I locked the car": a reply that says a device action was done.
pub fn claims_action(text: &str) -> bool {
    let f = fold(text);
    re_claim_pt().is_match(&f) || re_claim_en().is_match(&f) || re_claim_done().is_match(&f)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReplyProblem {
    Empty,
    Leak,
    Lang,
    Asked,
    Claimed,
}

re!(re_ends_question, r"\?\s*$");

/// What is wrong with a model reply, if anything.
pub fn reply_problem(reply: &str, lang: Lang, had_tool: bool, had_command: bool) -> Option<ReplyProblem> {
    if reply.is_empty() {
        return Some(ReplyProblem::Empty);
    }
    if is_reasoning_leak(reply) {
        return Some(ReplyProblem::Leak);
    }
    if !had_command && claims_action(reply) {
        return Some(ReplyProblem::Claimed);
    }
    if wrong_language(reply, lang) {
        return Some(ReplyProblem::Lang);
    }
    if !had_tool && re_ends_question().is_match(reply) {
        return Some(ReplyProblem::Asked);
    }
    None
}

pub fn nudge_for(problem: ReplyProblem, lang: Lang) -> &'static str {
    match problem {
        ReplyProblem::Claimed => t(
            lang,
            "Você não executou nenhum comando. Para ligar/desligar algo, chame device_command com o nome do aparelho; não diga que fez algo que não fez.",
            "You did not run any command. To switch something, call device_command with the device name; never say you did something you did not do.",
        ),
        ReplyProblem::Asked | ReplyProblem::Empty => {
            t(lang, "Não me pergunte: chame as ferramentas para obter os dados e responda em até 2 frases.", "Do not ask me: call the tools to get the data, then answer in at most 2 sentences.")
        }
        _ => t(
            lang,
            "Responda de novo somente em português do Brasil, em até 2 frases, só com números das ferramentas, sem raciocínio.",
            "Answer again in English only, in at most 2 sentences, using only numbers from the tools, no reasoning.",
        ),
    }
}

const READ_ONLY: &[&str] = &["get_state", "query_history", "library", "cameras", "sisteminha", "energy_advice", "battery_runtime", "forecast", "rentals"];

re!(re_tomorrow, r"\b(amanha|tomorrow)\b");
re!(re_day_after, r"depois de amanha|day after tomorrow");

/// The read-only tool to run before the model answers, if Tier 1 got close enough to know it.
pub fn prefetch_for(parsed: &ParseResult, text: &str) -> Option<(String, Map<String, Value>)> {
    if let Some(it) = parsed.intent.as_ref().filter(|i| READ_ONLY.contains(&i.tool) && i.confidence >= 0.4) {
        let mut args = it.args.clone();
        args.remove("phrase");
        let topic = args.get("topic").and_then(Value::as_str).unwrap_or("");
        if it.tool == "get_state" && ["battery", "solar", "consumption", "grid"].contains(&topic) && args.get("device").map_or(true, |d| d.is_null() || d == "") {
            return Some(("get_state".into(), energy_args()));
        }
        if it.tool == "get_state" && args.get("scope").and_then(Value::as_str) == Some("device") && args.get("device").map_or(true, |d| d.is_null() || d == "") {
            return None;
        }
        return Some((it.tool.to_string(), args));
    }
    let f = fold(text);
    if re_tomorrow().is_match(&f) {
        let day = if re_day_after().is_match(&f) { "day_after" } else { "tomorrow" };
        return Some(("forecast".into(), super::intents::obj(json!({"day": day}))));
    }
    let topic = find_topic(&f)?;
    if ["battery", "solar", "consumption", "grid"].contains(&topic.key) {
        return Some(("get_state".into(), energy_args()));
    }
    Some(("get_state".into(), super::intents::obj(json!({"scope": "topic", "topic": topic.key}))))
}

fn energy_args() -> Map<String, Value> {
    super::intents::obj(json!({"scope": "energy"}))
}

/// Said when a model keeps claiming an action it never ran.
pub fn no_action_taken(lang: Lang) -> &'static str {
    t(lang, "Não executei nenhum comando. Diga o aparelho, por exemplo: \"desliga o ar do lab\".", "I did not run any command. Name the device, for example: \"turn off the lab AC\".")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn claims_and_problems() {
        for (s, lang) in [("Desliguei Ac lab.", Lang::Pt), ("Pronto, liguei o ar do quarto.", Lang::Pt), ("Ok, tranquei o carro.", Lang::Pt), ("Turned off the lab AC.", Lang::En), ("I locked the car.", Lang::En)] {
            assert!(claims_action(s), "{s}");
            assert_eq!(reply_problem(s, lang, false, false), Some(ReplyProblem::Claimed), "{s}");
            assert_eq!(reply_problem(s, lang, true, true), None, "{s}");
        }
        for s in ["A bateria está em 77 %.", "O ar do lab está desligado.", "The car is locked."] {
            assert!(!claims_action(s), "{s}");
        }
    }

    #[test]
    fn strips_leaked_reasoning() {
        assert_eq!(clean_reply("Okay, the user wants the battery.\n</think>\nBateria em 77 %."), "Bateria em 77 %.");
        assert_eq!(clean_reply("<think>x</think> Sim."), "Sim.");
        assert!(is_reasoning_leak("Okay, the user is asking about the battery. Let me check."));
        assert!(!is_reasoning_leak("A bateria está em 77 %."));
    }

    #[test]
    fn prefetches_energy_for_battery_questions() {
        let p = ParseResult::no_match(Lang::Pt);
        let (tool, args) = prefetch_for(&p, "por que a bateria está carregando agora?").unwrap();
        assert_eq!(tool, "get_state");
        assert_eq!(Value::Object(args), json!({"scope": "energy"}));
        assert!(prefetch_for(&ParseResult { reason: None, ..ParseResult::no_match(Lang::Pt) }, "me conta uma piada").is_none());
    }

}

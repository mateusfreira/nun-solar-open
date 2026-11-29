//! The pipeline: Tier 1 (intent engine, instant) → Tier 3 (local Ollama with
//! tool calling, streamed; or Claude when selected). Every step is reported as
//! an event so the dashboard can show it live; the HTTP endpoint just collects
//! the final reply.

use std::sync::Arc;
use std::time::{Duration, Instant};

use nunsolar_core::Device;
use serde_json::{json, Map, Value};
use tokio::sync::mpsc::UnboundedSender;

use super::answers::{clarify_device, hours_text, is_needs_confirm, num, render_answer, watts};
use super::catalog::build_catalog;
use super::energy::energy_snapshot;
use super::guards::{clean_reply, hint_for, no_action_taken, nudge_for, prefetch_for, reply_problem, ReplyProblem};
use super::intents::{parse_utterance, ParseResult};
use super::llm::{call_claude, ollama_messages, ClaudeRequest, OllamaErrorKind, OllamaRequest};
use super::support::{build_system_prompt, extra_tool_defs, tool_defs, Abort, Slots};
use super::text::{detect_lang, t, Lang};
use super::tools::{execute_tool, ToolDeps, ToolOpts};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Provider {
    Local,
    Claude,
}

#[derive(Debug, Clone)]
pub struct Llm {
    pub provider: Provider,
    pub ollama_url: String,
    pub ollama_model: String,
    pub anthropic_api_key: String,
    pub anthropic_model: String,
    pub anthropic_base: String,
}

pub struct PipelineDeps {
    pub tools: ToolDeps,
    pub llm: Llm,
    pub slots: Arc<Slots>,
    pub http: reqwest::Client,
    pub ollama_timeout: Duration,
    pub max_tool_rounds: usize,
    /// How long a question waits in line for the local model before the "busy" answer.
    pub slot_wait: Duration,
}

#[derive(Default)]
pub struct Request {
    pub text: String,
    /// (role, content), already filtered to user/assistant text turns.
    pub history: Vec<(String, String)>,
    pub lang: Option<Lang>,
    pub user: Option<String>,
    pub confirm: Option<(String, String)>,
    pub last_device: Option<(String, String)>,
    pub skip_tier1: bool,
    pub provider: Option<Provider>,
    pub abort: Arc<Abort>,
    pub events: Option<UnboundedSender<Value>>,
}

#[derive(Debug, Clone)]
pub struct Outcome {
    pub reply: String,
    pub actions: Vec<Value>,
    pub tier: u8,
    pub ms: i64,
    pub lang: Lang,
    pub model: Option<String>,
}

struct Run<'a> {
    deps: &'a PipelineDeps,
    req: &'a Request,
    started: Instant,
    actions: Vec<Value>,
    lang: Lang,
}

impl<'a> Run<'a> {
    fn ms(&self) -> i64 {
        self.started.elapsed().as_millis() as i64
    }
    fn emit(&self, mut e: Value) {
        if let Some(tx) = &self.req.events {
            e["ms"] = json!(self.ms());
            let _ = tx.send(e);
        }
    }
    fn finish(&mut self, reply: String, tier: u8, model: Option<String>) -> Outcome {
        let mut a = json!({"type": "answer", "tier": tier, "text": reply});
        if let Some(m) = &model {
            a["model"] = json!(m);
        }
        self.emit(a);
        let mut d = json!({"type": "done", "tier": tier, "reply": reply, "actions": self.actions, "lang": self.lang.as_str()});
        if let Some(m) = &model {
            d["model"] = json!(m);
        }
        self.emit(d);
        Outcome { reply, actions: std::mem::take(&mut self.actions), tier, ms: self.ms(), lang: self.lang, model }
    }
    async fn run_tool(&mut self, tier: u8, tool: &str, args: &Map<String, Value>, confirm_token: Option<String>) -> Value {
        let opts = ToolOpts { user: self.req.user.clone(), from_model: tier == 3 && confirm_token.is_none(), confirm_token, lang: Some(self.lang) };
        let result = execute_tool(&self.deps.tools, tool, args, &opts).await;
        self.actions.push(json!({"tool": tool, "input": args, "output": result}));
        self.emit(json!({"type": "tool", "tier": tier, "tool": tool, "args": args, "result": result}));
        if is_needs_confirm(&result) {
            self.emit(json!({"type": "confirm", "tier": tier, "tool": tool, "summary": result["summary"], "confirmToken": result["confirmToken"], "args": result["args"]}));
        }
        result
    }
    fn answer(&self, tool: &str, args: &Map<String, Value>, result: &Value) -> String {
        render_answer(tool, &Value::Object(args.clone()), result, self.lang, &self.deps.tools.tz)
    }
}

/// One line of live numbers for the model ("battery 77%, solar 1.2 kW, load 800 W").
pub fn live_summary(deps: &ToolDeps) -> String {
    let e = energy_snapshot(deps);
    let mut parts = vec![];
    if let Some(soc) = e.soc_pct {
        let rt = match (e.runtime_h, e.house_w) {
            (Some(h), Some(w)) => format!(" (~{} left at the current {} house load, no sun)", hours_text(h, Lang::En), watts(w, Lang::En)),
            _ => String::new(),
        };
        let flow = match e.battery_w {
            Some(b) if b.abs() >= 20.0 => format!(", {} {}", if b > 0.0 { "charging" } else { "discharging" }, watts(b, Lang::En)),
            _ => String::new(),
        };
        parts.push(format!("battery {}%{rt}{flow}", num(soc, Lang::En, 0)));
    }
    if let Some(pv) = e.pv_w {
        parts.push(format!("solar {}", watts(pv, Lang::En)));
    }
    if let Some(h) = e.house_w {
        parts.push(format!("house load {}", watts(h, Lang::En)));
    }
    parts.join("; ")
}

/// Answer when no model can take over: a clarification, or what Tier 1 can do.
fn fallback_reply(p: &ParseResult, lang: Lang, busy: bool) -> String {
    let cands = p.candidates.clone().unwrap_or_default();
    if p.reason == Some("ambiguous_device") && !cands.is_empty() {
        return clarify_device(&cands, lang);
    }
    if p.reason == Some("unsupported") && !cands.is_empty() {
        let n = &cands[0].1;
        return if lang == Lang::Pt { format!("{n} não aceita esse comando.") } else { format!("{n} doesn't support that command.") };
    }
    if busy {
        return t(
            lang,
            "O modelo local no mac-server está ocupado agora; tente de novo em um minuto. Comandos e perguntas de status funcionam na hora.",
            "The local model on mac-server is busy right now; try again in a minute. Commands and status questions still work instantly.",
        )
        .into();
    }
    t(
        lang,
        "O modelo local está indisponível (mac-server fora do ar), então não consigo responder perguntas abertas agora. Comandos e status funcionam: tente \"qual a bateria?\" ou \"liga o ar do lab\".",
        "The local model is unavailable (mac-server unreachable), so I can't answer open questions right now. Commands and status still work: try \"what's the battery?\" or \"turn on the lab ac\".",
    )
    .into()
}

fn parse_for(devices: &[Device], text: &str, lang: Option<Lang>, last: Option<(String, String)>, skip: bool) -> ParseResult {
    if skip {
        return ParseResult::no_match(detect_lang(text, lang.unwrap_or(Lang::Pt)));
    }
    parse_utterance(text, &build_catalog(devices), lang, last)
}

pub async fn run_assistant(deps: &PipelineDeps, req: &Request) -> Outcome {
    let text = req.text.trim().to_string();
    let mut run = Run { deps, req, started: Instant::now(), actions: vec![], lang: req.lang.unwrap_or_else(|| detect_lang(&text, Lang::Pt)) };

    // A confirmed risky action: run the stored args, answer from the template.
    if let Some((tool, token)) = &req.confirm {
        let result = run.run_tool(1, tool, &Map::new(), Some(token.clone())).await;
        let reply = run.answer(tool, &Map::new(), &result);
        return run.finish(reply, 1, None);
    }

    // ── Tier 1 ──
    let devices = deps.tools.enabled_devices();
    let parsed = parse_for(&devices, &text, req.lang, req.last_device.clone(), req.skip_tier1);
    run.lang = parsed.lang;
    let mut ev = json!({"type": "intent", "tier": 1, "escalate": parsed.escalate, "lang": run.lang.as_str()});
    if let Some(i) = &parsed.intent {
        ev["tool"] = json!(i.tool);
        ev["args"] = Value::Object(i.args.clone());
        ev["confidence"] = json!(i.confidence);
    }
    if let Some(r) = parsed.reason {
        ev["reason"] = json!(r);
    }
    run.emit(ev);
    if let (false, Some(i)) = (parsed.escalate, &parsed.intent) {
        let result = run.run_tool(1, i.tool, &i.args, None).await;
        let reply = run.answer(i.tool, &i.args, &result);
        return run.finish(reply, 1, None);
    }

    // ── Tier 3 ──
    let llm = &deps.llm;
    let provider = req.provider.unwrap_or(llm.provider);
    if provider == Provider::Claude {
        if llm.anthropic_api_key.is_empty() {
            let r = fallback_reply(&parsed, run.lang, false);
            return run.finish(r, 3, None);
        }
        let reply = tokio::select! {
            r = claude_loop(&mut run, &parsed, &devices, &text) => r,
            _ = req.abort.cancelled() => String::new(),
        };
        return run.finish(reply, 3, Some(llm.anthropic_model.clone()));
    }
    if llm.ollama_url.is_empty() {
        let r = fallback_reply(&parsed, run.lang, false);
        return run.finish(r, 3, None);
    }
    let permit = match deps.slots.try_acquire() {
        Some(p) => p,
        None => {
            run.emit(json!({"type": "status", "tier": 3, "text": t(run.lang, "na fila do mac-server…", "waiting for mac-server…")}));
            match deps.slots.acquire(deps.slot_wait, &req.abort).await {
                Some(p) => p,
                None => {
                    let r = fallback_reply(&parsed, run.lang, true);
                    return run.finish(r, 3, None);
                }
            }
        }
    };
    let out = tokio::select! {
        r = ollama_loop(&mut run, &parsed, &devices, &text) => r,
        _ = req.abort.cancelled() => Err(None),
    };
    drop(permit);
    match out {
        Ok((reply, model)) => run.finish(reply, 3, model),
        // The client dropped this turn (barge-in / new question): nobody is listening.
        Err(None) => run.finish(String::new(), 3, None),
        Err(Some(kind)) => {
            tracing::warn!("assistant Tier 3 failed: {kind:?}");
            let r = if kind == OllamaErrorKind::ModelMissing {
                if run.lang == Lang::Pt {
                    format!("O modelo {} não está instalado no mac-server.", llm.ollama_model)
                } else {
                    format!("Model {} is not installed on mac-server.", llm.ollama_model)
                }
            } else {
                fallback_reply(&parsed, run.lang, false)
            };
            run.finish(r, 3, None)
        }
    }
}

type LoopResult = Result<(String, Option<String>), Option<OllamaErrorKind>>;

async fn ollama_loop(run: &mut Run<'_>, parsed: &ParseResult, devices: &[Device], text: &str) -> LoopResult {
    let deps = run.deps;
    let llm = &deps.llm;
    let lang = run.lang;
    run.emit(json!({"type": "status", "tier": 3, "text": t(lang, "pensando no mac-server…", "thinking on mac-server…")}));
    let system = build_system_prompt(devices, &live_summary(&deps.tools), hint_for(parsed).as_deref(), lang == Lang::Pt);
    let mut messages: Vec<Value> = vec![json!({"role": "system", "content": system})];
    let hist = &run.req.history;
    for (role, content) in hist.iter().skip(hist.len().saturating_sub(4)) {
        messages.push(json!({"role": role, "content": content.chars().take(400).collect::<String>()}));
    }
    messages.push(json!({"role": "user", "content": text}));
    let mut last_tool: Option<(String, Map<String, Value>, Value)> = None;
    let mut command_ran = false;
    let tool_message = |run: &Run, name: &str, args: &Map<String, Value>, result: &Value| -> Value {
        let content = serde_json::to_string(&json!({"answer": run.answer(name, args, result), "data": result})).unwrap_or_default();
        json!({"role": "tool", "tool_name": name, "content": content.chars().take(1500).collect::<String>()})
    };

    // Ground the model before it speaks: the read-only tool Tier 1 half-recognised.
    if let Some((tool, args)) = prefetch_for(parsed, text) {
        let result = run.run_tool(3, &tool, &args, None).await;
        if !is_needs_confirm(&result) {
            messages.push(json!({"role": "assistant", "content": "", "tool_calls": [{"function": {"name": tool, "arguments": args}}]}));
            messages.push(tool_message(run, &tool, &args, &result));
            last_tool = Some((tool, args, result));
        }
    }

    let defs = tool_defs();
    let mut model: Option<String> = None;
    let mut retried = false;
    let rounds = deps.max_tool_rounds;
    let tx = run.req.events.clone();
    let started = run.started;
    for round in 0..=rounds {
        let mut on_token = |tok: &str| {
            if let Some(tx) = &tx {
                let _ = tx.send(json!({"type": "token", "tier": 3, "ms": started.elapsed().as_millis() as i64, "text": tok}));
            }
        };
        let res = ollama_messages(
            &deps.http,
            OllamaRequest {
                url: &llm.ollama_url,
                model: &llm.ollama_model,
                messages: &messages,
                tools: if round < rounds { Some(&defs) } else { None },
                num_predict: 220,
                num_ctx: 4096,
                temperature: 0.2,
                timeout: deps.ollama_timeout,
            },
            &mut on_token,
        )
        .await
        .map_err(|e| {
            tracing::warn!("assistant Tier 3: {e}");
            Some(e.kind)
        })?;
        model = Some(res.model.clone());
        if res.tool_calls.is_empty() {
            let reply = clean_reply(&res.text);
            let problem = reply_problem(&reply, lang, last_tool.is_some(), command_ran);
            let Some(problem) = problem else { return Ok((reply, model)) };
            if !retried && round < rounds {
                // One corrective turn: wrong language / leaked reasoning / asked instead of a tool.
                retried = true;
                run.emit(json!({"type": "status", "tier": 3, "text": t(lang, "conferindo a resposta…", "checking the answer…")}));
                messages.push(json!({"role": "assistant", "content": res.text}));
                messages.push(json!({"role": "user", "content": nudge_for(problem, lang)}));
                continue;
            }
            if problem == ReplyProblem::Asked && !reply.is_empty() {
                return Ok((reply, model));
            }
            if problem == ReplyProblem::Claimed {
                return Ok((no_action_taken(lang).into(), model));
            }
            if let Some((n, a, r)) = &last_tool {
                return Ok((run.answer(n, a, r), model));
            }
            return Ok((t(lang, "Desculpe, o modelo local não deu uma resposta confiável. Tente perguntar de outro jeito.", "Sorry, the local model didn't give a reliable answer. Try asking another way.").into(), model));
        }
        let calls_json: Vec<Value> = res.tool_calls.iter().map(|(n, a)| json!({"function": {"name": n, "arguments": a}})).collect();
        messages.push(json!({"role": "assistant", "content": res.text, "tool_calls": calls_json}));
        for (name, args) in res.tool_calls.iter().take(3) {
            let result = run.run_tool(3, name, args, None).await;
            // A risky action waits for the user, not for the model.
            if is_needs_confirm(&result) {
                return Ok((run.answer(name, args, &result), model));
            }
            if name == "device_command" || name == "rules" {
                command_ran = true;
            }
            messages.push(tool_message(run, name, args, &result));
            last_tool = Some((name.clone(), args.clone(), result));
        }
    }
    if let Some((n, a, r)) = &last_tool {
        return Ok((run.answer(n, a, r), model));
    }
    Ok((t(lang, "Não consegui terminar isso.", "I couldn't finish that.").into(), model))
}

/// Claude backend for Tier 3: same tools (plus telegram_send), in-process.
async fn claude_loop(run: &mut Run<'_>, parsed: &ParseResult, devices: &[Device], text: &str) -> String {
    let deps = run.deps;
    let llm = &deps.llm;
    let lang = run.lang;
    let tools: Vec<Value> = tool_defs()
        .into_iter()
        .chain(extra_tool_defs())
        .map(|t| json!({"name": t["function"]["name"], "description": t["function"]["description"], "input_schema": t["function"]["parameters"]}))
        .collect();
    // As in the original, the Claude prompt keeps the default reply language line.
    let system = build_system_prompt(devices, &live_summary(&deps.tools), hint_for(parsed).as_deref(), true);
    let hist = &run.req.history;
    let mut messages: Vec<Value> = hist.iter().skip(hist.len().saturating_sub(6)).map(|(r, c)| json!({"role": r, "content": c})).collect();
    messages.push(json!({"role": "user", "content": text}));
    run.emit(json!({"type": "status", "tier": 3, "text": t(lang, "pensando (Claude)…", "thinking (Claude)…")}));
    for _ in 0..5 {
        let req = ClaudeRequest { base: &llm.anthropic_base, api_key: &llm.anthropic_api_key, model: &llm.anthropic_model, system: &system, tools: &tools, messages: &messages, max_tokens: 600 };
        let resp = match call_claude(&deps.http, &req).await {
            Ok(r) => r,
            Err(e) => {
                tracing::warn!("assistant Claude failed: {e}");
                return if lang == Lang::Pt { format!("Claude falhou: {e}") } else { format!("Claude failed: {e}") };
            }
        };
        let content = resp.get("content").cloned().unwrap_or(json!([]));
        messages.push(json!({"role": "assistant", "content": content}));
        let blocks = content.as_array().cloned().unwrap_or_default();
        let uses: Vec<&Value> = blocks.iter().filter(|c| c["type"] == "tool_use").collect();
        if uses.is_empty() {
            let s = blocks.iter().filter(|c| c["type"] == "text").filter_map(|c| c["text"].as_str()).collect::<Vec<_>>().join("\n").trim().to_string();
            return if s.is_empty() { "…".into() } else { s };
        }
        let mut results = vec![];
        for u in uses {
            let name = u["name"].as_str().unwrap_or("").to_string();
            let input = u["input"].as_object().cloned().unwrap_or_default();
            let out = run.run_tool(3, &name, &input, None).await;
            if is_needs_confirm(&out) {
                return run.answer(&name, &input, &out);
            }
            let s = serde_json::to_string(&out).unwrap_or_default();
            results.push(json!({"type": "tool_result", "tool_use_id": u["id"], "content": s.chars().take(4000).collect::<String>()}));
        }
        messages.push(json!({"role": "user", "content": results}));
    }
    t(lang, "Não consegui terminar isso.", "I couldn't finish that.").into()
}

/// What the browser model (Tier 2) needs to answer like Tier 3.
pub fn model_prompt(tools: &ToolDeps, text: &str, lang: Option<Lang>, skip_tier1: bool, last: Option<(String, String)>) -> Value {
    let devices = tools.enabled_devices();
    let parsed = parse_for(&devices, text, lang, last, skip_tier1);
    let defs: Vec<Value> = tool_defs()
        .iter()
        .map(|t| {
            let params: Vec<String> = t["function"]["parameters"]["properties"].as_object().map(|m| m.keys().cloned().collect()).unwrap_or_default();
            json!({"name": t["function"]["name"], "description": t["function"]["description"], "params": params})
        })
        .collect();
    let prefetch = prefetch_for(&parsed, text).map(|(tool, args)| json!({"tool": tool, "args": args})).unwrap_or(Value::Null);
    let mut tier1 = json!({"escalate": parsed.escalate});
    if let Some(i) = &parsed.intent {
        tier1["tool"] = json!(i.tool);
        tier1["confidence"] = json!(i.confidence);
    }
    json!({
        "lang": parsed.lang.as_str(),
        "system": build_system_prompt(&devices, &live_summary(tools), hint_for(&parsed).as_deref(), parsed.lang == Lang::Pt),
        "tools": defs,
        "prefetch": prefetch,
        "tier1": tier1,
    })
}

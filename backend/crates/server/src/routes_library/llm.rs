//! Which model writes an answer: Claude (Anthropic Messages API, raw HTTP —
//! there is no official Rust SDK) or a local Ollama server. Settings are read
//! at call time so changes in Settings apply without a restart. Shared by the
//! Offgrid Library and the camera counters, as is the local-model slot budget.

use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::Duration;

use base64::Engine;
use serde_json::{json, Value};

use crate::app::App;

pub const DEFAULT_CLAUDE_MODEL: &str = "claude-opus-5-5";

#[derive(Clone, Debug)]
pub struct LlmSettings {
    pub api_key: String,
    pub model: String,
    pub provider: String,
    pub ollama_url: String,
    pub ollama_model: String,
}

pub fn settings(app: &App) -> LlmSettings {
    let s = app.store.settings().unwrap_or_default();
    let get = |k: &str| s.get(k).map(|v| v.trim().to_string()).filter(|v| !v.is_empty());
    let env = |k: &str| std::env::var(k).ok().map(|v| v.trim().to_string()).filter(|v| !v.is_empty());
    let demo = app.is_demo();
    LlmSettings {
        api_key: if demo { String::new() } else { get("anthropic_api_key").or_else(|| env("ANTHROPIC_API_KEY")).unwrap_or_default() },
        model: get("anthropic_model").unwrap_or_else(|| DEFAULT_CLAUDE_MODEL.into()),
        provider: match get("llm_provider").or_else(|| env("LLM_PROVIDER")).as_deref() {
            Some("ollama") => "ollama".into(),
            _ => "claude".into(),
        },
        ollama_url: if demo {
            "http://127.0.0.1:9".into()
        } else {
            get("ollama_url").or_else(|| env("OLLAMA_URL")).unwrap_or_else(|| "http://localhost:11434".into()).trim_end_matches('/').to_string()
        },
        ollama_model: get("ollama_model").or_else(|| env("OLLAMA_MODEL")).unwrap_or_else(|| "qwen2.5vl:3b".into()),
    }
}

/// One local request runs, one may wait; the rest get a quick "busy".
#[derive(Default)]
pub struct LocalSlots {
    in_flight: AtomicUsize,
}

impl LocalSlots {
    const MAX: usize = 2;
    pub fn try_acquire(&self) -> bool {
        self.in_flight.fetch_update(Ordering::SeqCst, Ordering::SeqCst, |n| (n < Self::MAX).then_some(n + 1)).is_ok()
    }
    pub fn release(&self) {
        let _ = self.in_flight.fetch_update(Ordering::SeqCst, Ordering::SeqCst, |n| Some(n.saturating_sub(1)));
    }
    pub fn busy(&self) -> bool {
        self.in_flight.load(Ordering::SeqCst) > 0
    }
}

/// Why a model call failed; `kind` lets callers word it (unreachable, timeout…).
#[derive(Debug)]
pub struct LlmError {
    pub kind: &'static str,
    pub message: String,
    pub url: String,
}

impl std::fmt::Display for LlmError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

pub struct Image {
    pub bytes: Vec<u8>,
    pub media_type: String,
}

pub struct AskArgs<'a> {
    pub provider: &'a str,
    pub system: &'a str,
    pub prompt: &'a str,
    pub max_tokens: u32,
    pub timeout: Duration,
    pub image: Option<&'a Image>,
    /// JSON schema the answer must follow.
    pub schema: Option<Value>,
    pub keep_alive: &'a str,
}

fn client(timeout: Duration) -> reqwest::Client {
    reqwest::Client::builder().timeout(timeout).build().expect("http client")
}

fn strip_think(s: &str) -> String {
    regex::Regex::new(r"(?s)<think>.*?</think>").expect("regex").replace_all(s, "").trim().to_string()
}

pub async fn ask(s: &LlmSettings, a: AskArgs<'_>) -> Result<String, LlmError> {
    let b64 = |img: &Image| base64::engine::general_purpose::STANDARD.encode(&img.bytes);
    if a.provider == "ollama" {
        let url = s.ollama_url.clone();
        if url.is_empty() {
            return Err(LlmError { kind: "config", message: "Local model is not configured — set ollama_url in Settings".into(), url });
        }
        let mut user = json!({"role": "user", "content": a.prompt});
        if let Some(img) = a.image {
            user["images"] = json!([b64(img)]);
        }
        let mut body = json!({
            "model": s.ollama_model, "stream": false, "think": false,
            "messages": [{"role": "system", "content": a.system}, user],
            "options": {"num_thread": 4, "num_predict": a.max_tokens},
            "keep_alive": a.keep_alive,
        });
        if let Some(schema) = &a.schema {
            body["format"] = schema.clone();
            body["options"]["temperature"] = json!(0);
        }
        let res = client(a.timeout).post(format!("{url}/api/chat")).json(&body).send().await.map_err(|e| {
            if e.is_timeout() {
                LlmError { kind: "timeout", message: format!("Ollama timed out after {}s at {url} — the model may be busy", a.timeout.as_secs()), url: url.clone() }
            } else {
                LlmError { kind: "unreachable", message: format!("Ollama unreachable at {url} ({e})"), url: url.clone() }
            }
        })?;
        let status = res.status();
        let text = res.text().await.unwrap_or_default();
        if !status.is_success() {
            if status.as_u16() == 404 && text.to_lowercase().contains("not found") {
                return Err(LlmError {
                    kind: "model_missing",
                    message: format!("Ollama model \"{}\" is not installed on {url} — run: ollama pull {}", s.ollama_model, s.ollama_model),
                    url,
                });
            }
            return Err(LlmError { kind: "http", message: format!("Ollama {}: {}", status.as_u16(), text.chars().take(300).collect::<String>()), url });
        }
        let v: Value = serde_json::from_str(&text).unwrap_or(Value::Null);
        let content = v.pointer("/message/content").and_then(Value::as_str);
        return content
            .map(strip_think)
            .ok_or(LlmError { kind: "bad_response", message: "Ollama returned no message content".into(), url });
    }
    if s.api_key.is_empty() {
        return Err(LlmError { kind: "config", message: "Anthropic API key is not set — set anthropic_api_key in Settings".into(), url: String::new() });
    }
    let content = match a.image {
        Some(img) => json!([
            {"type": "image", "source": {"type": "base64", "media_type": if img.media_type.is_empty() { "image/jpeg" } else { &img.media_type }, "data": b64(img)}},
            {"type": "text", "text": a.prompt},
        ]),
        None => json!(a.prompt),
    };
    let mut body = json!({
        "model": s.model, "max_tokens": a.max_tokens, "system": a.system,
        "messages": [{"role": "user", "content": content}],
    });
    if let Some(schema) = &a.schema {
        body["output_config"] = json!({"format": {"type": "json_schema", "schema": schema}});
    }
    let base = std::env::var("ANTHROPIC_API_BASE").unwrap_or_else(|_| "https://api.anthropic.com".into());
    let res = client(a.timeout)
        .post(format!("{base}/v1/messages"))
        .header("x-api-key", &s.api_key)
        .header("anthropic-version", "2023-06-01")
        .json(&body)
        .send()
        .await
        .map_err(|e| LlmError { kind: "unreachable", message: e.to_string(), url: base.clone() })?;
    let status = res.status();
    let text = res.text().await.unwrap_or_default();
    if !status.is_success() {
        return Err(LlmError { kind: "http", message: format!("Anthropic {}: {}", status.as_u16(), text.chars().take(300).collect::<String>()), url: base });
    }
    let v: Value = serde_json::from_str(&text).unwrap_or(Value::Null);
    if v.get("stop_reason").and_then(Value::as_str) == Some("refusal") {
        return Err(LlmError { kind: "refusal", message: "Claude declined to answer this request".into(), url: base });
    }
    let out = v
        .get("content")
        .and_then(Value::as_array)
        .map(|blocks| {
            blocks.iter().filter(|b| b.get("type").and_then(Value::as_str) == Some("text")).filter_map(|b| b.get("text").and_then(Value::as_str)).collect::<Vec<_>>().join("\n")
        })
        .unwrap_or_default();
    Ok(out.trim().to_string())
}

/// `{url, model, reachable, modelPresent, error?}` — no secrets.
pub async fn ollama_health(s: &LlmSettings) -> Value {
    let url = s.ollama_url.clone();
    let mut out = json!({"url": url, "model": s.ollama_model, "reachable": false, "modelPresent": false});
    if url.is_empty() {
        out["error"] = json!("No Ollama URL configured");
        return out;
    }
    match client(Duration::from_secs(3)).get(format!("{url}/api/tags")).send().await {
        Ok(res) if res.status().is_success() => {
            let v: Value = res.json().await.unwrap_or(Value::Null);
            let names: Vec<String> = v
                .get("models")
                .and_then(Value::as_array)
                .map(|m| m.iter().filter_map(|x| x.get("name").or(x.get("model")).and_then(Value::as_str).map(str::to_string)).collect())
                .unwrap_or_default();
            let want = &s.ollama_model;
            out["reachable"] = json!(true);
            out["modelPresent"] = json!(names.iter().any(|n| n == want || *n == format!("{want}:latest") || format!("{n}:latest") == *want));
            out["models"] = json!(names);
        }
        Ok(res) => out["error"] = json!(format!("Ollama {}", res.status().as_u16())),
        Err(e) => out["error"] = json!(format!("Ollama unreachable at {url} ({e})")),
    }
    out
}

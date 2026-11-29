//! Model clients for Tier 3: Ollama /api/chat (tools, NDJSON streaming) and the
//! Anthropic Messages API (tools), both over reqwest.

use std::time::Duration;

use serde_json::{json, Map, Value};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OllamaErrorKind {
    Unreachable,
    Timeout,
    ModelMissing,
    Http,
    BadResponse,
}

#[derive(Debug, Clone)]
pub struct OllamaError {
    pub kind: OllamaErrorKind,
    pub message: String,
}

impl std::fmt::Display for OllamaError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

pub struct OllamaReply {
    /// Message content with any <think> block removed.
    pub text: String,
    pub tool_calls: Vec<(String, Map<String, Value>)>,
    pub model: String,
}

pub struct OllamaRequest<'a> {
    pub url: &'a str,
    pub model: &'a str,
    pub messages: &'a [Value],
    pub tools: Option<&'a [Value]>,
    pub num_predict: u32,
    pub num_ctx: u32,
    pub temperature: f64,
    pub timeout: Duration,
}

fn base(url: &str) -> String {
    url.trim().trim_end_matches('/').to_string()
}

fn err(kind: OllamaErrorKind, message: String) -> OllamaError {
    OllamaError { kind, message }
}

/// Normalise tool-call arguments (some models send a JSON string).
fn tool_calls_of(v: Option<&Value>) -> Vec<(String, Map<String, Value>)> {
    v.and_then(Value::as_array)
        .map(|calls| {
            calls
                .iter()
                .map(|c| {
                    let f = c.get("function");
                    let name = f.and_then(|f| f.get("name")).and_then(Value::as_str).unwrap_or("").to_string();
                    let args = match f.and_then(|f| f.get("arguments")) {
                        Some(Value::Object(m)) => m.clone(),
                        Some(Value::String(s)) => serde_json::from_str::<Value>(s).ok().and_then(|v| v.as_object().cloned()).unwrap_or_default(),
                        _ => Map::new(),
                    };
                    (name, args)
                })
                .collect()
        })
        .unwrap_or_default()
}

pub fn strip_think(s: &str) -> String {
    use std::sync::OnceLock;
    static R: OnceLock<regex::Regex> = OnceLock::new();
    R.get_or_init(|| regex::Regex::new(r"<think>[\s\S]*?</think>").expect("regex")).replace_all(s, "").trim().to_string()
}

/// Multi-turn /api/chat with optional tools, streamed (NDJSON); each content delta goes to `on_token`.
pub async fn ollama_messages(http: &reqwest::Client, req: OllamaRequest<'_>, on_token: &mut (dyn FnMut(&str) + Send)) -> Result<OllamaReply, OllamaError> {
    let url = base(req.url);
    let timeout = req.timeout;
    let fut = async {
        let mut body = json!({
            "model": req.model, "stream": true, "think": false, "messages": req.messages,
            "options": {"num_thread": 4, "num_predict": req.num_predict, "num_ctx": req.num_ctx, "temperature": req.temperature},
            "keep_alive": "30m",
        });
        if let Some(t) = req.tools.filter(|t| !t.is_empty()) {
            body["tools"] = json!(t);
        }
        let mut res = http
            .post(format!("{url}/api/chat"))
            .json(&body)
            .send()
            .await
            .map_err(|e| err(OllamaErrorKind::Unreachable, format!("Ollama unreachable at {url} ({})", root_cause(&e))))?;
        if !res.status().is_success() {
            let status = res.status().as_u16();
            let text = res.text().await.unwrap_or_default();
            if status == 404 && text.to_lowercase().contains("not found") {
                return Err(err(OllamaErrorKind::ModelMissing, format!("Ollama model \"{}\" is not installed on {url} — run: ollama pull {}", req.model, req.model)));
            }
            return Err(err(OllamaErrorKind::Http, format!("Ollama {status}: {}", text.chars().take(300).collect::<String>())));
        }
        let mut content = String::new();
        let mut calls: Vec<(String, Map<String, Value>)> = vec![];
        let mut last: Option<Value> = None;
        let mut buf: Vec<u8> = vec![];
        let mut absorb = |line: &[u8], content: &mut String, calls: &mut Vec<(String, Map<String, Value>)>, last: &mut Option<Value>| -> Result<(), OllamaError> {
            let s = String::from_utf8_lossy(line);
            let s = s.trim();
            if s.is_empty() {
                return Ok(());
            }
            let v: Value = serde_json::from_str(s).map_err(|_| err(OllamaErrorKind::BadResponse, "Ollama sent a malformed stream line".into()))?;
            if let Some(e) = v.get("error") {
                return Err(err(OllamaErrorKind::Http, format!("Ollama: {}", super::answers::js_string(e))));
            }
            if let Some(d) = v.get("message").and_then(|m| m.get("content")).and_then(Value::as_str).filter(|d| !d.is_empty()) {
                content.push_str(d);
                on_token(d);
            }
            calls.extend(tool_calls_of(v.get("message").and_then(|m| m.get("tool_calls"))));
            *last = Some(v);
            Ok(())
        };
        loop {
            let chunk = res.chunk().await.map_err(|e| err(OllamaErrorKind::Unreachable, format!("Ollama unreachable at {url} ({})", root_cause(&e))))?;
            let Some(chunk) = chunk else { break };
            buf.extend_from_slice(&chunk);
            while let Some(nl) = buf.iter().position(|b| *b == b'\n') {
                let line: Vec<u8> = buf.drain(..=nl).collect();
                absorb(&line, &mut content, &mut calls, &mut last)?;
            }
        }
        if !buf.is_empty() {
            let rest = std::mem::take(&mut buf);
            absorb(&rest, &mut content, &mut calls, &mut last)?;
        }
        let last = last.ok_or_else(|| err(OllamaErrorKind::BadResponse, "Ollama returned no message content".into()))?;
        Ok(OllamaReply { text: strip_think(&content), tool_calls: calls, model: last.get("model").and_then(Value::as_str).unwrap_or(req.model).to_string() })
    };
    match tokio::time::timeout(timeout, fut).await {
        Ok(r) => r,
        Err(_) => Err(err(OllamaErrorKind::Timeout, format!("Ollama timed out after {}s at {url} — the model may be busy", timeout.as_secs()))),
    }
}

fn root_cause(e: &(dyn std::error::Error + 'static)) -> String {
    let mut cur: &dyn std::error::Error = e;
    while let Some(s) = cur.source() {
        cur = s;
    }
    cur.to_string()
}

pub struct ClaudeRequest<'a> {
    pub base: &'a str,
    pub api_key: &'a str,
    pub model: &'a str,
    pub system: &'a str,
    pub tools: &'a [Value],
    pub messages: &'a [Value],
    pub max_tokens: u32,
}

/// One Messages API call; a dropped connection is retried once.
pub async fn call_claude(http: &reqwest::Client, req: &ClaudeRequest<'_>) -> Result<Value, String> {
    match send_claude(http, req).await {
        Err((true, _)) => {
            tokio::time::sleep(Duration::from_millis(1500)).await;
            send_claude(http, req).await.map_err(|(_, m)| m)
        }
        other => other.map_err(|(_, m)| m),
    }
}

/// Err((retryable, message)).
async fn send_claude(http: &reqwest::Client, req: &ClaudeRequest<'_>) -> Result<Value, (bool, String)> {
    let mut body = json!({"model": req.model, "max_tokens": req.max_tokens, "system": req.system, "messages": req.messages});
    if !req.tools.is_empty() {
        body["tools"] = json!(req.tools);
    }
    let res = http
        .post(format!("{}/v1/messages", base(req.base)))
        .header("x-api-key", req.api_key)
        .header("anthropic-version", "2023-06-01")
        .timeout(Duration::from_secs(60))
        .json(&body)
        .send()
        .await
        .map_err(|e| (true, format!("fetch failed ({})", root_cause(&e))))?;
    if !res.status().is_success() {
        let status = res.status().as_u16();
        let t = res.text().await.unwrap_or_default();
        return Err((false, format!("Anthropic {status}: {}", t.chars().take(300).collect::<String>())));
    }
    res.json::<Value>().await.map_err(|e| (false, e.to_string()))
}

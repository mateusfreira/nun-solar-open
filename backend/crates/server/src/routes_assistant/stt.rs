//! Speech-to-text fallback for browsers without WebGPU: forward a 16 kHz mono
//! WAV to a whisper.cpp HTTP server (POST /inference, multipart "file",
//! response_format=verbose_json). Setting `whisper_url` / env WHISPER_URL;
//! unset → 503 "voz indisponível". No language given → "auto", and the
//! language it heard comes back as `lang` when it is pt or en.

use std::time::{Duration, Instant};

use serde_json::{json, Value};

use super::text::{detect_lang, Lang};

/// whisper.cpp reports "portuguese" / "pt" / "english" / "en".
pub fn whisper_lang(v: Option<&str>) -> Option<Lang> {
    let s = v.unwrap_or("").to_lowercase();
    if s == "pt" || s.starts_with("portug") {
        return Some(Lang::Pt);
    }
    if s == "en" || s.starts_with("english") {
        return Some(Lang::En);
    }
    None
}

fn multipart(boundary: &str, audio: &[u8], lang: &str) -> Vec<u8> {
    let mut b = vec![];
    let field = |b: &mut Vec<u8>, name: &str, value: &str| {
        b.extend_from_slice(format!("--{boundary}\r\nContent-Disposition: form-data; name=\"{name}\"\r\n\r\n{value}\r\n").as_bytes());
    };
    b.extend_from_slice(format!("--{boundary}\r\nContent-Disposition: form-data; name=\"file\"; filename=\"speech.wav\"\r\nContent-Type: audio/wav\r\n\r\n").as_bytes());
    b.extend_from_slice(audio);
    b.extend_from_slice(b"\r\n");
    field(&mut b, "response_format", "verbose_json");
    field(&mut b, "temperature", "0");
    field(&mut b, "language", lang);
    b.extend_from_slice(format!("--{boundary}--\r\n").as_bytes());
    b
}

pub async fn transcribe(http: &reqwest::Client, url: &str, audio: &[u8], lang: Option<Lang>, timeout: Duration) -> Result<Value, (u16, String)> {
    let base = url.trim().trim_end_matches('/');
    if base.is_empty() {
        return Err((503, "voz indisponível: WHISPER_URL não configurado".into()));
    }
    let boundary = format!("nunsolar{}", uuid::Uuid::new_v4().simple());
    let started = Instant::now();
    let res = http
        .post(format!("{base}/inference"))
        .header("content-type", format!("multipart/form-data; boundary={boundary}"))
        .timeout(timeout)
        .body(multipart(&boundary, audio, lang.map_or("auto", Lang::as_str)))
        .send()
        .await
        .map_err(|e| {
            let mut cur: &dyn std::error::Error = &e;
            while let Some(s) = cur.source() {
                cur = s;
            }
            (503, format!("voz indisponível: whisper não respondeu em {base} ({cur})"))
        })?;
    if !res.status().is_success() {
        let status = res.status().as_u16();
        let t = res.text().await.unwrap_or_default();
        return Err((502, format!("whisper {status}: {}", t.chars().take(200).collect::<String>())));
    }
    let data: Option<Value> = res.json().await.ok();
    let text = data.as_ref().and_then(|d| d.get("text")).and_then(Value::as_str).ok_or((502, "whisper returned no text".to_string()))?;
    let text = regex::Regex::new(r"\[[^\]]*\]").expect("regex").replace_all(text, "").split_whitespace().collect::<Vec<_>>().join(" ");
    let heard = data.as_ref().and_then(|d| d.get("detected_language").or_else(|| d.get("language"))).and_then(Value::as_str);
    let lang = lang.or_else(|| whisper_lang(heard)).or_else(|| (!text.is_empty()).then(|| detect_lang(&text, Lang::Pt)));
    let mut out = json!({"text": text, "ms": started.elapsed().as_millis() as i64});
    if let Some(l) = lang {
        out["lang"] = json!(l.as_str());
    }
    Ok(out)
}

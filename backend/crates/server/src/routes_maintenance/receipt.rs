//! Reads the purchase data from a receipt, invoice or warranty photo with a
//! model. Offline first, like the camera counters: the local Ollama model
//! answers when it can, Claude only when it can't (and only with a key in
//! Settings). Nothing is saved here; the person checks the fields and saves.

use std::sync::Arc;
use std::time::Duration;

use chrono::NaiveDate;
use futures_util::future::BoxFuture;
use serde_json::{json, Value};

use super::{format_date, parse_date};
use crate::app::App;
use crate::routes_library::llm::{self, Image, LocalSlots};
use crate::routes_library::{self as library, storage, SlotGuard};

pub const MAX_BYTES: usize = 20 * 1024 * 1024;
/// A PDF with fewer readable characters than this is a scan: the first page goes as an image.
const MIN_TEXT_CHARS: usize = 40;
const MAX_TEXT_CHARS: usize = 6000;
const MAX_STORE_CHARS: usize = 120;

pub const NO_MODEL: &str = "No model available to read the file — configure a local model (Ollama) or a Claude key in Settings";
pub const UNREADABLE: &str = "Could not read purchase data from this file";

pub const SYSTEM: &str = "You read a purchase receipt, invoice (Brazilian nota fiscal, DANFE or cupom fiscal), order confirmation or warranty certificate for one piece of equipment, and return the purchase data as JSON.
Rules:
- purchasedAt: the purchase or issue date (\"Data de emissão\", \"Data da compra\"). Copy it exactly as it is printed, character by character, for example \"25/12/2024\". Do not reorder or convert it.
- store: the seller's name (\"Razão social\", \"Emitente\", the shop or marketplace seller), short, without tax ids or address.
- price: the total paid (\"Valor total\"), as a number with a dot as the decimal separator. \"R$ 5.947,00\" is 5947.00.
- warrantyMonths: the warranty length in months, only if the document states it. \"Garantia de 2 anos\" is 24, \"12 meses\" is 12, \"90 dias\" is 3.
- warrantyUntil: the warranty end date, only if the document prints an end date. Copy it exactly as it is printed.
- Use null for anything the document does not state. Never guess and never calculate a date.
- Answer with the JSON object only.";

pub fn schema() -> Value {
    json!({
        "type": "object",
        "properties": {
            "purchasedAt": {"type": ["string", "null"]},
            "store": {"type": ["string", "null"]},
            "price": {"type": ["number", "null"]},
            "warrantyMonths": {"type": ["integer", "null"]},
            "warrantyUntil": {"type": ["string", "null"]}
        },
        "required": ["purchasedAt", "store", "price", "warrantyMonths", "warrantyUntil"],
        "additionalProperties": false
    })
}

/// The file's type by its extension: PDF, PNG, JPG or WEBP.
pub fn mime_for(filename: &str) -> Option<&'static str> {
    let ext = filename.rsplit_once('.').map(|(_, e)| e.to_lowercase()).unwrap_or_default();
    match ext.as_str() {
        "pdf" => Some("application/pdf"),
        "png" => Some("image/png"),
        "jpg" | "jpeg" => Some("image/jpeg"),
        "webp" => Some("image/webp"),
        _ => None,
    }
}

pub fn user_prompt(item_name: &str, brand: &str, model: &str, filename: &str, pdf_text: Option<&str>) -> String {
    let brand_model = [brand, model].iter().map(|s| s.trim()).filter(|s| !s.is_empty()).collect::<Vec<_>>().join(" ");
    let mut prompt =
        if brand_model.is_empty() { format!("Equipment: {item_name}. File: {filename}.") } else { format!("Equipment: {item_name} ({brand_model}). File: {filename}.") };
    if let Some(text) = pdf_text {
        prompt.push_str("\n\nText of the document:\n");
        prompt.push_str(text);
    }
    prompt
}

/// What a file gives the model: its text, a picture, or nothing we can send.
pub enum Material {
    Text(String),
    Picture(Image),
    Nothing,
}

/// The text layer of a PDF when it is worth sending (40+ characters that are not spaces), cut to 6000 characters.
pub fn pdf_text(pages: &[String]) -> Option<String> {
    let text = pages.join("\n");
    let text = text.trim();
    (text.chars().filter(|c| !c.is_whitespace()).count() >= MIN_TEXT_CHARS).then(|| text.chars().take(MAX_TEXT_CHARS).collect())
}

/// Images go as they are. A PDF goes as its text, or as a picture of page 1 when it is a scan.
pub async fn material(app: &App, mime: &str, bytes: &[u8]) -> Material {
    if mime != "application/pdf" {
        return Material::Picture(Image { bytes: bytes.to_vec(), media_type: mime.into() });
    }
    let tmp_dir = storage::data_dir(app).join("library-tmp");
    let tmp = tmp_dir.join(format!("receipt-{}.pdf", uuid::Uuid::new_v4()));
    if let Err(e) = async {
        tokio::fs::create_dir_all(&tmp_dir).await?;
        tokio::fs::write(&tmp, bytes).await
    }
    .await
    {
        tracing::error!("Maintenance: receipt temp file: {e}");
        return Material::Nothing;
    }
    let pages = library::extract_pdf_text(&tmp).await.unwrap_or_else(|e| {
        tracing::warn!("Maintenance: receipt text: {e:#}");
        vec![]
    });
    let out = match pdf_text(&pages) {
        Some(text) => Material::Text(text),
        None => match library::render_pdf_page(&tmp, 1, &tmp_dir).await {
            Ok(png) => Material::Picture(Image { bytes: png, media_type: "image/png".into() }),
            Err(e) => {
                tracing::warn!("Maintenance: receipt page image: {e:#}");
                Material::Nothing
            }
        },
    };
    let _ = tokio::fs::remove_file(&tmp).await;
    out
}

/// A date as the model copied it from the document, as `YYYY-MM-DD`. The
/// model copies and the server converts: asked to convert, the local model
/// swapped day and month. `YYYY-MM-DD` stays; `DD/MM/YYYY`, `DD-MM-YYYY` and
/// `DD.MM.YYYY` (1 or 2 digits for day and month, a 2-digit year is 20YY) are
/// read day first, always, the Brazilian order. Anything else, or a day that
/// does not exist, is `None`.
pub fn model_date(printed: &str) -> Option<String> {
    let s = printed.trim();
    if s.len() == 10 && s.as_bytes()[4] == b'-' {
        return parse_date(s).map(format_date);
    }
    let digits = |part: &str, lengths: &[usize]| (lengths.contains(&part.len()) && part.bytes().all(|b| b.is_ascii_digit())).then(|| part.parse::<u32>().ok()).flatten();
    ['/', '-', '.'].iter().find_map(|&sep| {
        let parts: Vec<&str> = s.split(sep).collect();
        let [day, month, year] = parts.as_slice() else { return None };
        let (day, month) = (digits(day, &[1, 2])?, digits(month, &[1, 2])?);
        let year = if year.len() == 2 { 2000 + digits(year, &[2])? } else { digits(year, &[4])? };
        NaiveDate::from_ymd_opt(year as i32, month, day).map(format_date)
    })
}

/// The model's fields, checked: anything invalid or impossible becomes null.
pub fn clean(v: &Value) -> Value {
    let date = |k: &str| v.get(k).and_then(Value::as_str).and_then(model_date);
    let store: Option<String> = v.get("store").and_then(Value::as_str).map(|s| s.trim().chars().take(MAX_STORE_CHARS).collect::<String>()).filter(|s| !s.is_empty());
    json!({
        "purchasedAt": date("purchasedAt"),
        "store": store,
        "price": v.get("price").filter(|p| p.is_number()).and_then(Value::as_f64).filter(|p| p.is_finite() && *p >= 0.0),
        "warrantyMonths": v.get("warrantyMonths").and_then(super::whole_number).filter(|m| (0..=super::MAX_WARRANTY_MONTHS).contains(m)),
        "warrantyUntil": date("warrantyUntil"),
    })
}

/// At least one field survived the cleaning.
pub fn usable(fields: &Value) -> bool {
    fields.as_object().is_some_and(|o| o.values().any(|v| !v.is_null()))
}

/// The cleaned fields of a model answer; tolerant of code fences and leaked
/// reasoning. `None` when the answer is not the JSON object.
pub fn parse_answer(text: &str) -> Option<Value> {
    let cleaned = regex::Regex::new(r"(?s)<think>.*?</think>").expect("regex").replace_all(text, "");
    let (start, end) = (cleaned.find('{')?, cleaned.rfind('}')?);
    if end <= start {
        return None;
    }
    let v: Value = serde_json::from_str(&cleaned[start..=end]).ok()?;
    v.is_object().then(|| clean(&v))
}

/// One question to one provider (`"ollama"` or `"claude"`).
pub struct ModelRequest {
    pub provider: &'static str,
    pub prompt: String,
    pub image: Option<Arc<Image>>,
}

/// The model call: the answer's text, or why the provider could not be used.
/// A seam: unit tests pass a fake, so they never call a real model.
pub type ModelCall = Arc<dyn Fn(ModelRequest) -> BoxFuture<'static, Result<String, String>> + Send + Sync>;

/// The real call: `llm::ask` with the app's settings. The local model is
/// only tried when it is up and has the model, and takes a local slot (it is
/// shared with the Library questions and the camera counters).
pub fn model_call(app: &Arc<App>) -> ModelCall {
    let app = app.clone();
    Arc::new(move |req: ModelRequest| {
        let app = app.clone();
        Box::pin(async move { ask_model(&app, req).await })
    })
}

async fn ask_model(app: &App, req: ModelRequest) -> Result<String, String> {
    let settings = llm::settings(app);
    let local = req.provider == "ollama";
    let _slot = if local {
        let health = llm::ollama_health(&settings).await;
        if health["reachable"] != json!(true) {
            return Err(health["error"].as_str().unwrap_or("Local model unreachable").to_string());
        }
        if health["modelPresent"] != json!(true) {
            return Err(format!("Ollama model \"{}\" is not installed on {}", settings.ollama_model, settings.ollama_url));
        }
        let slots = app.ext.get::<LocalSlots>();
        if !slots.try_acquire() {
            return Err("Local model is busy".into());
        }
        Some(SlotGuard(slots))
    } else {
        None
    };
    llm::ask(
        &settings,
        llm::AskArgs {
            provider: req.provider,
            system: SYSTEM,
            prompt: &req.prompt,
            max_tokens: 300,
            timeout: Duration::from_secs(if local { 240 } else { 90 }),
            image: req.image.as_deref(),
            schema: Some(schema()),
            keep_alive: "30m",
        },
    )
    .await
    .map_err(|e| e.message)
}

/// Local model first; Claude only when the local one could not be used or
/// found nothing, and only with a key. `Ok` is `{provider, fields}`; `Err` is
/// 503 when no model could be tried and 422 when nothing usable came out.
pub async fn read(call: &ModelCall, claude_configured: bool, material: Material, prompt_for: impl Fn(Option<&str>) -> String) -> Result<Value, (u16, &'static str)> {
    let (prompt, image) = match material {
        Material::Text(text) => (prompt_for(Some(&text)), None),
        Material::Picture(image) => (prompt_for(None), Some(Arc::new(image))),
        Material::Nothing => return Err((422, UNREADABLE)),
    };
    let providers: &[&'static str] = if claude_configured { &["ollama", "claude"] } else { &["ollama"] };
    let mut answered = false;
    for &provider in providers {
        match call(ModelRequest { provider, prompt: prompt.clone(), image: image.clone() }).await {
            Ok(text) => {
                answered = true;
                match parse_answer(&text).filter(usable) {
                    Some(fields) => return Ok(json!({"provider": provider, "fields": fields})),
                    None => tracing::info!(provider, "Maintenance: nothing usable in the receipt answer"),
                }
            }
            Err(e) => tracing::warn!(provider, "Maintenance: receipt could not be read: {e}"),
        }
    }
    // Claude was tried (it has a key) or the local model answered: the file is the problem, not the setup.
    Err(if answered || claude_configured { (422, UNREADABLE) } else { (503, NO_MODEL) })
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Mutex;

    const GOOD: &str = r#"{"purchasedAt":"2025-03-10","store":"Loja Solar Exemplo","price":4890.0,"warrantyMonths":24,"warrantyUntil":null}"#;
    const NULLS: &str = r#"{"purchasedAt":null,"store":null,"price":null,"warrantyMonths":null,"warrantyUntil":null}"#;

    /// A fake model: one scripted answer per provider; records who was asked.
    fn fake(ollama: Result<&'static str, &'static str>, claude: Result<&'static str, &'static str>) -> (ModelCall, Arc<Mutex<Vec<ModelRequest>>>) {
        let seen = Arc::new(Mutex::new(vec![]));
        let log = seen.clone();
        let call: ModelCall = Arc::new(move |req: ModelRequest| {
            let answer = if req.provider == "ollama" { ollama } else { claude };
            log.lock().unwrap().push(req);
            Box::pin(async move { answer.map(str::to_string).map_err(str::to_string) })
        });
        (call, seen)
    }

    fn picture() -> Material {
        Material::Picture(Image { bytes: vec![1, 2, 3], media_type: "image/png".into() })
    }

    fn prompt(text: Option<&str>) -> String {
        user_prompt("Inversor", "Felicity", "IVEM5048", "nota.pdf", text)
    }

    fn asked(seen: &Arc<Mutex<Vec<ModelRequest>>>) -> Vec<&'static str> {
        seen.lock().unwrap().iter().map(|r| r.provider).collect()
    }

    #[tokio::test]
    async fn the_local_model_answers_and_claude_is_not_asked() {
        let (call, seen) = fake(Ok(GOOD), Ok(GOOD));
        let out = read(&call, true, picture(), prompt).await.unwrap();
        assert_eq!(
            out,
            json!({"provider": "ollama", "fields": {"purchasedAt": "2025-03-10", "store": "Loja Solar Exemplo", "price": 4890.0, "warrantyMonths": 24, "warrantyUntil": null}})
        );
        assert_eq!(asked(&seen), ["ollama"]);
    }

    #[tokio::test]
    async fn the_local_model_fails_and_claude_answers() {
        let (call, seen) = fake(Err("Ollama unreachable"), Ok(GOOD));
        let out = read(&call, true, picture(), prompt).await.unwrap();
        assert_eq!(out["provider"], json!("claude"));
        assert_eq!(out["fields"]["price"], json!(4890.0));
        assert_eq!(asked(&seen), ["ollama", "claude"]);
    }

    #[tokio::test]
    async fn the_local_model_returns_all_nulls_and_claude_answers() {
        let (call, seen) = fake(Ok(NULLS), Ok(GOOD));
        let out = read(&call, true, picture(), prompt).await.unwrap();
        assert_eq!(out["provider"], json!("claude"));
        assert_eq!(asked(&seen), ["ollama", "claude"]);
    }

    #[tokio::test]
    async fn an_answer_that_is_not_the_json_object_sends_the_file_to_claude() {
        let (call, _) = fake(Ok("I could not find a receipt in this picture."), Ok(GOOD));
        assert_eq!(read(&call, true, picture(), prompt).await.unwrap()["provider"], json!("claude"));
    }

    #[tokio::test]
    async fn the_local_model_fails_and_there_is_no_claude_key() {
        let (call, seen) = fake(Err("Ollama unreachable"), Ok(GOOD));
        assert_eq!(read(&call, false, picture(), prompt).await.unwrap_err(), (503, NO_MODEL));
        assert_eq!(asked(&seen), ["ollama"], "Claude is never asked without a key");
    }

    #[tokio::test]
    async fn both_answer_with_nothing_usable() {
        let (call, seen) = fake(Ok(NULLS), Ok(r#"{"purchasedAt":"2025-02-30","store":"  ","price":-1,"warrantyMonths":700,"warrantyUntil":"soon"}"#));
        assert_eq!(read(&call, true, picture(), prompt).await.unwrap_err(), (422, UNREADABLE));
        assert_eq!(asked(&seen), ["ollama", "claude"]);
    }

    #[tokio::test]
    async fn nothing_usable_from_the_only_model_is_422_and_a_failing_claude_too() {
        let (call, _) = fake(Ok(NULLS), Ok(GOOD));
        assert_eq!(read(&call, false, picture(), prompt).await.unwrap_err(), (422, UNREADABLE));
        let (call, _) = fake(Err("busy"), Err("Anthropic 529"));
        assert_eq!(read(&call, true, picture(), prompt).await.unwrap_err(), (422, UNREADABLE));
    }

    #[tokio::test]
    async fn pdf_text_goes_in_the_prompt_without_an_image_and_a_picture_goes_as_the_image() {
        let (call, seen) = fake(Ok(GOOD), Ok(GOOD));
        read(&call, false, Material::Text("DANFE Valor total R$ 4.890,00".into()), prompt).await.unwrap();
        read(&call, false, picture(), prompt).await.unwrap();
        let seen = seen.lock().unwrap();
        assert_eq!(seen[0].prompt, "Equipment: Inversor (Felicity IVEM5048). File: nota.pdf.\n\nText of the document:\nDANFE Valor total R$ 4.890,00");
        assert!(seen[0].image.is_none());
        assert_eq!(seen[1].prompt, "Equipment: Inversor (Felicity IVEM5048). File: nota.pdf.");
        assert_eq!(seen[1].image.as_ref().unwrap().media_type, "image/png");
    }

    #[tokio::test]
    async fn a_file_with_nothing_to_send_is_unreadable_and_no_model_is_asked() {
        let (call, seen) = fake(Ok(GOOD), Ok(GOOD));
        assert_eq!(read(&call, true, Material::Nothing, prompt).await.unwrap_err(), (422, UNREADABLE));
        assert!(asked(&seen).is_empty());
    }

    #[test]
    fn cleaning_drops_what_is_invalid_or_impossible() {
        let long = "x".repeat(300);
        let v = clean(&json!({"purchasedAt": "2025-02-30", "store": format!("  {long}  "), "price": -5, "warrantyMonths": 700, "warrantyUntil": "31/02/2027"}));
        assert_eq!(v["purchasedAt"], Value::Null, "an impossible date");
        assert_eq!(v["price"], Value::Null, "a negative price");
        assert_eq!(v["warrantyMonths"], Value::Null, "700 months");
        assert_eq!(v["warrantyUntil"], Value::Null, "an impossible date, as printed");
        assert_eq!(v["store"].as_str().unwrap().chars().count(), 120, "a 300-character store is cut");
        assert!(usable(&v));
        let v = clean(&json!({"purchasedAt": "10/03/2025", "store": " Loja Solar Exemplo ", "price": 0, "warrantyMonths": 24.0, "warrantyUntil": "2027-03-10", "extra": 1}));
        assert_eq!(v, json!({"purchasedAt": "2025-03-10", "store": "Loja Solar Exemplo", "price": 0.0, "warrantyMonths": 24, "warrantyUntil": "2027-03-10"}));
        let v = clean(&json!({"store": "", "price": "4890", "warrantyMonths": 1.5}));
        assert_eq!(v, json!({"purchasedAt": null, "store": null, "price": null, "warrantyMonths": null, "warrantyUntil": null}));
        assert!(!usable(&v));
    }

    #[test]
    fn dates_are_copied_by_the_model_and_converted_here_day_first() {
        let date = |printed: &str| model_date(printed);
        assert_eq!(date("10/03/2025").as_deref(), Some("2025-03-10"), "day first, never month first");
        assert_eq!(date("1/3/25").as_deref(), Some("2025-03-01"));
        assert_eq!(date("10-03-2025").as_deref(), Some("2025-03-10"));
        assert_eq!(date("10.03.2025").as_deref(), Some("2025-03-10"));
        assert_eq!(date("2025-03-10").as_deref(), Some("2025-03-10"));
        assert_eq!(date(" 25/12/2024 ").as_deref(), Some("2024-12-25"), "trimmed");
        for bad in ["31/02/2025", "March 10, 2025", "", "2025-02-30", "10/03", "10/03/025", "10/03-2025", "2025/03/10", "13/13/2025", "10/03/2025 14:30", "١٠/٠٣/٢٠٢٥"] {
            assert_eq!(date(bad), None, "{bad}");
        }
    }

    #[test]
    fn answers_are_read_through_fences_and_reasoning() {
        let v = parse_answer("<think>a nota diz 10/03/2025</think>```json\n{\"purchasedAt\":\"10/03/2025\"}\n```").unwrap();
        assert_eq!(v["purchasedAt"], json!("2025-03-10"));
        assert_eq!(v["store"], Value::Null);
        for bad in ["no json here", "[1, 2]", "{not json}", ""] {
            assert!(parse_answer(bad).is_none(), "{bad}");
        }
    }

    #[test]
    fn the_prompt_leaves_out_the_parenthesis_without_brand_and_model() {
        assert_eq!(user_prompt("Painel", "", "", "foto.jpg", None), "Equipment: Painel. File: foto.jpg.");
        assert_eq!(user_prompt("Painel", "Canadian", "", "foto.jpg", None), "Equipment: Painel (Canadian). File: foto.jpg.");
    }

    #[test]
    fn a_pdf_needs_40_readable_characters_to_go_as_text() {
        assert_eq!(pdf_text(&["  short   text \n".to_string()]), None);
        assert_eq!(pdf_text(&["a b ".repeat(19)]), None, "38 characters that are not spaces");
        assert_eq!(pdf_text(&["a b ".repeat(20)]).unwrap().len(), 79);
        assert_eq!(pdf_text(&["x".repeat(5000), "y".repeat(5000)]).unwrap().chars().count(), 6000);
    }

    #[test]
    fn files_are_accepted_by_extension() {
        let got: Vec<Option<&str>> = ["nota.PDF", "a.png", "b.jpg", "c.JPEG", "d.webp", "e.gif", "noext", "x.pdf.exe"].iter().map(|f| mime_for(f)).collect();
        assert_eq!(got, [Some("application/pdf"), Some("image/png"), Some("image/jpeg"), Some("image/jpeg"), Some("image/webp"), None, None, None]);
    }

    #[test]
    fn the_schema_has_exactly_the_five_nullable_fields() {
        let s = schema();
        let mut keys: Vec<&String> = s["properties"].as_object().unwrap().keys().collect();
        keys.sort();
        assert_eq!(keys, ["price", "purchasedAt", "store", "warrantyMonths", "warrantyUntil"]);
        assert_eq!(s["properties"]["warrantyMonths"]["type"], json!(["integer", "null"]));
        assert_eq!(s["properties"]["price"]["type"], json!(["number", "null"]));
    }
}

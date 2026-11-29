//! Best-effort media for an SDM event: ClipPreview mp4 when present, else a
//! CameraEventImage jpg (legacy models, ~30 s window after the event), else None.

use serde_json::{json, Value};

use crate::event_map::CLIP_PREVIEW_EVENT;
use crate::sdm::NestSdmClient;

/// (bytes, media type) — "video/mp4" or "image/jpeg". `connection_info` is the device's (reads `hasEventImage`).
pub async fn fetch_event_media(client: &NestSdmClient, connection_info: &Value, payload: &Value) -> Option<(Vec<u8>, &'static str)> {
    let ru = payload.get("resourceUpdate")?;
    let events = ru.get("events").and_then(Value::as_object)?;
    if let Some(url) = events.get(CLIP_PREVIEW_EVENT).and_then(|c| c.get("previewUrl")).and_then(Value::as_str) {
        return match client.download_clip_preview(url).await {
            Ok(b) => Some((b, "video/mp4")),
            Err(e) => {
                tracing::warn!("Nest clip preview download failed: {e:#}");
                None
            }
        };
    }
    if !connection_info.get("hasEventImage").and_then(Value::as_bool).unwrap_or(false) {
        return None;
    }
    let event_id = events.values().find_map(|e| e.get("eventId").and_then(Value::as_str))?;
    let name = ru.get("name").and_then(Value::as_str)?;
    let res = client.execute_command(name, "sdm.devices.commands.CameraEventImage.GenerateImage", json!({"eventId": event_id})).await;
    let results = match res {
        Ok(r) => r,
        Err(e) => {
            tracing::warn!("Nest event image fetch failed: {e:#}");
            return None;
        }
    };
    let url = results.get("url").and_then(Value::as_str)?;
    let token = results.get("token").and_then(Value::as_str)?;
    match client.download_event_image(url, token).await {
        Ok(b) => Some((b, "image/jpeg")),
        Err(e) => {
            tracing::warn!("Nest event image fetch failed: {e:#}");
            None
        }
    }
}

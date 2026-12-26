//! Photos of what was done: POST /api/maintenance/logs/{id}/photos. A photo
//! is a document of the record's Library item (kind `service-photo`), stored
//! by the Library's own upload code; here it is only linked to the record.
//! So a record of the whole house, which has no item, takes no photos. Every
//! log the API gives carries its photos.

use std::collections::HashMap;

use axum::body::Bytes;
use axum::extract::rejection::BytesRejection;
use axum::extract::{Path, Query};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::{Extension, Json};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};

use super::repo::{self, Log};
use super::{db, err, Ext, Res};
use crate::app::App;
use crate::routes_library as library;

/// The Library document kind of a maintenance photo.
pub const PHOTO_KIND: &str = "service-photo";

#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Photo {
    pub document_id: String,
    pub title: String,
}

/// The photos of each log that has some, by log id, in the order they were added.
pub type Photos = HashMap<String, Vec<Photo>>;

/// A log as the API gives it: with its photos (an empty list when it has none).
pub fn log_view(log: &Log, photos: &Photos) -> Value {
    let mut view = json!(log);
    view["photos"] = json!(photos.get(&log.id).map(Vec::as_slice).unwrap_or_default());
    view
}

/// The photos of these logs. A link to a document the Library no longer has is left out.
pub fn photos_of(app: &App, logs: &[Log]) -> Result<Photos, Response> {
    let log_ids: Vec<&str> = logs.iter().map(|l| l.id.as_str()).collect();
    let links = db(app, |c| repo::photos(c, &log_ids))?;
    if links.is_empty() {
        return Ok(Photos::new());
    }
    let document_ids: Vec<&str> = links.iter().map(|(_, document)| document.as_str()).collect();
    let titles = library::document_titles(app, &document_ids)?;
    let mut photos = Photos::new();
    for (log_id, document_id) in links {
        if let Some(title) = titles.get(&document_id) {
            photos.entry(log_id).or_default().push(Photo { document_id, title: title.clone() });
        }
    }
    Ok(photos)
}

/// One log with its photos.
pub fn answer_log(app: &App, log: &Log) -> Result<Value, Response> {
    Ok(log_view(log, &photos_of(app, std::slice::from_ref(log))?))
}

/// Whether the file name is of a picture a photo can be: PNG, JPG or WEBP.
pub fn is_picture(filename: &str) -> bool {
    let ext = filename.rsplit_once('.').map(|(_, e)| e.to_lowercase()).unwrap_or_default();
    matches!(ext.as_str(), "png" | "jpg" | "jpeg" | "webp")
}

#[derive(Deserialize)]
pub struct PhotoQuery {
    filename: Option<String>,
}

/// Keeps the file as a document of the log's item and links it to the log.
pub async fn add_photo(Extension(app): Ext, Path(id): Path<String>, Query(q): Query<PhotoQuery>, body: Result<Bytes, BytesRejection>) -> Res {
    let log = db(&app, |c| repo::get_log(c, &id))?.ok_or_else(|| err(404, "Log not found"))?;
    let no_item = || err(400, "Photos need a record linked to an equipment");
    let item_id = log.item_id.as_deref().ok_or_else(no_item)?;
    let item = library::find_item(&app, item_id)?.ok_or_else(no_item)?;
    let filename = q.filename.unwrap_or_default().trim().to_string();
    if !is_picture(&filename) {
        return Err(err(400, "Unsupported file type — use PNG, JPG or WEBP"));
    }
    // Past the route's limit the body is not read at all: answer as the Library does for a file that large.
    let body = body.map_err(|e| if e.status() == StatusCode::PAYLOAD_TOO_LARGE { err(413, "File too large (max 100MB)") } else { err(e.status().as_u16(), e.body_text()) })?;
    // The same file sent again is the document the item already has: it is linked, not stored twice.
    let (document, _) = library::add_document(&app, &item, &filename, Some(filename.clone()), PHOTO_KIND, body).await?;
    db(&app, |c| repo::add_photo(c, &log.id, &document.id))?;
    tracing::info!(log = %log.id, item = %item.id, doc = %document.id, "Maintenance: photo added");
    Ok((StatusCode::CREATED, Json(answer_log(&app, &log)?)).into_response())
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;
    use std::sync::Arc;

    use super::super::tests::{new_demo_app, new_demo_app_in, new_item, serve, Api};
    use super::*;

    /// A demo instance (its Library keeps the files on disk, never in a
    /// bucket) whose folder is removed when the test ends.
    struct Home {
        app: Arc<App>,
        api: Api,
        dir: PathBuf,
    }

    impl Drop for Home {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.dir);
            let _ = std::fs::remove_file(&self.dir);
        }
    }

    async fn home_of(app: Arc<App>) -> Home {
        let dir = library::storage::data_dir(&app);
        assert!(dir.starts_with(std::env::temp_dir()), "{}", dir.display());
        let url = serve(app.clone()).await;
        Home { app, api: Api { http: reqwest::Client::new(), url }, dir }
    }

    async fn home() -> Home {
        home_of(new_demo_app()).await
    }

    impl Home {
        /// POSTs a file as a photo of the log.
        async fn photo(&self, log_id: &str, filename: &str, bytes: &'static [u8]) -> (u16, Value) {
            let url = format!("{}/api/maintenance/logs/{log_id}/photos", self.api.url);
            let response = self.api.http.post(url).query(&[("filename", filename)]).body(bytes).send().await.unwrap();
            (response.status().as_u16(), response.json().await.unwrap())
        }

        /// An item and a record of a maintenance on it: their ids.
        async fn item_and_log(&self) -> (String, String) {
            let item = new_item(&self.api.http, &self.api.url).await;
            let (status, log) = self.api.post("/api/maintenance/logs", json!({"itemId": item, "what": "Troca da ventoinha"})).await;
            assert_eq!((status, &log["photos"]), (201, &json!([])), "a new record has no photos");
            (item, log["id"].as_str().unwrap().to_string())
        }

        async fn documents(&self, item: &str) -> Vec<Value> {
            self.api.get(&format!("/api/library/items/{item}")).await.1["documents"].as_array().unwrap().clone()
        }

        fn links(&self) -> i64 {
            self.app.store.with_conn(|c| anyhow::Ok(c.query_row("SELECT COUNT(*) FROM maint_log_photos", [], |r| r.get(0))?)).unwrap()
        }
    }

    const JPG: &[u8] = b"\xff\xd8\xff\xe0 a photo";
    const PNG: &[u8] = b"\x89PNG another photo";

    #[test]
    fn a_photo_is_a_png_jpg_or_webp_by_its_name() {
        for name in ["foto.png", "foto.jpg", "FOTO.JPEG", "a.b.webp", "Foto do inversor.Jpg"] {
            assert!(is_picture(name), "{name}");
        }
        for name in ["nota.pdf", "foto.gif", "foto.heic", "foto", "png", ""] {
            assert!(!is_picture(name), "{name}");
        }
    }

    #[tokio::test]
    async fn a_photo_becomes_a_document_of_the_item_and_is_linked_to_the_log() {
        let home = home().await;
        let (item, log) = home.item_and_log().await;
        let (status, body) = home.photo(&log, "antes.JPG", JPG).await;
        assert_eq!(status, 201);
        assert_eq!(
            (body["id"].as_str(), body["what"].as_str(), body["itemId"].as_str()),
            (Some(log.as_str()), Some("Troca da ventoinha"), Some(item.as_str())),
            "the answer is the log"
        );
        let documents = home.documents(&item).await;
        assert_eq!(documents.len(), 1);
        let document = &documents[0];
        assert_eq!(
            (document["kind"].as_str(), document["title"].as_str(), document["filename"].as_str(), document["mimeType"].as_str()),
            (Some("service-photo"), Some("antes.JPG"), Some("antes.JPG"), Some("image/jpeg"))
        );
        assert_eq!(body["photos"], json!([{"documentId": document["id"], "title": "antes.JPG"}]));

        // A second one comes after the first; the first one again is still one document and one link.
        let (status, body) = home.photo(&log, "depois.png", PNG).await;
        assert_eq!((status, body["photos"].as_array().unwrap().len()), (201, 2));
        assert_eq!((&body["photos"][0]["title"], &body["photos"][1]["title"]), (&json!("antes.JPG"), &json!("depois.png")));
        let (status, again) = home.photo(&log, "antes de novo.jpg", JPG).await;
        assert_eq!((status, &again["photos"]), (201, &body["photos"]));
        assert_eq!(home.documents(&item).await.len(), 2);

        // Every answer that has the log has its photos.
        let seen = home.api.item(&item).await;
        assert_eq!(seen["logs"][0]["photos"], body["photos"]);
        let (_, overview) = home.api.get("/api/maintenance/overview").await;
        assert_eq!(overview["logs"][0]["photos"], body["photos"]);
        assert_eq!(overview["logs"][0]["itemName"], "Inversor");

        // The file is the Library's to open.
        let file = home.api.http.get(format!("{}/api/library/documents/{}/file", home.api.url, document["id"].as_str().unwrap())).send().await.unwrap();
        assert_eq!((file.status().as_u16(), file.bytes().await.unwrap().as_ref()), (200, JPG));
    }

    #[tokio::test]
    async fn the_same_photo_can_be_of_two_records_of_the_item() {
        let home = home().await;
        let (item, first) = home.item_and_log().await;
        let (_, second) = home.api.post("/api/maintenance/logs", json!({"itemId": item, "what": "Limpeza"})).await;
        let (_, a) = home.photo(&first, "foto.jpg", JPG).await;
        let (status, b) = home.photo(second["id"].as_str().unwrap(), "foto.jpg", JPG).await;
        assert_eq!(status, 201);
        assert_eq!(a["photos"], b["photos"]);
        assert_eq!((home.documents(&item).await.len(), home.links()), (1, 2));
    }

    #[tokio::test]
    async fn what_cannot_get_a_photo() {
        let home = home().await;
        let (item, log) = home.item_and_log().await;
        let (_, house) = home.api.post("/api/maintenance/logs", json!({"what": "Poda das árvores"})).await;
        let house = house["id"].as_str().unwrap();

        assert_eq!(home.photo("nope", "foto.jpg", JPG).await, (404, json!({"error": "Log not found"})));
        assert_eq!(home.photo("nope", "nota.pdf", JPG).await.0, 404, "the log is looked for first");
        let no_item = (400, json!({"error": "Photos need a record linked to an equipment"}));
        assert_eq!(home.photo(house, "foto.jpg", JPG).await, no_item);
        assert_eq!(home.photo(house, "nota.pdf", JPG).await, no_item, "then whether it has an item");
        let unsupported = (400, json!({"error": "Unsupported file type — use PNG, JPG or WEBP"}));
        for name in ["nota.pdf", "foto.gif", "foto", ""] {
            assert_eq!(home.photo(&log, name, JPG).await, unsupported, "{name}");
        }
        // No file name at all.
        let url = format!("{}/api/maintenance/logs/{log}/photos", home.api.url);
        let response = home.api.http.post(url).body(JPG).send().await.unwrap();
        assert_eq!((response.status().as_u16(), response.json::<Value>().await.unwrap()), unsupported);
        // What the Library itself refuses comes as the Library says it.
        assert_eq!(home.photo(&log, "foto.jpg", b"").await, (400, json!({"error": "File is empty"})));

        assert_eq!((home.documents(&item).await.len(), home.links()), (0, 0), "nothing was kept");
    }

    #[tokio::test]
    async fn storage_that_cannot_be_written_is_the_librarys_own_error() {
        // The Library's folder cannot be made: a file is where it would be.
        let blocker = std::env::temp_dir().join(format!("nunsolar-maint-test-{}", uuid::Uuid::new_v4()));
        std::fs::write(&blocker, b"not a folder").unwrap();
        let home = home_of(new_demo_app_in(blocker)).await;
        let (item, log) = home.item_and_log().await;
        let (status, body) = home.photo(&log, "foto.jpg", JPG).await;
        assert_eq!(status, 502);
        assert!(body["error"].as_str().unwrap().starts_with("Couldn't save to object storage: "), "{body}");
        assert_eq!((home.documents(&item).await.len(), home.links()), (0, 0));
        assert_eq!(home.api.item(&item).await["logs"][0]["photos"], json!([]), "the record stays, without the photo");
    }

    #[tokio::test]
    async fn deleting_the_log_keeps_the_photos_in_the_library() {
        let home = home().await;
        let (item, log) = home.item_and_log().await;
        home.photo(&log, "antes.jpg", JPG).await;
        home.photo(&log, "depois.png", PNG).await;
        assert_eq!(home.links(), 2);
        assert_eq!(home.api.delete(&format!("/api/maintenance/logs/{log}")).await.0, 204);
        assert_eq!(home.links(), 0);
        assert_eq!(home.documents(&item).await.len(), 2, "the documents stay");
    }

    #[tokio::test]
    async fn deleting_the_document_takes_the_photo_off_the_log() {
        let home = home().await;
        let (item, log) = home.item_and_log().await;
        let (_, body) = home.photo(&log, "antes.jpg", JPG).await;
        home.photo(&log, "depois.png", PNG).await;
        let first = body["photos"][0]["documentId"].as_str().unwrap();
        assert_eq!(home.api.delete(&format!("/api/library/documents/{first}")).await.0, 204);
        let seen = home.api.item(&item).await;
        assert_eq!(seen["logs"][0]["photos"].as_array().unwrap().len(), 1);
        assert_eq!(seen["logs"][0]["photos"][0]["title"], "depois.png");
        assert_eq!(home.links(), 1);
    }

    #[tokio::test]
    async fn deleting_the_item_takes_the_links_with_its_logs() {
        let home = home().await;
        let (item, log) = home.item_and_log().await;
        home.photo(&log, "antes.jpg", JPG).await;
        // Another item's record and photo are not touched.
        let (other, other_log) = home.item_and_log().await;
        home.photo(&other_log, "outra.png", PNG).await;
        assert_eq!(home.links(), 2);
        assert_eq!(home.api.delete(&format!("/api/library/items/{item}")).await.0, 204);
        assert_eq!(home.links(), 1);
        let (_, overview) = home.api.get("/api/maintenance/overview").await;
        assert_eq!(overview["logs"].as_array().unwrap().len(), 1);
        assert_eq!(overview["logs"][0]["photos"][0]["title"], "outra.png");
        assert_eq!(home.documents(&other).await.len(), 1);
    }
}

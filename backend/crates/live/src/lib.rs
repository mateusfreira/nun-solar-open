//! Live updates through NunDB.
//!
//! * [`bootstrap`] runs once at startup with the admin credentials and creates
//!   everything NunSolar needs (database, writer and read-only users,
//!   permissions, seed keys). It is idempotent.
//! * [`Publisher`] keeps one writer connection open and `set`s the latest
//!   reading batch / event under `{prefix}…` keys; browsers watch those keys
//!   with the read-only user.

use std::collections::HashMap;
use std::sync::Arc;
use std::time::Duration;

use anyhow::{anyhow, bail, Context, Result};
use futures_util::{SinkExt, StreamExt};
use nunsolar_core::{EventLog, ReadingBatch};
use serde::{Deserialize, Serialize};
use tokio::net::TcpStream;
use tokio::sync::{mpsc, Mutex};
use tokio_tungstenite::{connect_async, tungstenite::Message, MaybeTlsStream, WebSocketStream};

/// `[nundb]` section of nunsolar.toml. Defaults match the bundled
/// docker-compose `nun-db` service.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
#[serde(default)]
pub struct NunDbConfig {
    /// WebSocket URL the backend uses (e.g. ws://nun-db:3012).
    pub url: String,
    /// WebSocket URL handed to browsers; defaults to `url`. Set it when the
    /// browser reaches nun-db through another host name (e.g. ws://my-host:3012).
    pub public_url: Option<String>,
    pub admin_user: String,
    pub admin_password: String,
    pub db: String,
    pub db_token: String,
    pub writer_user: String,
    pub writer_password: String,
    pub reader_user: String,
    pub reader_password: String,
    pub key_prefix: String,
    /// How long startup waits for nun-db before giving up.
    pub connect_timeout_secs: u64,
}

impl Default for NunDbConfig {
    fn default() -> Self {
        NunDbConfig {
            url: "ws://127.0.0.1:3012".into(),
            public_url: None,
            admin_user: "nun".into(),
            admin_password: "nun-pwd".into(),
            db: "nunsolar".into(),
            db_token: "nunsolar-db-token".into(),
            writer_user: "nunsolar-writer".into(),
            writer_password: "nunsolar-writer-pwd".into(),
            reader_user: "nunsolar-reader".into(),
            reader_password: "nunsolar-reader-pwd".into(),
            key_prefix: "nunsolar.".into(),
            connect_timeout_secs: 60,
        }
    }
}

impl NunDbConfig {
    pub fn readings_key(&self, device_id: &str) -> String {
        format!("{}readings.{}", self.key_prefix, sanitize(device_id))
    }
    pub fn events_key(&self) -> String {
        format!("{}events.last", self.key_prefix)
    }
    pub fn devices_rev_key(&self) -> String {
        format!("{}devices.rev", self.key_prefix)
    }
    /// What the browser needs to watch the keys (read-only credentials only).
    pub fn browser_config(&self) -> BrowserLiveConfig {
        BrowserLiveConfig {
            url: self.public_url.clone().unwrap_or_else(|| self.url.clone()),
            db: self.db.clone(),
            read_user: self.reader_user.clone(),
            read_pwd: self.reader_password.clone(),
            prefix: self.key_prefix.clone(),
        }
    }
}

#[derive(Debug, Clone, Serialize, PartialEq)]
#[serde(rename_all = "camelCase")]
pub struct BrowserLiveConfig {
    pub url: String,
    pub db: String,
    pub read_user: String,
    pub read_pwd: String,
    pub prefix: String,
}

/// NunDB keys are space-separated tokens: keep ids to a safe alphabet.
pub fn sanitize(id: &str) -> String {
    id.chars().map(|c| if c.is_ascii_alphanumeric() || "-_.:".contains(c) { c } else { '_' }).collect()
}

type Ws = WebSocketStream<MaybeTlsStream<TcpStream>>;

/// Request/response connection: sends one command and reads replies until the
/// terminal one ("ok…" or "error…"). Used for bootstrap and tests.
pub struct Conn {
    ws: Ws,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Reply {
    /// Every message received for the command, the terminal one last.
    pub lines: Vec<String>,
}

impl Reply {
    pub fn is_ok(&self) -> bool {
        self.lines.last().map_or(false, |l| l.starts_with("ok"))
    }
    pub fn error(&self) -> Option<&str> {
        self.lines.last().filter(|l| l.starts_with("error")).map(|l| l.trim_start_matches("error").trim())
    }
    pub fn value(&self) -> Option<&str> {
        self.lines.iter().find_map(|l| l.strip_prefix("value "))
    }
}

impl Conn {
    pub async fn connect(url: &str) -> Result<Self> {
        let (ws, _) = connect_async(url).await.with_context(|| format!("connecting to NunDB at {url}"))?;
        Ok(Conn { ws })
    }

    pub async fn send(&mut self, cmd: &str) -> Result<Reply> {
        self.ws.send(Message::Text(cmd.to_string())).await?;
        let mut lines = vec![];
        loop {
            let msg = tokio::time::timeout(Duration::from_secs(10), self.ws.next())
                .await
                .map_err(|_| anyhow!("NunDB did not answer `{}`", redact(cmd)))?
                .ok_or_else(|| anyhow!("NunDB closed the connection"))??;
            let Message::Text(text) = msg else { continue };
            for line in text.split('\n').map(str::trim).filter(|l| !l.is_empty()) {
                // Notifications from watches are not replies.
                if line.starts_with("changed") {
                    continue;
                }
                lines.push(line.to_string());
                if line.starts_with("ok") || line.starts_with("error") {
                    return Ok(Reply { lines });
                }
            }
        }
    }

    pub async fn expect_ok(&mut self, cmd: &str) -> Result<Reply> {
        let r = self.send(cmd).await?;
        if let Some(e) = r.error() {
            bail!("NunDB `{}` failed: {e}", redact(cmd));
        }
        Ok(r)
    }
}

/// Hides credentials in commands before they reach logs or errors.
fn redact(cmd: &str) -> String {
    let mut parts = cmd.split(' ');
    match parts.next() {
        Some(c @ ("auth" | "create-user" | "create-db" | "use-db" | "use")) => {
            let arg = parts.next().unwrap_or("");
            format!("{c} {arg} ****")
        }
        Some(c) => c.to_string() + " …",
        None => String::new(),
    }
}

/// What [`bootstrap`] did, for the startup log.
#[derive(Debug, Default, Clone, PartialEq)]
pub struct BootstrapReport {
    pub created_db: bool,
}

/// Connects with retry until `connect_timeout_secs` elapses.
pub async fn connect_with_retry(cfg: &NunDbConfig) -> Result<Conn> {
    let deadline = tokio::time::Instant::now() + Duration::from_secs(cfg.connect_timeout_secs);
    let mut delay = Duration::from_millis(250);
    loop {
        match Conn::connect(&cfg.url).await {
            Ok(c) => return Ok(c),
            Err(e) if tokio::time::Instant::now() + delay < deadline => {
                tracing::info!("waiting for NunDB at {}: {e:#}", cfg.url);
                tokio::time::sleep(delay).await;
                delay = (delay * 2).min(Duration::from_secs(5));
            }
            Err(e) => return Err(e.context(format!("NunDB unreachable after {}s", cfg.connect_timeout_secs))),
        }
    }
}

/// Creates the database, users, permissions and seed keys. Safe to run on
/// every start: existing objects are kept (passwords and permissions are
/// re-applied, so changing them in the config takes effect on restart).
pub async fn bootstrap(cfg: &NunDbConfig, device_ids: &[String]) -> Result<BootstrapReport> {
    let mut c = connect_with_retry(cfg).await?;
    let auth = c.send(&format!("auth {} {}", cfg.admin_user, cfg.admin_password)).await?;
    if auth.error().is_some() || !auth.lines.iter().any(|l| l == "valid auth") {
        bail!("NunDB admin login failed for user `{}` (check [nundb] admin_user / admin_password)", cfg.admin_user);
    }
    let mut report = BootstrapReport::default();
    // A nun-db that has just started only accepts create-db once it has
    // elected itself primary: retry for a while on that answer.
    let deadline = tokio::time::Instant::now() + Duration::from_secs(cfg.connect_timeout_secs);
    loop {
        let created = c.send(&format!("create-db {} {}", cfg.db, cfg.db_token)).await?;
        match created.error() {
            None => report.created_db = true,
            Some(e) if e.contains("already exists") => {}
            Some(e) if e.contains("primary") && tokio::time::Instant::now() < deadline => {
                tracing::info!("NunDB not primary yet; retrying create-db");
                tokio::time::sleep(Duration::from_millis(300)).await;
                continue;
            }
            Some(e) => bail!("NunDB create-db `{}` failed: {e}", cfg.db),
        }
        break;
    }
    c.expect_ok(&format!("use-db {} {}", cfg.db, cfg.db_token))
        .await
        .context("selecting the NunSolar database (does db_token match the existing database?)")?;
    c.expect_ok(&format!("create-user {} {}", cfg.writer_user, cfg.writer_password)).await?;
    c.expect_ok(&format!("create-user {} {}", cfg.reader_user, cfg.reader_password)).await?;
    let pattern = format!("{}*", cfg.key_prefix);
    c.expect_ok(&format!("set-permissions {} rw {pattern}", cfg.writer_user)).await?;
    c.expect_ok(&format!("set-permissions {} r {pattern}", cfg.reader_user)).await?;
    // Seed keys so browsers can watch them before the first update arrives.
    for key in [cfg.devices_rev_key(), cfg.events_key()] {
        if c.send(&format!("get {key}")).await?.value().map_or(true, |v| v == "<Empty>") {
            c.expect_ok(&format!("set {key} 0")).await?;
        }
    }
    for id in device_ids {
        let key = cfg.readings_key(id);
        if c.send(&format!("get {key}")).await?.value().map_or(true, |v| v == "<Empty>") {
            c.expect_ok(&format!("set {key} null")).await?;
        }
    }
    Ok(report)
}

/// Writes live updates. Cheap to clone; publishing never blocks the caller
/// (updates are queued to a background task that owns the connection).
#[derive(Clone)]
pub struct Publisher {
    tx: mpsc::UnboundedSender<(String, String)>,
    connected: Arc<Mutex<bool>>,
    cfg: Arc<NunDbConfig>,
}

impl Publisher {
    /// Starts the writer task. Logs in as the writer user; on a dropped
    /// connection it reconnects and re-sends the last value of every key.
    pub fn start(cfg: NunDbConfig) -> Self {
        let (tx, rx) = mpsc::unbounded_channel();
        let connected = Arc::new(Mutex::new(false));
        let cfg = Arc::new(cfg);
        tokio::spawn(writer_loop(cfg.clone(), rx, connected.clone()));
        Publisher { tx, connected, cfg }
    }

    pub fn config(&self) -> &NunDbConfig {
        &self.cfg
    }

    pub async fn is_connected(&self) -> bool {
        *self.connected.lock().await
    }

    pub fn publish_readings(&self, batch: &ReadingBatch) {
        if let Ok(json) = serde_json::to_string(batch) {
            let _ = self.tx.send((self.cfg.readings_key(&batch.device_id), json));
        }
    }

    pub fn publish_event(&self, event: &EventLog) {
        if let Ok(json) = serde_json::to_string(event) {
            let _ = self.tx.send((self.cfg.events_key(), json));
        }
    }

    /// Tells browsers the device list changed (they re-fetch /api/devices).
    pub fn bump_devices(&self, rev: i64) {
        let _ = self.tx.send((self.cfg.devices_rev_key(), rev.to_string()));
    }
}

async fn open_writer(cfg: &NunDbConfig) -> Result<Conn> {
    let mut c = Conn::connect(&cfg.url).await?;
    c.expect_ok(&format!("use-db {} {} {}", cfg.db, cfg.writer_user, cfg.writer_password)).await?;
    Ok(c)
}

async fn writer_loop(
    cfg: Arc<NunDbConfig>,
    mut rx: mpsc::UnboundedReceiver<(String, String)>,
    connected: Arc<Mutex<bool>>,
) {
    let mut last: HashMap<String, String> = HashMap::new();
    let mut conn: Option<Conn> = None;
    let mut backoff = Duration::from_millis(500);
    loop {
        if conn.is_none() {
            match open_writer(&cfg).await {
                Ok(mut c) => {
                    // Re-publish what browsers may have missed while we were away.
                    let mut ok = true;
                    for (k, v) in &last {
                        if c.send(&format!("set {k} {v}")).await.is_err() {
                            ok = false;
                            break;
                        }
                    }
                    if ok {
                        tracing::info!("NunDB live publisher connected to {}", cfg.url);
                        *connected.lock().await = true;
                        backoff = Duration::from_millis(500);
                        conn = Some(c);
                    }
                }
                Err(e) => {
                    tracing::warn!("NunDB live publisher: {e:#}; retrying in {backoff:?}");
                }
            }
            if conn.is_none() {
                // Keep draining the queue (latest value per key wins) while offline.
                let sleep = tokio::time::sleep(backoff);
                tokio::pin!(sleep);
                loop {
                    tokio::select! {
                        _ = &mut sleep => break,
                        m = rx.recv() => match m {
                            Some((k, v)) => { last.insert(k, v); }
                            None => return,
                        }
                    }
                }
                backoff = (backoff * 2).min(Duration::from_secs(10));
                continue;
            }
        }
        let Some((key, value)) = rx.recv().await else { return };
        last.insert(key.clone(), value.clone());
        let c = conn.as_mut().expect("connected");
        match c.send(&format!("set {key} {value}")).await {
            Ok(r) if r.error().is_some() => {
                tracing::warn!("NunDB rejected set {key}: {}", r.error().unwrap_or(""));
            }
            Ok(_) => {}
            Err(e) => {
                tracing::warn!("NunDB live publisher lost its connection: {e:#}");
                *connected.lock().await = false;
                conn = None;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn keys_use_prefix_and_safe_ids() {
        let cfg = NunDbConfig::default();
        assert_eq!(cfg.readings_key("felicity-1"), "nunsolar.readings.felicity-1");
        assert_eq!(cfg.readings_key("a b/c"), "nunsolar.readings.a_b_c");
        assert_eq!(cfg.events_key(), "nunsolar.events.last");
    }

    #[test]
    fn browser_config_never_contains_admin_or_writer_secrets() {
        let cfg = NunDbConfig::default();
        let json = serde_json::to_string(&cfg.browser_config()).unwrap();
        assert!(!json.contains(&cfg.admin_password));
        assert!(!json.contains(&cfg.writer_password));
        assert!(json.contains("readUser"));
    }

    #[test]
    fn reply_parsing() {
        let r = Reply { lines: vec!["value 3".into(), "ok".into()] };
        assert!(r.is_ok());
        assert_eq!(r.value(), Some("3"));
        let e = Reply { lines: vec!["permission denied".into(), "error permission denied".into()] };
        assert_eq!(e.error(), Some("permission denied"));
    }

    #[test]
    fn redact_hides_secrets() {
        assert_eq!(redact("auth admin secret"), "auth admin ****");
        assert_eq!(redact("use-db nunsolar writer pwd"), "use-db nunsolar ****");
        assert!(!redact("create-user reader rpwd").contains("rpwd"));
    }
}

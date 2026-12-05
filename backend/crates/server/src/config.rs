//! Configuration: `nunsolar.toml` (path from `NUNSOLAR_CONFIG`, else
//! `./nunsolar.toml` when present), then environment overrides. Every value
//! has a default, so the server starts with no file at all.

use std::path::{Path, PathBuf};

use anyhow::{Context, Result};
use nunsolar_live::NunDbConfig;
use serde::Deserialize;

#[derive(Debug, Clone, Deserialize, PartialEq)]
#[serde(default)]
pub struct ServerConfig {
    pub port: u16,
    pub bind: String,
    pub db_path: PathBuf,
    /// Built Elm frontend (index.html, tv.html, assets/).
    pub frontend_dir: PathBuf,
    pub timezone: String,
    /// Rule engine tick.
    pub rule_eval_interval_ms: u64,
    /// Readings older than this are deleted daily.
    pub data_retention_days: i64,
    /// Look-only copy of a home: no collectors, no rule engine, no device commands,
    /// no background jobs that reach devices or clouds.
    pub read_only: bool,
}

impl Default for ServerConfig {
    fn default() -> Self {
        ServerConfig {
            port: 3001,
            bind: "0.0.0.0".into(),
            db_path: PathBuf::from("data/nunsolar.db"),
            frontend_dir: PathBuf::from("frontend/dist"),
            timezone: "America/Sao_Paulo".into(),
            rule_eval_interval_ms: 5000,
            data_retention_days: 30,
            read_only: false,
        }
    }
}

#[derive(Debug, Clone, Deserialize, PartialEq)]
#[serde(default)]
pub struct DemoConfig {
    /// The whole server is a simulated home (no real device is ever contacted).
    pub enabled: bool,
    /// Pre-add every simulated device at boot ("full" home).
    pub seed_full: bool,
    /// PV follows the real time of day instead of pinned daylight.
    pub real_clock: bool,
    /// Artificial wait on connect / scan / add, so in-between states are visible.
    pub delay_ms: u64,
    pub first_reading_ms: u64,
    pub interval_ms: u64,
}

impl Default for DemoConfig {
    fn default() -> Self {
        DemoConfig { enabled: false, seed_full: false, real_clock: false, delay_ms: 700, first_reading_ms: 2000, interval_ms: 5000 }
    }
}

#[derive(Debug, Clone, Default, Deserialize, PartialEq)]
#[serde(default)]
pub struct Config {
    pub server: ServerConfig,
    pub nundb: NunDbConfig,
    pub demo: DemoConfig,
}

fn env(k: &str) -> Option<String> {
    std::env::var(k).ok().filter(|v| !v.is_empty())
}

fn truthy(v: &str) -> bool {
    matches!(v, "1" | "true" | "yes" | "on")
}

impl Config {
    pub fn load() -> Result<Self> {
        let path = env("NUNSOLAR_CONFIG").map(PathBuf::from).or_else(|| {
            let p = PathBuf::from("nunsolar.toml");
            p.exists().then_some(p)
        });
        let mut cfg = match path {
            Some(p) => Self::from_file(&p)?,
            None => Config::default(),
        };
        cfg.apply_env(env);
        Ok(cfg)
    }

    /// NunDB secrets still at their published defaults (`nun-pwd` and the
    /// like). The reader login is left out: the browser receives it anyway.
    pub fn default_nundb_secrets(&self) -> Vec<&'static str> {
        let (n, d) = (&self.nundb, NunDbConfig::default());
        [
            ("NUNDB_ADMIN_PASSWORD", n.admin_password == d.admin_password),
            ("NUNDB_DB_TOKEN", n.db_token == d.db_token),
            ("NUNDB_WRITER_PASSWORD", n.writer_password == d.writer_password),
        ]
        .into_iter()
        .filter_map(|(k, same)| same.then_some(k))
        .collect()
    }

    pub fn from_file(path: &Path) -> Result<Self> {
        let text = std::fs::read_to_string(path).with_context(|| format!("reading {}", path.display()))?;
        toml::from_str(&text).with_context(|| format!("parsing {}", path.display()))
    }

    pub fn apply_env(&mut self, get: impl Fn(&str) -> Option<String>) {
        let s = &mut self.server;
        if let Some(v) = get("PORT").and_then(|v| v.parse().ok()) {
            s.port = v;
        }
        if let Some(v) = get("NUNSOLAR_BIND_HOST") {
            s.bind = v;
        }
        if let Some(v) = get("DB_PATH") {
            s.db_path = v.into();
        }
        if let Some(v) = get("NUNSOLAR_FRONTEND_DIR") {
            s.frontend_dir = v.into();
        }
        if let Some(v) = get("TIMEZONE") {
            s.timezone = v;
        }
        if let Some(v) = get("NUNSOLAR_READ_ONLY") {
            s.read_only = truthy(&v);
        }
        if let Some(v) = get("RULE_EVAL_INTERVAL").and_then(|v| v.parse().ok()) {
            s.rule_eval_interval_ms = v;
        }
        let d = &mut self.demo;
        if let Some(v) = get("NUNSOLAR_DEMO") {
            d.enabled = truthy(&v);
        }
        if let Some(v) = get("NUNSOLAR_DEMO_SEED") {
            d.seed_full = v == "full";
        }
        if let Some(v) = get("NUNSOLAR_DEMO_REAL_CLOCK") {
            d.real_clock = truthy(&v);
        }
        if let Some(v) = get("NUNSOLAR_DEMO_DELAY_MS").and_then(|v| v.parse().ok()) {
            d.delay_ms = v;
        }
        let n = &mut self.nundb;
        let pairs: [(&str, &mut String); 10] = [
            ("NUNDB_URL", &mut n.url),
            ("NUNDB_ADMIN_USER", &mut n.admin_user),
            ("NUNDB_ADMIN_PASSWORD", &mut n.admin_password),
            ("NUNDB_DB", &mut n.db),
            ("NUNDB_DB_TOKEN", &mut n.db_token),
            ("NUNDB_WRITER_USER", &mut n.writer_user),
            ("NUNDB_WRITER_PASSWORD", &mut n.writer_password),
            ("NUNDB_READER_USER", &mut n.reader_user),
            ("NUNDB_READER_PASSWORD", &mut n.reader_password),
            ("NUNDB_KEY_PREFIX", &mut n.key_prefix),
        ];
        for (k, slot) in pairs {
            if let Some(v) = get(k) {
                *slot = v;
            }
        }
        if let Some(v) = get("NUNDB_PUBLIC_URL") {
            n.public_url = Some(v);
        }
        if let Some(v) = get("NUNDB_CONNECT_TIMEOUT_SECS").and_then(|v| v.parse().ok()) {
            n.connect_timeout_secs = v;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::HashMap;

    #[test]
    fn defaults_then_file_then_env() {
        let mut cfg: Config = toml::from_str("[server]\nport = 4000\n[nundb]\ndb = \"home\"\n").unwrap();
        assert_eq!(cfg.server.port, 4000);
        assert_eq!(cfg.nundb.db, "home");
        assert_eq!(cfg.nundb.key_prefix, "nunsolar.", "unset keys keep their default");
        let vars: HashMap<&str, &str> = [("PORT", "3099"), ("NUNSOLAR_DEMO", "1"), ("NUNDB_URL", "ws://db:3012")].into();
        cfg.apply_env(|k| vars.get(k).map(|v| v.to_string()));
        assert_eq!(cfg.server.port, 3099);
        assert!(cfg.demo.enabled);
        assert_eq!(cfg.nundb.url, "ws://db:3012");
    }

    #[test]
    fn flags_nundb_secrets_left_at_their_defaults() {
        let mut cfg = Config::default();
        assert_eq!(cfg.default_nundb_secrets(), ["NUNDB_ADMIN_PASSWORD", "NUNDB_DB_TOKEN", "NUNDB_WRITER_PASSWORD"]);
        let vars: HashMap<&str, &str> = [("NUNDB_ADMIN_PASSWORD", "s3cret"), ("NUNDB_DB_TOKEN", "t0ken")].into();
        cfg.apply_env(|k| vars.get(k).map(|v| v.to_string()));
        assert_eq!(cfg.default_nundb_secrets(), ["NUNDB_WRITER_PASSWORD"]);
    }

    #[test]
    fn example_file_parses() {
        let text = include_str!("../../../../nunsolar.example.toml");
        let cfg: Config = toml::from_str(text).unwrap();
        assert_eq!(cfg.nundb.db, "nunsolar");
    }
}

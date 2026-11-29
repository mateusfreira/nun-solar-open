//! Runs the startup bootstrap against a throwaway nun-db process.
//! Needs the `nun-db` binary (`cargo install nun-db`, or set NUNDB_BIN);
//! skipped when it is not available.

use std::net::TcpListener;
use std::process::{Child, Command, Stdio};
use std::time::Duration;

use nunsolar_core::{Reading, ReadingBatch};
use nunsolar_live::{bootstrap, Conn, NunDbConfig, Publisher};

struct NunDb {
    child: Child,
    _dir: tempdir::Dir,
    port: u16,
}

impl Drop for NunDb {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

mod tempdir {
    pub struct Dir(pub std::path::PathBuf);
    impl Drop for Dir {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
}

fn free_port() -> u16 {
    TcpListener::bind("127.0.0.1:0").unwrap().local_addr().unwrap().port()
}

fn start_nundb() -> Option<NunDb> {
    let bin = std::env::var("NUNDB_BIN").unwrap_or_else(|_| "nun-db".into());
    let dir = std::env::temp_dir().join(format!("nunsolar-live-test-{}", uuid_like()));
    std::fs::create_dir_all(dir.join("dbs")).ok()?;
    let (ws, http, tcp) = (free_port(), free_port(), free_port());
    let child = Command::new(&bin)
        .arg("start")
        .env("NUN_DBS_DIR", dir.join("dbs"))
        .env("NUN_USER", "admin")
        .env("NUN_PWD", "admin-pwd")
        .env("NUN_WS_ADDR", format!("127.0.0.1:{ws}"))
        .env("NUN_HTTP_ADDR", format!("127.0.0.1:{http}"))
        .env("NUN_TCP_ADDR", format!("127.0.0.1:{tcp}"))
        .env("NUN_LOG_LEVEL", "Error")
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .ok()?;
    Some(NunDb { child, _dir: tempdir::Dir(dir), port: ws })
}

fn uuid_like() -> String {
    format!("{}-{}", std::process::id(), nunsolar_core::now_ms())
}

fn config(port: u16) -> NunDbConfig {
    NunDbConfig {
        url: format!("ws://127.0.0.1:{port}"),
        admin_user: "admin".into(),
        admin_password: "admin-pwd".into(),
        connect_timeout_secs: 15,
        ..NunDbConfig::default()
    }
}

#[tokio::test]
async fn bootstrap_creates_everything_is_idempotent_and_reader_is_read_only() {
    let Some(db) = start_nundb() else {
        eprintln!("skipping: nun-db binary not found");
        return;
    };
    let cfg = config(db.port);
    let ids = vec!["felicity-1".to_string()];

    let first = bootstrap(&cfg, &ids).await.expect("first bootstrap");
    assert!(first.created_db);
    let second = bootstrap(&cfg, &ids).await.expect("second bootstrap is a no-op");
    assert!(!second.created_db);

    // Reader: can read the seeded keys, cannot write.
    let mut reader = Conn::connect(&cfg.url).await.unwrap();
    reader.expect_ok(&format!("use-db {} {} {}", cfg.db, cfg.reader_user, cfg.reader_password)).await.unwrap();
    let rev = reader.send(&format!("get {}", cfg.devices_rev_key())).await.unwrap();
    assert_eq!(rev.value(), Some("0"));
    let denied = reader.send(&format!("set {} 1", cfg.devices_rev_key())).await.unwrap();
    assert!(denied.error().is_some(), "reader must not write: {denied:?}");

    // Publisher: writes a batch that the reader then sees.
    let publisher = Publisher::start(cfg.clone());
    let batch = ReadingBatch {
        device_id: "felicity-1".into(),
        timestamp: 1234,
        readings: vec![Reading::new("pv_power", 512.0, Some("W"))],
    };
    publisher.publish_readings(&batch);
    let key = cfg.readings_key("felicity-1");
    let mut seen = None;
    for _ in 0..40 {
        tokio::time::sleep(Duration::from_millis(100)).await;
        let r = reader.send(&format!("get {key}")).await.unwrap();
        if let Some(v) = r.value() {
            if v != "null" {
                seen = Some(v.to_string());
                break;
            }
        }
    }
    let got: ReadingBatch = serde_json::from_str(&seen.expect("publisher value reached NunDB")).unwrap();
    assert_eq!(got, batch);
    assert!(publisher.is_connected().await);
}

#[tokio::test]
async fn bootstrap_fails_clearly_on_bad_admin_password() {
    let Some(db) = start_nundb() else {
        eprintln!("skipping: nun-db binary not found");
        return;
    };
    let cfg = NunDbConfig { admin_password: "wrong".into(), ..config(db.port) };
    let err = bootstrap(&cfg, &[]).await.unwrap_err();
    assert!(format!("{err:#}").contains("admin login failed"), "{err:#}");
}

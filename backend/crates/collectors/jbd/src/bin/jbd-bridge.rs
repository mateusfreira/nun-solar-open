//! The JBD Bluetooth helper.
//!
//! ```text
//! cargo build -p nunsolar-jbd --features ble --bin jbd-bridge   # Linux + BlueZ
//! BLE_BRIDGE_LISTEN=127.0.0.1:8477 jbd-bridge
//! ```
//!
//! Built without the `ble` feature it still serves its API, answering that
//! Bluetooth is not available (useful to test the server side anywhere).

use std::sync::Arc;
use std::time::Duration;

use nunsolar_jbd::bridge::ble::{BleBmsTransport, BleOptions, Opener};
use nunsolar_jbd::bridge::server::{parse_listen, router};
use nunsolar_jbd::transport::BmsTransport;

fn opener() -> Opener {
    #[cfg(feature = "ble")]
    {
        Arc::new(|| Box::pin(nunsolar_jbd::bridge::bluez::BluezBackend::open()))
    }
    #[cfg(not(feature = "ble"))]
    {
        Arc::new(|| Box::pin(async { Err(anyhow::anyhow!("this helper was built without Bluetooth support (cargo feature `ble`)")) }))
    }
}

#[tokio::main]
async fn main() -> anyhow::Result<()> {
    tracing_subscriber::fmt()
        .with_env_filter(tracing_subscriber::EnvFilter::try_from_env("LOG_LEVEL").unwrap_or_else(|_| "info".into()))
        .init();
    let (host, port) = parse_listen(std::env::var("BLE_BRIDGE_LISTEN").ok().as_deref()).map_err(|e| anyhow::anyhow!(e))?;
    let transport = Arc::new(BleBmsTransport::new(opener(), BleOptions::default()));
    let listener = tokio::net::TcpListener::bind((host.as_str(), port)).await?;
    tracing::info!(%host, port, "Bluetooth helper listening");

    let t = transport.clone();
    tokio::spawn(async move {
        // Not fatal: every request tries the bus again.
        match t.drop_leftover_links().await {
            Ok(d) if !d.is_empty() => tracing::warn!(?d, "Dropped battery links left open by an earlier run"),
            Ok(_) => {}
            Err(e) => tracing::warn!("Bluetooth is not usable yet: {}", e.message),
        }
        let h = t.health().await;
        if h.ok {
            tracing::info!(adapter = ?h.adapter, "Bluetooth adapter ready");
        } else {
            tracing::warn!(reason = ?h.reason, "Bluetooth is not usable yet");
        }
    });

    let app = router(transport as Arc<dyn BmsTransport>);
    axum::serve(listener, app)
        .with_graceful_shutdown(async {
            let _ = tokio::signal::ctrl_c().await;
            tracing::info!("Bluetooth helper stopping");
            tokio::time::sleep(Duration::from_millis(200)).await;
        })
        .await?;
    Ok(())
}

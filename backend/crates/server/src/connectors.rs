//! Real device integrations: which collector reads a device, which onboarding
//! adapters can find devices, and how commands reach them. Each connector
//! lives in its own crate (`crates/collectors/<name>`); the module of the same
//! name under `connectors/` wires it to the server.

mod bambu;
mod byd;
mod ecoflow;
mod felicity;
mod jbd;
mod label_printer;
mod nest;
mod onvif;
mod srne;
mod tcl;
mod tuya;
pub mod util;

use std::sync::Arc;

use nunsolar_collector_common::HostRef;
use nunsolar_core::{event_type, now_ms, Device};
use nunsolar_live::Publisher;
use nunsolar_store::Store;
use serde_json::{json, Value};

use crate::app::App;
use crate::collectors::Factory;
use crate::onboarding::Adapter;

pub use util::ServerHost;

/// The [`nunsolar_collector_common::Host`] the connectors talk to.
pub fn host(store: &Store, live: &Publisher, default_timezone: &str) -> HostRef {
    Arc::new(ServerHost { store: store.clone(), live: live.clone(), default_timezone: default_timezone.to_string() })
}

fn host_of(app: &App) -> HostRef {
    host(&app.store, &app.live, &app.cfg.server.timezone)
}

/// The collector for a real device. A device that cannot be read yet (missing
/// credentials, say) gets a collector that fails with the reason, so its
/// status says why and it is retried (picking up new settings) with backoff.
pub fn factory(host: HostRef) -> Factory {
    Arc::new(move |d: &Device| {
        // The freshest row: a collector restarted after a failure must see
        // a changed address or key (e.g. a Tuya device found at a new IP).
        let d = host.device(&d.id).unwrap_or_else(|| d.clone());
        let built = match d.kind.as_str() {
            "felicity_inverter" => felicity::collector(&d, &host),
            "ecoflow_delta" => ecoflow::collector(&d, &host),
            "srne_controller" => srne::collector(&d, &host),
            "tcl_ac" => tcl::collector(&d, &host),
            "byd_car" => byd::collector(&d, &host),
            k if k.starts_with("tuya_") => tuya::collector(&d, &host),
            "nest_camera" => nest::collector(&d, &host),
            "bambu_printer" => bambu::collector(&d, &host),
            "intelbras_camera" => onvif::collector(&d, &host),
            "jbd_bms" => jbd::collector(&d, &host),
            _ => return None,
        };
        Some(match built {
            Ok(c) => c,
            Err(reason) => util::failing(reason),
        })
    })
}

/// Onboarding adapters of the real connectors.
pub fn adapters(host: HostRef) -> Vec<Arc<dyn Adapter>> {
    vec![
        felicity::adapter(host.clone()),
        ecoflow::adapter(host.clone()),
        srne::adapter(host.clone()),
        jbd::adapter(host.clone()),
        tuya::adapter(host.clone()),
        tcl::adapter(host.clone()),
        onvif::adapter(host.clone()),
        nest::adapter(host.clone()),
        bambu::adapter(host.clone()),
        byd::adapter(host),
        label_printer::adapter(),
    ]
}

/// Commands are logged to the activity log so it is visible who changed what
/// (the original dashboard route audits SRNE, Bambu and EcoFlow).
fn audit(host: &HostRef, device: &Device, commands: &[(String, Value)], ok: bool, error: Option<&str>) {
    let cmds: Vec<Value> = commands.iter().map(|(c, v)| json!({"code": c, "value": v})).collect();
    let message = format!(
        "{}: {}{}",
        if ok { "Manual command" } else { "Manual command failed" },
        device.name,
        error.map(|e| format!(" — {e}")).unwrap_or_default()
    );
    host.emit_event(
        if ok { event_type::ACTION_EXECUTED } else { event_type::ACTION_FAILED },
        message,
        Some(json!({"source": "dashboard", "deviceId": device.id, "commands": cmds, "userId": Value::Null})),
        now_ms(),
    );
}

/// Sends commands to a device; same answers as the original `/api/devices/:id/command`.
pub async fn command(app: &App, device: &Device, commands: &[(String, Value)]) -> Result<Value, (u16, String)> {
    let host = host_of(app);
    let kind = device.kind.as_str();
    let res = match kind {
        k if k.starts_with("tuya_") => return tuya::command(&host, device, commands).await,
        "tcl_ac" => return tcl::command(&host, device, commands).await,
        "byd_car" => return byd::command(&host, device, commands).await,
        "srne_controller" => srne::command(&host, device, commands).await,
        "bambu_printer" => bambu::command(&host, device, commands).await,
        "ecoflow_delta" => ecoflow::command(&host, device, commands).await,
        _ => return Err((400, format!("Commands not supported for device type: {kind}"))),
    };
    // Validation errors (400, nothing sent) are not audited.
    match &res {
        Ok(_) => audit(&host, device, commands, true, None),
        Err((502, e)) => audit(&host, device, commands, false, Some(e)),
        Err(_) => {}
    }
    res
}

/// Rule action `ecoflow_set_quota`: `cfg` is `{deviceId, moduleType, operateType, params}`.
pub async fn ecoflow_set_quota(app: &App, device_id: &str, cfg: &Value) -> anyhow::Result<()> {
    ecoflow::set_quota(&host_of(app), device_id, cfg).await
}

/// Readings computed from an incoming batch: the battery_bank estimate from
/// the batteries in the bank that report (the original's BankEstimatorService).
/// Not in demo mode, where the simulated home reports its banks itself.
pub fn derived_batches(app: &App, batch: &nunsolar_core::ReadingBatch) -> Vec<nunsolar_core::ReadingBatch> {
    if app.is_demo() {
        return vec![];
    }
    let est = app.ext.get::<std::sync::Mutex<nunsolar_jbd::bank::BankEstimator>>();
    let mut est = est.lock().unwrap_or_else(|p| p.into_inner());
    est.handle(batch, now_ms(), &|| app.store.devices().unwrap_or_default())
}

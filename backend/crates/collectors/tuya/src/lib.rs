//! Tuya connector: cloud OpenAPI client (signed, with a persisted daily call
//! budget), LAN client (protocol 3.3 / 3.4), UDP discovery, and the
//! collector (local polling with cloud fallback, shadow-properties
//! augmentation for custom DPs, water-quality mapping), and smoke / gas
//! detectors read through the cloud event log (`alarm_log`).

pub mod alarm_log;
pub mod cloud;
pub mod collector;
pub mod local;
pub mod metrics;
pub mod protocol;
pub mod scanner;
pub mod service;
pub mod siblings;
pub mod switch_channels;
pub mod switch_hub;

use futures_util::future::BoxFuture;
use serde_json::Value;

pub use alarm_log::{is_alarm_category, GAS_CATEGORY, SMOKE_CATEGORY};
pub use cloud::{ReportLog, TuyaCloudClient, TuyaQuotaError, UsageStore, DEFAULT_TUYA_DAILY_BUDGET};
pub use collector::{OnStatus, TuyaCollector, TuyaFallback};
pub use local::{LocalOptions, TuyaLocalClient};
pub use scanner::{scan_local_devices, ScannedTuyaDevice};
pub use switch_channels::{is_default_switch_code, is_foreign_switch_command, is_relay_code, plan_switch_channels, switch_channels, to_switch_channel, SwitchChannelPlan};
pub use switch_hub::{SwitchHub, PollerFactory};

/// One data point: `{ code, value }`, as the cloud API and commands use.
#[derive(Debug, Clone, PartialEq)]
pub struct DpStatus {
    pub code: String,
    pub value: Value,
}

impl DpStatus {
    pub fn new(code: &str, value: Value) -> Self {
        DpStatus { code: code.into(), value }
    }
}

/// A v2.0 shadow property (includes custom DPs the status endpoint omits).
#[derive(Debug, Clone, PartialEq)]
pub struct ShadowProperty {
    pub code: Option<String>,
    pub dp_id: Option<i64>,
    pub value: Value,
}

/// What the collector and commands need from a Tuya client (local or cloud).
pub trait TuyaClient: Send + Sync {
    fn get_device_status<'a>(&'a self, device_id: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<DpStatus>>>;
    fn set_device_state<'a>(&'a self, device_id: &'a str, commands: &'a [DpStatus]) -> BoxFuture<'a, anyhow::Result<()>>;
    /// Cloud only.
    fn supports_shadow(&self) -> bool {
        false
    }
    fn get_shadow_properties<'a>(&'a self, _device_id: &'a str) -> BoxFuture<'a, anyhow::Result<Vec<ShadowProperty>>> {
        Box::pin(async { anyhow::bail!("shadow properties are cloud-only") })
    }
}

/// Default region host when `tuya_base_url` is not set.
pub const DEFAULT_BASE_URL: &str = "https://openapi.tuyaus.com";

/// Region (onboarding select) → API host.
pub fn region_host(region: &str) -> &'static str {
    match region {
        "us-e" => "https://openapi-ueaz.tuyaus.com",
        "eu" => "https://openapi.tuyaeu.com",
        "eu-w" => "https://openapi-weaz.tuyaeu.com",
        "cn" => "https://openapi.tuyacn.com",
        "in" => "https://openapi.tuyain.com",
        _ => DEFAULT_BASE_URL,
    }
}

/// Tuya product category → NunSolar device type.
pub fn category_to_type(category: &str) -> &'static str {
    match category {
        "kg" | "tdq" => "tuya_switch",
        "cz" | "pc" => "tuya_plug",
        "wsdcg" | "mcs" | "ywbj" | "rqbj" | "pir" | "sj" => "tuya_sensor",
        _ => "tuya_switch",
    }
}

/// Cloud-mode devices are never polled faster than this.
pub const CLOUD_POLL_FLOOR_MS: u64 = 5 * 60_000;

/// How many cloud calls a day one cloud-mode device costs.
pub fn cloud_calls_per_device_per_day(poll_interval_ms: u64) -> u64 {
    86_400_000u64.div_ceil(poll_interval_ms.max(CLOUD_POLL_FLOOR_MS))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn regions_categories_and_cost() {
        assert_eq!(region_host("eu"), "https://openapi.tuyaeu.com");
        assert_eq!(region_host("mars"), DEFAULT_BASE_URL);
        assert_eq!(category_to_type("cz"), "tuya_plug");
        assert_eq!(category_to_type("sj"), "tuya_sensor");
        assert_eq!(category_to_type("zz"), "tuya_switch");
        assert_eq!(cloud_calls_per_device_per_day(60_000), 288);
        assert_eq!(cloud_calls_per_device_per_day(30 * 60_000), 48);
    }
}

//! JBD ("XiaoXiang") BMS batteries: the read-only BMS protocol, readings, the
//! HTTP transport to the Bluetooth helper, the collector, the battery-bank
//! estimate, and the helper itself (`bridge`, binary `jbd-bridge`).

pub mod bank;
pub mod bridge;
pub mod collector;
pub mod http;
pub mod protocol;
pub mod readings;
pub mod transport;

pub use bank::{estimate_bank, BankEstimator};
pub use collector::{describe_bms_problem, read_bms_sample, BmsSample, JbdCollector, OnProblem};
pub use http::{bridge_url_from_env, poll_interval_from_env, HttpBmsTransport, DEFAULT_BRIDGE_URL};
pub use transport::{normalize_address, BmsActivity, BmsCode, BmsError, BmsTransport, NearbyBms};

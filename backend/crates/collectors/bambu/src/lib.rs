//! Bambu Lab printers on the local network: the printer's own MQTT broker
//! (TLS :8883, user `bblp`, password = LAN access code), report → readings,
//! print-job tracking, pause/resume/stop/light commands, one-shot probe for
//! onboarding, and camera frames (TLS :6000).

pub mod camera;
pub mod client;
pub mod collector;
pub mod jobs;
pub mod mappings;
pub mod probe;

pub use camera::camera_frame;
pub use client::{config_of, run, send_command, BambuConfig, SendError};
pub use collector::{CollectorCore, CoreOptions};
pub use jobs::{PrintJob, PrintJobTracker};
pub use mappings::{command_payload, commands_to_bambu, merge_report, pushall_payload, state_to_readings, BambuCommand};
pub use probe::{probe_printer, probe_with, ProbeError, ProbeFailure};

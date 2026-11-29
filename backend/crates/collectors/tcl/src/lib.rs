//! TCL Home air conditioners: account login, AWS Cognito credentials, the AWS
//! IoT device shadow over HTTPS with our own SigV4 signer (no AWS SDK),
//! shadow ↔ metric/command mappings, collector and onboarding.

pub mod client;
pub mod collector;
pub mod mappings;
pub mod onboarding;
pub mod sigv4;

pub use client::{saved_account, shared_client, TclClient, TclDevice};
pub use collector::{config, run, Config};
pub use mappings::{command_to_desired, commands_to_desired, shadow_to_readings};

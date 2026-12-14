//! Unipower UPLFP48-100 battery banks (48 V LiFePO4, packs linked on their
//! LINK ports). The master pack, with RS485 protocol "5" chosen on its screen,
//! answers Modbus RTU (9600 8N1, function 0x04) with whole-bank totals.
//! NunSolar reaches it through a transparent RS485-to-TCP bridge: raw RTU
//! frames on a TCP socket, no Modbus TCP header.
//!
//! Read-only: the only request this crate can build is function 0x04
//! (read input registers). Nothing is ever written to the battery.

pub mod client;
pub mod collector;
pub mod registers;

pub use client::{read_bank, ReadError, RtuBridge, RetryPolicy};
pub use collector::{poll_interval_from_env, OnProblem, UnipowerCollector, DEFAULT_PORT, DEFAULT_SLAVE_ID};
pub use registers::{decode, is_plausible, to_readings, BankReadings, UnipowerSample, REGISTER_COUNT};

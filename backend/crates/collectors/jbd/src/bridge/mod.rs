//! The Bluetooth helper (`jbd-bridge`): a small process next to the NunSolar
//! server and the only one that goes near Bluetooth. It reads JBD batteries
//! through the host's BlueZ and hands the raw reply frames to the server over
//! loopback HTTP. It needs no secrets, no database and no writable disk.

pub mod ble;
#[cfg(feature = "ble")]
pub mod bluez;
pub mod server;

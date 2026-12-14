//! Reads a Unipower bank once through its RS485 bridge and prints what NunSolar
//! would store. Read-only (function 0x04 only).
//!
//!   cargo run -p nunsolar-unipower --example read_once -- 100.108.160.34 7020 1

use nunsolar_unipower::{decode, is_plausible, read_bank, to_readings, RetryPolicy, RtuBridge};

#[tokio::main]
async fn main() -> anyhow::Result<()> {
    let args: Vec<String> = std::env::args().collect();
    let bridge = RtuBridge {
        host: args.get(1).cloned().unwrap_or_else(|| "127.0.0.1".into()),
        port: args.get(2).and_then(|p| p.parse().ok()).unwrap_or(7020),
        slave_id: args.get(3).and_then(|p| p.parse().ok()).unwrap_or(1),
    };
    let policy = RetryPolicy::default();
    let started = std::time::Instant::now();
    let regs = read_bank(&bridge, &policy).await?;
    println!("registers 0..31 ({} ms): {:?}", started.elapsed().as_millis(), regs);
    let sample = decode(&regs)?;
    println!("{sample:#?}\nplausible 48 V bank: {}", is_plausible(&sample));
    let r = to_readings(&sample);
    for x in r.fast.iter().chain(r.slow.iter().map(|s| &s.reading)) {
        println!("  {:<26} {} {}", x.metric_name, x.value, x.unit.as_deref().unwrap_or(""));
    }
    Ok(())
}

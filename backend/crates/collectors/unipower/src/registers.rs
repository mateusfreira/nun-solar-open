//! The master pack's input registers (function 0x04, one read of 0..31) and
//! the readings NunSolar stores from them.

use nunsolar_collector_common::slow::SlowReading;
use nunsolar_core::Reading;

/// Registers 0..31 in one request.
pub const REGISTER_COUNT: u16 = 32;
/// Charge current each pack may take, as the pack label states (100 A).
pub const PACK_MAX_CHARGE_A: f64 = 100.0;
/// Capacity of one UPLFP48-100 pack.
pub const PACK_CAPACITY_AH: f64 = 100.0;

/// One decoded read of the whole bank.
#[derive(Debug, Clone, PartialEq)]
pub struct UnipowerSample {
    pub voltage_v: f64,
    /// Positive while charging.
    pub current_a: f64,
    pub temperature_c: f64,
    pub soc_pct: f64,
    pub soh_pct: f64,
    pub charge_voltage_v: f64,
    pub low_voltage_cutoff_v: f64,
    pub charge_current_limit_a: f64,
    /// Packs linked to the master; None when the charge limit is not reported.
    pub pack_count: Option<u32>,
    /// Raw status word (4 seen while charging; not decoded yet).
    pub status: u16,
}

pub fn round(v: f64, digits: i32) -> f64 {
    let p = 10f64.powi(digits);
    (v * p).round() / p
}

/// Registers 0..31 → the bank's values. Fails when fewer than 21 registers came.
pub fn decode(regs: &[u16]) -> anyhow::Result<UnipowerSample> {
    if regs.len() < 21 {
        anyhow::bail!("Expected at least 21 registers, got {}.", regs.len());
    }
    let charge_current_limit_a = round(regs[8] as f64 / 100.0, 2);
    // The master advertises 100 A per linked pack (the per-pack maximum on the
    // label: 200 A with 2 linked, 500 A with 5), so the pack count is the limit
    // divided by 100 A. It holds only while every pack is a 100 A UPLFP48-100.
    let pack_count = (charge_current_limit_a > 0.0).then(|| (charge_current_limit_a / PACK_MAX_CHARGE_A).round() as u32);
    Ok(UnipowerSample {
        voltage_v: round(regs[10] as f64 / 100.0, 2),
        current_a: round(regs[12] as i16 as f64 / 10.0, 1),
        temperature_c: round(regs[13] as i16 as f64 / 10.0, 1),
        soc_pct: round(regs[14] as f64 / 10.0, 1),
        soh_pct: regs[20] as f64,
        charge_voltage_v: round(regs[2] as f64 / 100.0, 2),
        low_voltage_cutoff_v: round(regs[4] as f64 / 100.0, 2),
        charge_current_limit_a,
        pack_count,
        status: regs[15],
    })
}

/// True when the values look like a 48 V bank and not a garbled or empty reply.
pub fn is_plausible(s: &UnipowerSample) -> bool {
    (30.0..=65.0).contains(&s.voltage_v) && (0.0..=100.0).contains(&s.soc_pct) && s.current_a.abs() <= 1000.0
}

#[derive(Debug, Clone, PartialEq)]
pub struct BankReadings {
    /// Stored every poll.
    pub fast: Vec<Reading>,
    /// Stored the first time, on change, or on the heartbeat.
    pub slow: Vec<SlowReading>,
}

fn rd(m: &str, v: f64, unit: Option<&str>) -> Reading {
    Reading::new(m, v, unit)
}

fn slow(m: &str, v: f64, unit: Option<&str>, tolerance: f64) -> SlowReading {
    SlowReading { reading: rd(m, v, unit), tolerance }
}

pub fn to_readings(s: &UnipowerSample) -> BankReadings {
    let fast = vec![
        rd("battery_voltage", s.voltage_v, Some("V")),
        rd("battery_current", s.current_a, Some("A")),
        rd("battery_power", round(s.voltage_v * s.current_a, 1), Some("W")),
        rd("battery_soc", s.soc_pct, Some("%")),
        rd("battery_temperature", s.temperature_c, Some("C")),
    ];
    let mut sl = vec![
        slow("battery_soh", s.soh_pct, Some("%"), 0.0),
        slow("bms_charge_voltage", s.charge_voltage_v, Some("V"), 0.0),
        slow("bms_low_voltage_cutoff", s.low_voltage_cutoff_v, Some("V"), 0.0),
        slow("bms_charge_current_limit", s.charge_current_limit_a, Some("A"), 0.0),
        slow("bms_status", s.status as f64, None, 0.0),
    ];
    if let Some(n) = s.pack_count {
        let capacity = n as f64 * PACK_CAPACITY_AH;
        sl.push(slow("bms_pack_count", n as f64, None, 0.0));
        sl.push(slow("battery_capacity_ah", capacity, Some("Ah"), 0.0));
        // From the BMS's own %, so it moves with it (0.1 % of 500 Ah = 0.5 Ah).
        sl.push(slow("battery_remaining_ah", round(s.soc_pct / 100.0 * capacity, 1), Some("Ah"), 0.4));
    }
    BankReadings { fast, slow: sl }
}

#[cfg(test)]
pub mod tests {
    use super::*;

    /// Registers 0..31 as read from the real bank (5 packs, charging).
    pub const REAL: [u16; 32] = [
        2, 0, 5250, 0, 4320, 0, 0, 0, 50000, 0, 4992, 0, 445, 280, 480, 4, 0, 0, 0xffff, 0xffff, 100, 0xffff, 0xffff, 0xffff, 0xffff,
        0xffff, 0xffff, 0xffff, 0xffff, 0xffff, 0x0801, 0x0901,
    ];

    #[test]
    fn decodes_the_real_bank() {
        let s = decode(&REAL).unwrap();
        assert_eq!(
            s,
            UnipowerSample {
                voltage_v: 49.92,
                current_a: 44.5,
                temperature_c: 28.0,
                soc_pct: 48.0,
                soh_pct: 100.0,
                charge_voltage_v: 52.5,
                low_voltage_cutoff_v: 43.2,
                charge_current_limit_a: 500.0,
                pack_count: Some(5),
                status: 4,
            }
        );
    }

    #[test]
    fn negative_current_and_temperature_are_signed() {
        let mut r = REAL;
        r[12] = (-123i16) as u16;
        r[13] = (-50i16) as u16;
        let s = decode(&r).unwrap();
        assert_eq!((s.current_a, s.temperature_c), (-12.3, -5.0));
        let fast = to_readings(&s).fast;
        assert_eq!(fast.iter().find(|x| x.metric_name == "battery_power").unwrap().value, -614.0);
    }

    #[test]
    fn two_packs_and_an_unknown_limit() {
        let mut r = REAL;
        r[8] = 20000;
        assert_eq!(decode(&r).unwrap().pack_count, Some(2));
        r[8] = 0;
        let s = decode(&r).unwrap();
        assert_eq!((s.pack_count, s.charge_current_limit_a), (None, 0.0));
        let names: Vec<String> = to_readings(&s).slow.into_iter().map(|x| x.reading.metric_name).collect();
        assert!(!names.contains(&"bms_pack_count".to_string()));
        assert!(!names.contains(&"battery_remaining_ah".to_string()));
    }

    #[test]
    fn only_a_48v_bank_is_plausible() {
        assert!(is_plausible(&decode(&REAL).unwrap()));
        for (i, v) in [(10usize, 0u16), (10, 9000), (14, 1001), (12, 10001)] {
            let mut r = REAL;
            r[i] = v;
            assert!(!is_plausible(&decode(&r).unwrap()), "r{i}={v}");
        }
    }

    #[test]
    fn too_few_registers() {
        assert!(decode(&REAL[..10]).is_err());
    }

    #[test]
    fn readings_with_units() {
        let r = to_readings(&decode(&REAL).unwrap());
        let f = |m: &str| r.fast.iter().find(|x| x.metric_name == m).map(|x| (x.value, x.unit.clone()));
        assert_eq!(f("battery_voltage"), Some((49.92, Some("V".into()))));
        assert_eq!(f("battery_current"), Some((44.5, Some("A".into()))));
        assert_eq!(f("battery_power"), Some((2221.4, Some("W".into()))));
        assert_eq!(f("battery_soc"), Some((48.0, Some("%".into()))));
        assert_eq!(f("battery_temperature"), Some((28.0, Some("C".into()))));
        let s = |m: &str| r.slow.iter().find(|x| x.reading.metric_name == m).map(|x| x.reading.value);
        assert_eq!(s("battery_soh"), Some(100.0));
        assert_eq!(s("bms_charge_voltage"), Some(52.5));
        assert_eq!(s("bms_low_voltage_cutoff"), Some(43.2));
        assert_eq!(s("bms_charge_current_limit"), Some(500.0));
        assert_eq!(s("bms_pack_count"), Some(5.0));
        assert_eq!(s("battery_capacity_ah"), Some(500.0));
        assert_eq!(s("battery_remaining_ah"), Some(240.0));
        assert_eq!(s("bms_status"), Some(4.0));
    }
}

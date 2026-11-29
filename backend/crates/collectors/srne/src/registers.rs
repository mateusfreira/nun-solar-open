//! SRNE MPPT charge-controller Modbus registers (SRNE_MODBUS PROTOCOL V3.9,
//! block 0x0100). The SRNE cloud returns this exact frame as the `returndata`
//! hex string for the controller.
//!
//! A read response is `[addr, func, byteCount, data..., crcLo, crcHi]`;
//! register N (0x0100 = index 0) is a big-endian word at data offset 3 + N*2.

use nunsolar_collector_common::{r, Reading};

pub const REG_START: u16 = 0x0100;
/// 0x0100..0x0122 inclusive (35 registers).
pub const REG_COUNT: u16 = 0x23;
/// Write 1 = on / 0 = off, function 0x06.
pub const LOAD_REGISTER: u16 = 0x010a;
/// Controller "Charge/discharge switch" (1 = on, 0 = off). Off → on restarts
/// charging. Never write DF02 (factory reset) or DF05 (clear history).
pub const CHARGE_SWITCH_REGISTER: u16 = 0xdf00;

pub fn charging_state_label(v: u16) -> Option<&'static str> {
    Some(match v {
        0 => "deactivated",
        1 => "activated",
        2 => "mppt",
        3 => "equalizing",
        4 => "boost",
        5 => "floating",
        6 => "current_limiting",
        _ => return None,
    })
}

pub fn crc16(data: &[u8]) -> u16 {
    let mut crc: u16 = 0xffff;
    for b in data {
        crc ^= *b as u16;
        for _ in 0..8 {
            crc = if crc & 1 == 1 { (crc >> 1) ^ 0xa001 } else { crc >> 1 };
        }
    }
    crc
}

fn with_crc(body: Vec<u8>) -> Vec<u8> {
    let c = crc16(&body);
    let mut out = body;
    out.push((c & 0xff) as u8);
    out.push((c >> 8) as u8);
    out
}

pub fn build_read_frame(addr: u8, reg: u16, count: u16) -> Vec<u8> {
    with_crc(vec![addr, 0x03, (reg >> 8) as u8, reg as u8, (count >> 8) as u8, count as u8])
}

/// Modbus function 0x06 (write single register) frame with CRC.
pub fn build_write_frame(addr: u8, reg: u16, value: u16) -> Vec<u8> {
    with_crc(vec![addr, 0x06, (reg >> 8) as u8, reg as u8, (value >> 8) as u8, value as u8])
}

pub fn build_load_frame(addr: u8, on: bool) -> Vec<u8> {
    build_write_frame(addr, LOAD_REGISTER, on as u16)
}

pub fn build_charge_switch_frame(addr: u8, on: bool) -> Vec<u8> {
    build_write_frame(addr, CHARGE_SWITCH_REGISTER, on as u16)
}

#[derive(Debug, Clone, PartialEq)]
pub enum Parsed {
    Words(Vec<u16>),
    Exception(u8),
}

pub fn hex_to_bytes(hex: &str) -> Vec<u8> {
    let clean: Vec<u8> = hex.bytes().filter(|c| c.is_ascii_hexdigit()).collect();
    clean
        .chunks(2)
        .filter(|c| c.len() == 2)
        .map(|c| u8::from_str_radix(std::str::from_utf8(c).unwrap_or("00"), 16).unwrap_or(0))
        .collect()
}

/// Register words from a function-0x03 response. Verifies the CRC and
/// tolerates leading noise; `addr` 0xFF matches any address.
pub fn parse_response(buf: &[u8], addr: u8) -> Option<Parsed> {
    if buf.len() < 5 {
        return None;
    }
    for off in 0..=buf.len() - 5 {
        if addr != 0xff && buf[off] != addr {
            continue;
        }
        if buf[off + 1] == 0x03 {
            let n = buf[off + 2] as usize;
            let end = off + 3 + n + 2;
            if end > buf.len() {
                continue;
            }
            let frame = &buf[off..end - 2];
            let want = buf[end - 2] as u16 | ((buf[end - 1] as u16) << 8);
            if crc16(frame) != want {
                continue;
            }
            let words = (0..n / 2).map(|i| ((buf[off + 3 + i * 2] as u16) << 8) | buf[off + 4 + i * 2] as u16).collect();
            return Some(Parsed::Words(words));
        }
        if buf[off + 1] & 0x80 != 0 {
            return Some(Parsed::Exception(buf[off + 2]));
        }
    }
    None
}

/// `parse_response` of a hex string, words only.
pub fn parse_hex_words(hex: &str) -> Option<Vec<u16>> {
    match parse_response(&hex_to_bytes(hex), 0xff) {
        Some(Parsed::Words(w)) => Some(w),
        _ => None,
    }
}

/// b7 = sign, b0-b6 = magnitude (SRNE temperature convention).
fn signed_temp(byte: u16) -> f64 {
    if byte & 0x80 != 0 {
        -((byte & 0x7f) as f64)
    } else {
        (byte & 0x7f) as f64
    }
}

pub fn round(v: f64, d: i32) -> f64 {
    let f = 10f64.powi(d);
    // JavaScript Math.round (half up).
    (v * f + 0.5).floor() / f
}

pub fn decode_telemetry(regs: &[u16]) -> anyhow::Result<Vec<Reading>> {
    if regs.len() < 0x1f {
        anyhow::bail!("need >= 31 registers, got {}", regs.len());
    }
    let w = |reg: u16| regs[(reg - REG_START) as usize];
    let batt_v = w(0x0101) as f64 * 0.1;
    let charge_a = w(0x0102) as f64 * 0.01;
    let temp = w(0x0103);
    let load_state = w(0x0120);
    // JavaScript `(hi << 16) | lo` is a signed 32-bit value: kept as such so
    // the stored fault_bits match the original exactly.
    let faults = if regs.len() >= REG_COUNT as usize { (((w(0x0121) as u32) << 16) | w(0x0122) as u32) as i32 } else { 0 };
    Ok(vec![
        r("battery_soc", (w(0x0100) & 0xff) as f64, "%"),
        r("battery_voltage", round(batt_v, 2), "V"),
        r("battery_charge_current", round(charge_a, 2), "A"),
        r("battery_charge_power", round(batt_v * charge_a, 1), "W"),
        r("inverter_temperature", signed_temp(temp >> 8), "°C"),
        r("battery_temperature", signed_temp(temp & 0xff), "°C"),
        r("load_voltage", round(w(0x0104) as f64 * 0.1, 2), "V"),
        r("load_current", round(w(0x0105) as f64 * 0.01, 2), "A"),
        r("load_power", w(0x0106) as f64, "W"),
        r("pv_voltage", round(w(0x0107) as f64 * 0.1, 2), "V"),
        r("pv_current", round(w(0x0108) as f64 * 0.01, 2), "A"),
        r("pv_power", w(0x0109) as f64, "W"),
        r("generation_today_wh", w(0x0113) as f64, "Wh"),
        r("consumption_today_wh", w(0x0114) as f64, "Wh"),
        r("load_state", if (load_state >> 8) & 0x80 != 0 { 1.0 } else { 0.0 }, ""),
        r("charging_state", (load_state & 0xff) as f64, ""),
        r("fault_bits", faults as f64, ""),
    ])
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::HashMap;

    /// Real 0x0100 block captured from the SRNE cloud (Shiner2460): evening,
    /// battery 21.2 V, no PV, 1.2 kWh generated.
    const LIVE_0100: &str = "ff0346000000d400001819000000000000002600000000000000d4010405a50000017b0000002e000004b2000000260005000800000cea0000000000015c1d0000000000000000000144eb";

    pub fn frame_for(regs: &[u16], addr: u8) -> Vec<u8> {
        let mut body = vec![addr, 0x03, (regs.len() * 2) as u8];
        for w in regs {
            body.push((w >> 8) as u8);
            body.push(*w as u8);
        }
        with_crc(body)
    }

    fn example_regs() -> Vec<u16> {
        let mut r = vec![0u16; REG_COUNT as usize];
        let i = |reg: u16| (reg - REG_START) as usize;
        r[i(0x0100)] = 0x0037;
        r[i(0x0101)] = 0x007a;
        r[i(0x0102)] = 0x010a;
        r[i(0x0103)] = 0x1c19;
        r[i(0x0104)] = 0x007a;
        r[i(0x0105)] = 0x040b;
        r[i(0x0106)] = 0x007e;
        r[i(0x0107)] = 0x00c8;
        r[i(0x0108)] = 0x010a;
        r[i(0x0109)] = 0x0035;
        r[i(0x0113)] = 0x03de;
        r[i(0x0114)] = 0x01e3;
        r[i(0x0120)] = (0x80 << 8) | 0x02;
        r
    }

    fn by_metric(rs: &[Reading]) -> HashMap<String, f64> {
        rs.iter().map(|r| (r.metric_name.clone(), r.value)).collect()
    }

    #[test]
    fn builds_the_controller_read_frame() {
        let f = build_read_frame(0xff, REG_START, REG_COUNT);
        assert_eq!(&f[..6], &[0xff, 0x03, 0x01, 0x00, 0x00, 0x23]);
        assert_eq!(crc16(&f[..6]), f[6] as u16 | ((f[7] as u16) << 8));
    }

    #[test]
    fn builds_the_load_command_at_010a() {
        let on = build_load_frame(0xff, true);
        let off = build_load_frame(0xff, false);
        assert_eq!(on[1], 0x06);
        assert_eq!(((on[2] as u16) << 8) | on[3] as u16, LOAD_REGISTER);
        assert_eq!(on[5], 1);
        assert_eq!(off[5], 0);
    }

    #[test]
    fn parses_valid_and_rejects_corrupted() {
        let regs = example_regs();
        assert_eq!(parse_response(&frame_for(&regs, 1), 1), Some(Parsed::Words(regs.clone())));
        let mut bad = frame_for(&regs, 1);
        bad[5] ^= 0xff;
        assert_ne!(parse_response(&bad, 1), Some(Parsed::Words(regs)));
    }

    #[test]
    fn parses_hex_with_leading_noise() {
        let hex = format!("00ffa5{}", hex::encode(frame_for(&example_regs(), 1)));
        assert_eq!(parse_response(&hex_to_bytes(&hex), 1), Some(Parsed::Words(example_regs())));
    }

    #[test]
    fn exception_response() {
        let f = with_crc(vec![1, 0x83, 2]);
        assert_eq!(parse_response(&f, 1), Some(Parsed::Exception(2)));
    }

    #[test]
    fn decodes_documented_example_values() {
        let m = by_metric(&decode_telemetry(&example_regs()).unwrap());
        assert_eq!(m["battery_soc"], 55.0);
        assert_eq!(m["battery_voltage"], 12.2);
        assert_eq!(m["battery_charge_current"], 2.66);
        assert_eq!(m["inverter_temperature"], 28.0);
        assert_eq!(m["battery_temperature"], 25.0);
        assert_eq!(m["load_power"], 126.0);
        assert_eq!(m["pv_voltage"], 20.0);
        assert_eq!(m["pv_power"], 53.0);
        assert_eq!(m["generation_today_wh"], 990.0);
        assert_eq!(m["load_state"], 1.0);
        assert_eq!(m["charging_state"], 2.0);
    }

    #[test]
    fn negative_temperatures_via_sign_bit() {
        let mut r = example_regs();
        r[3] = ((0x80 | 5) << 8) | (0x80 | 10);
        let m = by_metric(&decode_telemetry(&r).unwrap());
        assert_eq!(m["inverter_temperature"], -5.0);
        assert_eq!(m["battery_temperature"], -10.0);
    }

    #[test]
    fn decodes_the_real_captured_frame() {
        let regs = parse_hex_words(LIVE_0100).unwrap();
        let m = by_metric(&decode_telemetry(&regs).unwrap());
        assert_eq!(m["battery_voltage"], 21.2);
        assert_eq!(m["inverter_temperature"], 24.0);
        assert_eq!(m["battery_temperature"], 25.0);
        assert_eq!(m["pv_power"], 0.0);
        assert_eq!(m["generation_today_wh"], 1202.0);
    }

    #[test]
    fn write_frame_matches_the_crc_the_app_hard_codes() {
        // Vector only: DF02 (factory reset) is never sent by NunSolar.
        assert_eq!(hex::encode(build_write_frame(0xff, 0xdf02, 1)), "ff06df020001c7c0");
        assert_eq!(&hex::encode(build_charge_switch_frame(0xff, false))[..12], "ff06df000000");
        assert_eq!(&hex::encode(build_charge_switch_frame(0xff, true))[..12], "ff06df000001");
    }

    #[test]
    fn high_fault_bits_are_signed_like_javascript() {
        let mut r = example_regs();
        r[0x21] = 0x8400; // bits 31 and 26
        let m = by_metric(&decode_telemetry(&r).unwrap());
        assert_eq!(m["fault_bits"], ((0x8400u32 << 16) as i32) as f64);
    }
}

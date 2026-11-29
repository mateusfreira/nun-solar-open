//! JBD ("XiaoXiang") BMS serial protocol, as spoken over Bluetooth LE (service
//! ff00, replies notified on ff01, requests written to ff02).
//!
//! ```text
//! request  DD A5 <register> 00 <chk hi> <chk lo> 77
//! reply    DD <register> <status> <len> <data …> <chk hi> <chk lo> 77
//! ```
//!
//! The checksum is 0x10000 minus the sum of every byte between the start
//! marker pair and the checksum itself. A second byte of 5A instead of A5 makes
//! a request a WRITE (settings, MOSFET control): nothing here can build one.

/// The only registers NunSolar ever asks for: basic info, cell voltages, hardware name.
pub const READ_REGISTERS: [u8; 3] = [0x03, 0x04, 0x05];

pub const JBD_SERVICE_UUID: &str = "0000ff00-0000-1000-8000-00805f9b34fb";
pub const JBD_NOTIFY_UUID: &str = "0000ff01-0000-1000-8000-00805f9b34fb";
pub const JBD_WRITE_UUID: &str = "0000ff02-0000-1000-8000-00805f9b34fb";

const START: u8 = 0xdd;
const END: u8 = 0x77;
const READ: u8 = 0xa5;

pub fn is_read_register(r: u8) -> bool {
    READ_REGISTERS.contains(&r)
}

/// A JSON value that is exactly one of the read registers (3, 4 or 5 as a number).
pub fn read_register_of(v: &serde_json::Value) -> Option<u8> {
    let f = v.as_f64()?;
    if f.fract() != 0.0 || !(0.0..=255.0).contains(&f) {
        return None;
    }
    let r = f as u8;
    is_read_register(r).then_some(r)
}

#[derive(Debug, Clone, PartialEq)]
pub struct FrameError(pub String);

impl std::fmt::Display for FrameError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for FrameError {}

fn ferr(m: impl Into<String>) -> FrameError {
    FrameError(m.into())
}

/// The 7-byte request that asks for one register. Errors for anything but the three reads.
pub fn build_read_request(register: u8) -> Result<[u8; 7], FrameError> {
    if !is_read_register(register) {
        return Err(ferr(format!("JBD register {register} is not one NunSolar reads")));
    }
    let sum = (0x10000u32 - register as u32) & 0xffff; // over [register, length = 0]
    Ok([START, READ, register, 0x00, (sum >> 8) as u8, (sum & 0xff) as u8, END])
}

/// Last line of defence at the place bytes leave for the battery: a read request, or nothing.
pub fn assert_read_frame(frame: &[u8]) -> Result<(), FrameError> {
    let refuse = || ferr("Refusing to send to the battery: not a JBD read request");
    let shape = frame.len() == 7 && frame[0] == START && frame[1] == READ && is_read_register(frame[2]) && frame[3] == 0 && frame[6] == END;
    if !shape {
        return Err(refuse());
    }
    let expected = build_read_request(frame[2]).map_err(|_| refuse())?;
    if frame[4] != expected[4] || frame[5] != expected[5] {
        return Err(refuse());
    }
    Ok(())
}

/// Puts notification chunks (≤ 20 bytes each) back together into whole reply frames.
#[derive(Default)]
pub struct FrameAssembler {
    buf: Vec<u8>,
}

impl FrameAssembler {
    pub fn new() -> Self {
        Self::default()
    }

    /// Feed one chunk; returns a whole frame once its last byte has arrived.
    pub fn push(&mut self, chunk: &[u8]) -> Option<Vec<u8>> {
        self.buf.extend_from_slice(chunk);
        let Some(start) = self.buf.iter().position(|b| *b == START) else {
            self.buf.clear();
            return None;
        };
        if start > 0 {
            self.buf.drain(..start);
        }
        if self.buf.len() < 4 {
            return None;
        }
        let total = 4 + self.buf[3] as usize + 3;
        if self.buf.len() < total {
            return None;
        }
        let frame: Vec<u8> = self.buf.drain(..total).collect();
        Some(frame)
    }

    pub fn reset(&mut self) {
        self.buf.clear();
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct JbdFrame {
    pub register: u8,
    pub data: Vec<u8>,
}

fn be16(d: &[u8], at: usize) -> u16 {
    u16::from_be_bytes([d[at], d[at + 1]])
}

/// Checks a reply frame (markers, length, checksum, status) and returns its data.
pub fn parse_frame(f: &[u8]) -> Result<JbdFrame, FrameError> {
    if f.len() < 7 || f[0] != START || f[f.len() - 1] != END {
        return Err(ferr("not a JBD frame"));
    }
    let len = f[3] as usize;
    if f.len() != 4 + len + 3 {
        return Err(ferr("JBD frame length does not match its length byte"));
    }
    let sum: u32 = f[2..4 + len].iter().map(|b| *b as u32).sum();
    if ((0x10000u32.wrapping_sub(sum)) & 0xffff) as u16 != be16(f, 4 + len) {
        return Err(ferr("JBD frame checksum mismatch"));
    }
    if f[2] != 0 {
        return Err(ferr(format!("the BMS answered register 0x{:x} with error status 0x{:x}", f[1], f[2])));
    }
    Ok(JbdFrame { register: f[1], data: f[4..4 + len].to_vec() })
}

#[derive(Debug, Clone, PartialEq)]
pub struct JbdBasicInfo {
    pub voltage_v: f64,
    /// Positive while charging.
    pub current_a: f64,
    pub remaining_ah: f64,
    /// Design capacity set in the BMS.
    pub nominal_ah: f64,
    /// Capacity the BMS has learned the pack really holds (newer firmware only).
    pub full_charge_ah: Option<f64>,
    pub cycles: u32,
    /// yyyy-mm-dd, or None when the BMS has none.
    pub production_date: Option<String>,
    /// Bit n set = cell n+1 is being balanced.
    pub balance_bits: u32,
    /// 0 = nothing tripped.
    pub protection_bits: u32,
    pub software_version: u8,
    pub soc_pct: f64,
    pub charge_fet: bool,
    pub discharge_fet: bool,
    pub cell_count: u32,
    pub temperatures_c: Vec<f64>,
}

/// `Number(n.toFixed(digits))`.
pub fn round(n: f64, digits: usize) -> f64 {
    format!("{n:.digits$}").parse().unwrap_or(n)
}

/// Register 03. Capacity and current are in units of 10 mAh / 10 mA, voltage in 10 mV.
pub fn decode_basic_info(d: &[u8]) -> Result<JbdBasicInfo, FrameError> {
    if d.len() < 23 {
        return Err(ferr("JBD basic info is too short"));
    }
    let ntc = d[22] as usize;
    if d.len() < 23 + ntc * 2 {
        return Err(ferr("JBD basic info is shorter than its temperature count"));
    }
    let date = be16(d, 10);
    let day = date & 0x1f;
    let month = (date >> 5) & 0x0f;
    let nominal_ah = be16(d, 6) as f64 / 100.0;
    let mut info = JbdBasicInfo {
        voltage_v: be16(d, 0) as f64 / 100.0,
        current_a: i16::from_be_bytes([d[2], d[3]]) as f64 / 100.0,
        remaining_ah: be16(d, 4) as f64 / 100.0,
        nominal_ah,
        full_charge_ah: None,
        cycles: be16(d, 8) as u32,
        production_date: (day != 0 && month != 0).then(|| format!("{}-{:02}-{:02}", 2000 + (date >> 9), month, day)),
        // 12..13 hold cells 1-16, 14..15 cells 17-32.
        balance_bits: ((be16(d, 14) as u32) << 16) | be16(d, 12) as u32,
        protection_bits: be16(d, 16) as u32,
        software_version: d[18],
        soc_pct: d[19] as f64,
        charge_fet: d[20] & 0x01 != 0,
        discharge_fet: d[20] & 0x02 != 0,
        cell_count: d[21] as u32,
        temperatures_c: (0..ntc).map(|i| round((be16(d, 23 + i * 2) as f64 - 2731.0) / 10.0, 1)).collect(),
    };
    // Newer firmware appends: humidity (1), alarm (2), full-charge capacity (2), remaining (2), balance current (2).
    let extra = &d[23 + ntc * 2..];
    if extra.len() >= 5 {
        let full = be16(extra, 3) as f64 / 100.0;
        if full > 0.0 && full <= nominal_ah * 2.0 {
            info.full_charge_ah = Some(full);
        }
    }
    Ok(info)
}

/// Register 04: one voltage per cell, in volts.
pub fn decode_cell_voltages(d: &[u8]) -> Result<Vec<f64>, FrameError> {
    if d.len() % 2 != 0 {
        return Err(ferr("JBD cell voltages have an odd byte count"));
    }
    Ok((0..d.len() / 2).map(|i| be16(d, i * 2) as f64 / 1000.0).collect())
}

/// Register 05: the board's hardware name, e.g. "DP04S014L4S100A".
pub fn decode_hardware_name(d: &[u8]) -> String {
    d.iter().filter(|b| (0x20..=0x7e).contains(*b)).map(|b| *b as char).collect::<String>().trim().to_string()
}

pub fn to_hex(b: &[u8]) -> String {
    b.iter().map(|x| format!("{x:02x}")).collect()
}

/// Lower/upper-case hex with an even number of digits → bytes.
pub fn from_hex(s: &str) -> Option<Vec<u8>> {
    if s.is_empty() || s.len() % 2 != 0 || !s.bytes().all(|c| c.is_ascii_hexdigit()) {
        return None;
    }
    (0..s.len()).step_by(2).map(|i| u8::from_str_radix(&s[i..i + 2], 16).ok()).collect()
}

/// What the bits of a JBD protection status mean (`bms_protection_bits`).
pub const JBD_PROTECTION_FLAGS: [(u32, &str, &str); 13] = [
    (0, "cellOvervoltage", "cell over-voltage"),
    (1, "cellUndervoltage", "cell under-voltage"),
    (2, "packOvervoltage", "pack over-voltage"),
    (3, "packUndervoltage", "pack under-voltage"),
    (4, "chargeOverTemp", "too hot to charge"),
    (5, "chargeUnderTemp", "too cold to charge"),
    (6, "dischargeOverTemp", "too hot to discharge"),
    (7, "dischargeUnderTemp", "too cold to discharge"),
    (8, "chargeOvercurrent", "charge over-current"),
    (9, "dischargeOvercurrent", "discharge over-current"),
    (10, "shortCircuit", "short circuit"),
    (11, "frontEndError", "BMS chip error"),
    (12, "softwareLock", "switched off in the BMS app"),
];

/// The flags raised in `bits`, in bit order: (bit, key, label). Unknown bits are `bit13`, …
pub fn jbd_protection_flags(bits: u32) -> Vec<(u32, String, String)> {
    (0..16)
        .filter(|b| bits & (1 << b) != 0)
        .map(|b| match JBD_PROTECTION_FLAGS.iter().find(|f| f.0 == b) {
            Some(f) => (b, f.1.to_string(), f.2.to_string()),
            None => (b, format!("bit{b}"), format!("protection bit {b}")),
        })
        .collect()
}

#[cfg(test)]
pub mod fixtures {
    //! Replies captured from two real JBD DP04S014L4S100A batteries (12 V, 4
    //! cells, 100 Ah) on 2026-11-25. `chunks` are the Bluetooth notifications
    //! exactly as they arrived.
    use super::*;

    pub struct Reply {
        pub request: &'static str,
        pub chunks: &'static [&'static str],
    }

    pub const A_BASIC: Reply =
        Reply { request: "dda50300fffd77", chunks: &["dd030022053300002545271000ec30b800000000", "0000d0630304010bb3000000258025450000fa29", "77"] };
    pub const A_CELLS: Reply = Reply { request: "dda50400fffc77", chunks: &["dd0400080d010d010d020d01ffbf77"] };
    pub const A_HARDWARE: Reply = Reply { request: "dda50500fffb77", chunks: &["dd05000f44503034533031344c345331303041fc", "6c77"] };
    pub const B_BASIC: Reply =
        Reply { request: "dda50300fffd77", chunks: &["dd030022053800002572271000ef303b00000000", "0000d0640304010baf000000258025720000fa47", "77"] };
    pub const B_CELLS: Reply = Reply { request: "dda50400fffc77", chunks: &["dd0400080d0b0d0d0d0c0d0fff9177"] };

    pub fn frame_of(r: &Reply) -> Vec<u8> {
        from_hex(&r.chunks.concat()).unwrap()
    }

    /// A valid reply frame around `data`, for cases the real batteries did not show.
    pub fn make_frame(register: u8, data: &[u8], status: u8) -> Vec<u8> {
        let mut sum: u32 = status as u32 + data.len() as u32;
        for b in data {
            sum += *b as u32;
        }
        let chk = (0x10000 - sum) & 0xffff;
        let mut f = vec![0xdd, register, status, data.len() as u8];
        f.extend_from_slice(data);
        f.extend_from_slice(&[(chk >> 8) as u8, (chk & 0xff) as u8, 0x77]);
        f
    }

    #[derive(Default)]
    pub struct Basic {
        pub voltage: Option<f64>,
        pub current: Option<f64>,
        pub soc: Option<u8>,
        pub protection: Option<u16>,
        pub fets: Option<u8>,
        pub ntc: Option<Vec<f64>>,
    }

    /// Basic-info data with the given fields; everything else as battery A reported it.
    pub fn basic_data(o: Basic) -> Vec<u8> {
        let mut base = frame_of(&A_BASIC)[4..4 + 23].to_vec();
        if let Some(v) = o.voltage {
            base[0..2].copy_from_slice(&((v * 100.0).round() as u16).to_be_bytes());
        }
        if let Some(c) = o.current {
            base[2..4].copy_from_slice(&((c * 100.0).round() as i16).to_be_bytes());
        }
        if let Some(p) = o.protection {
            base[16..18].copy_from_slice(&p.to_be_bytes());
        }
        if let Some(s) = o.soc {
            base[19] = s;
        }
        if let Some(f) = o.fets {
            base[20] = f;
        }
        let temps = o.ntc.unwrap_or_else(|| vec![26.4]);
        base[22] = temps.len() as u8;
        for t in temps {
            base.extend_from_slice(&((t * 10.0 + 2731.0).round() as u16).to_be_bytes());
        }
        base
    }
}

#[cfg(test)]
mod tests {
    use super::fixtures::*;
    use super::*;

    #[test]
    fn builds_exactly_the_frames_the_real_batteries_answered() {
        assert_eq!(to_hex(&build_read_request(3).unwrap()), A_BASIC.request);
        assert_eq!(to_hex(&build_read_request(4).unwrap()), A_CELLS.request);
        assert_eq!(to_hex(&build_read_request(5).unwrap()), A_HARDWARE.request);
    }

    #[test]
    fn knows_only_the_three_read_registers() {
        assert_eq!(READ_REGISTERS, [3, 4, 5]);
        for r in [0x00, 0x01, 0x06, 0xe1, 0xff] {
            assert!(!is_read_register(r));
        }
        for v in [serde_json::json!(3.5), serde_json::json!("3"), serde_json::Value::Null, serde_json::json!(225)] {
            assert_eq!(read_register_of(&v), None);
        }
        assert_eq!(read_register_of(&serde_json::json!(4)), Some(4));
        assert!(build_read_request(0xe1).unwrap_err().0.contains("not one NunSolar reads"));
    }

    #[test]
    fn refuses_to_send_anything_that_is_not_a_read_request() {
        for r in READ_REGISTERS {
            assert!(assert_read_frame(&build_read_request(r).unwrap()).is_ok());
        }
        for f in ["dd5ae1020002ff1b77", "dd5a0300fffd77", "dda5e100ff1f77", "dda50300fffd", "dda50300fffc77", "dda50301fffd77", ""] {
            let bytes = from_hex(f).unwrap_or_default();
            assert!(assert_read_frame(&bytes).unwrap_err().0.contains("Refusing to send"), "{f}");
        }
    }

    fn feed(asm: &mut FrameAssembler, chunks: &[&str]) -> Vec<Option<Vec<u8>>> {
        chunks.iter().map(|c| asm.push(&from_hex(c).unwrap())).collect()
    }

    #[test]
    fn assembler_puts_the_real_chunks_back_together() {
        let mut asm = FrameAssembler::new();
        let out = feed(&mut asm, A_BASIC.chunks);
        assert_eq!(out[0], None);
        assert_eq!(out[1], None);
        assert_eq!(to_hex(out[2].as_ref().unwrap()), A_BASIC.chunks.concat());
        assert_eq!(to_hex(feed(&mut asm, A_CELLS.chunks)[0].as_ref().unwrap()), A_CELLS.chunks[0]);
        assert_eq!(to_hex(feed(&mut asm, A_HARDWARE.chunks)[1].as_ref().unwrap()), A_HARDWARE.chunks.concat());
    }

    #[test]
    fn assembler_skips_noise_and_survives_one_byte_at_a_time() {
        let mut asm = FrameAssembler::new();
        assert_eq!(asm.push(&[0x00, 0xff]), None);
        let bytes = from_hex(&format!("aa{}", A_CELLS.chunks[0])).unwrap();
        let mut frame = None;
        for b in bytes {
            if let Some(f) = asm.push(&[b]) {
                frame = Some(f);
            }
        }
        assert_eq!(to_hex(&frame.unwrap()), A_CELLS.chunks[0]);
    }

    #[test]
    fn assembler_forgets_a_half_frame_on_reset() {
        let mut asm = FrameAssembler::new();
        asm.push(&from_hex(A_BASIC.chunks[0]).unwrap());
        asm.reset();
        assert_eq!(to_hex(&asm.push(&from_hex(A_CELLS.chunks[0]).unwrap()).unwrap()), A_CELLS.chunks[0]);
    }

    #[test]
    fn parse_accepts_the_real_frames() {
        let f = parse_frame(&frame_of(&A_BASIC)).unwrap();
        assert_eq!(f.register, 3);
        assert_eq!(f.data.len(), 0x22);
        assert_eq!(parse_frame(&frame_of(&B_CELLS)).unwrap().register, 4);
    }

    #[test]
    fn parse_rejects_corrupt_truncated_or_error_frames() {
        let good = frame_of(&A_CELLS);
        let mut flipped = good.clone();
        flipped[5] ^= 1;
        assert!(parse_frame(&flipped).unwrap_err().0.contains("checksum"));
        assert!(parse_frame(&good[..good.len() - 2]).is_err());
        let mut bad_end = good.clone();
        *bad_end.last_mut().unwrap() = 0;
        assert!(parse_frame(&bad_end).unwrap_err().0.contains("not a JBD frame"));
        assert!(parse_frame(&make_frame(3, &[], 0x80)).unwrap_err().0.contains("error status 0x80"));
        assert!(parse_frame(&[]).is_err());
    }

    #[test]
    fn decodes_the_real_batteries() {
        let cases = [
            (&A_BASIC, &A_CELLS, 13.31, 95.41, 236, "2024-05-24", 99.0, 26.4, vec![3.329, 3.329, 3.33, 3.329]),
            (&B_BASIC, &B_CELLS, 13.36, 95.86, 239, "2024-01-27", 100.0, 26.0, vec![3.339, 3.341, 3.34, 3.343]),
        ];
        for (basic, cells_r, v, rem, cycles, date, soc, temp, cells_v) in cases {
            let info = decode_basic_info(&parse_frame(&frame_of(basic)).unwrap().data).unwrap();
            assert_eq!(info.voltage_v, v);
            assert_eq!(info.current_a, 0.0);
            assert_eq!(info.remaining_ah, rem);
            assert_eq!(info.nominal_ah, 100.0);
            assert_eq!(info.full_charge_ah, Some(96.0));
            assert_eq!(info.cycles, cycles);
            assert_eq!(info.production_date.as_deref(), Some(date));
            assert_eq!(info.soc_pct, soc);
            assert_eq!(info.temperatures_c, vec![temp]);
            assert_eq!(info.cell_count, 4);
            assert!(info.charge_fet && info.discharge_fet);
            assert_eq!((info.protection_bits, info.balance_bits), (0, 0));
            let cells = decode_cell_voltages(&parse_frame(&frame_of(cells_r)).unwrap().data).unwrap();
            assert_eq!(cells, cells_v);
            let sum: f64 = cells.iter().sum();
            assert!((sum - info.voltage_v).abs() < 0.05, "pack voltage is the sum of its cells");
        }
    }

    #[test]
    fn reads_the_hardware_name() {
        assert_eq!(decode_hardware_name(&parse_frame(&frame_of(&A_HARDWARE)).unwrap().data), "DP04S014L4S100A");
    }

    #[test]
    fn discharge_protection_and_mosfets() {
        let info = decode_basic_info(&basic_data(Basic {
            voltage: Some(12.4),
            current: Some(-18.75),
            soc: Some(41),
            protection: Some(2),
            fets: Some(1),
            ..Default::default()
        }))
        .unwrap();
        assert_eq!(info.voltage_v, 12.4);
        assert_eq!(info.current_a, -18.75);
        assert_eq!(info.soc_pct, 41.0);
        assert_eq!(info.protection_bits, 2);
        assert!(info.charge_fet);
        assert!(!info.discharge_fet);
        assert_eq!(info.full_charge_ah, None, "older firmware: no extra bytes");
    }

    #[test]
    fn several_temperature_sensors_below_zero_too() {
        let info = decode_basic_info(&basic_data(Basic { ntc: Some(vec![31.5, -4.2, 0.0]), ..Default::default() })).unwrap();
        assert_eq!(info.temperatures_c, vec![31.5, -4.2, 0.0]);
    }

    #[test]
    fn rejects_data_too_short_for_what_it_announces() {
        assert!(decode_basic_info(&[0; 10]).unwrap_err().0.contains("too short"));
        let mut lying = basic_data(Basic::default());
        lying[22] = 4;
        assert!(decode_basic_info(&lying).unwrap_err().0.contains("temperature count"));
        assert!(decode_cell_voltages(&[0; 3]).unwrap_err().0.contains("odd byte count"));
    }

    #[test]
    fn protection_flags() {
        let keys: Vec<String> = jbd_protection_flags(0x0202).into_iter().map(|f| f.1).collect();
        assert_eq!(keys, vec!["cellUndervoltage", "dischargeOvercurrent"]);
        assert!(jbd_protection_flags(0).is_empty());
        assert_eq!(jbd_protection_flags(1 << 14), vec![(14, "bit14".to_string(), "protection bit 14".to_string())]);
    }
}

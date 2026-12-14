//! Modbus RTU frames: CRC-16, read requests (FC 0x03 / 0x04) and their
//! replies. Shared by the Felicity inverter (RTU over TCP / Solarman) and the
//! Unipower battery bank (RTU through a serial-to-TCP bridge).

pub fn crc16modbus(buf: &[u8]) -> u16 {
    let mut crc: u16 = 0xffff;
    for b in buf {
        crc ^= *b as u16;
        for _ in 0..8 {
            if crc & 1 != 0 {
                crc = (crc >> 1) ^ 0xa001;
            } else {
                crc >>= 1;
            }
        }
    }
    crc
}

/// A Modbus RTU read request (FC 0x03 holding / 0x04 input) with its CRC.
pub fn build_modbus_rtu_frame(slave_id: u8, function_code: u8, start_addr: u16, quantity: u16) -> Vec<u8> {
    let mut f = vec![slave_id, function_code];
    f.extend_from_slice(&start_addr.to_be_bytes());
    f.extend_from_slice(&quantity.to_be_bytes());
    let crc = crc16modbus(&f);
    f.extend_from_slice(&crc.to_le_bytes()); // CRC is little-endian in RTU
    f
}

/// Register values of an RTU read response (FC 0x03 / 0x04).
pub fn parse_modbus_read_response(r: &[u8]) -> anyhow::Result<Vec<u16>> {
    if r.len() < 5 {
        anyhow::bail!("Modbus response too short: {} bytes", r.len());
    }
    let fc = r[1];
    if fc & 0x80 != 0 {
        anyhow::bail!("Modbus error: FC=0x{:x} error=0x{:x}", fc & 0x7f, r[2]);
    }
    let byte_count = r[2] as usize;
    let data_end = 3 + byte_count;
    if r.len() < data_end + 2 {
        anyhow::bail!("Modbus response truncated: expected {}, got {}", data_end + 2, r.len());
    }
    let expected = crc16modbus(&r[..data_end]);
    let received = u16::from_le_bytes([r[data_end], r[data_end + 1]]);
    if expected != received {
        anyhow::bail!("Modbus CRC mismatch: expected 0x{expected:x}, got 0x{received:x}");
    }
    Ok(r[3..data_end].chunks(2).map(|c| u16::from_be_bytes([c[0], *c.get(1).unwrap_or(&0)])).collect())
}

/// Finds a valid read reply (`slave`, `function_code`, `count` registers) anywhere
/// in `buf`: a noisy serial line can put junk before the frame and trailing
/// bytes after it. Every place the header `[slave, fc, 2*count]` appears is
/// tried and the CRC decides. None when no complete frame with a good CRC is there.
pub fn find_rtu_read_response(buf: &[u8], slave: u8, function_code: u8, count: u16) -> Option<Vec<u16>> {
    let n = count as usize * 2;
    if n > 255 {
        return None;
    }
    let frame_len = 3 + n + 2;
    if buf.len() < frame_len {
        return None;
    }
    (0..=buf.len() - frame_len).find_map(|i| {
        let f = &buf[i..i + frame_len];
        if f[0] != slave || f[1] != function_code || f[2] as usize != n {
            return None;
        }
        parse_modbus_read_response(f).ok()
    })
}

/// A Modbus exception reply (`[slave, fc|0x80, code, crc]`) anywhere in `buf`: its exception code.
pub fn find_rtu_exception(buf: &[u8], slave: u8, function_code: u8) -> Option<u8> {
    buf.windows(5).find_map(|f| {
        (f[0] == slave && f[1] == (function_code | 0x80) && crc16modbus(&f[..3]) == u16::from_le_bytes([f[3], f[4]])).then_some(f[2])
    })
}

/// A read reply as a slave would send it (tests and simulators).
pub fn build_rtu_read_response(slave: u8, function_code: u8, values: &[u16]) -> Vec<u8> {
    let mut b = vec![slave, function_code, (values.len() * 2) as u8];
    for v in values {
        b.extend_from_slice(&v.to_be_bytes());
    }
    let crc = crc16modbus(&b);
    b.extend_from_slice(&crc.to_le_bytes());
    b
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn finds_a_reply_behind_junk_and_ignores_trailing_bytes() {
        let good = build_rtu_read_response(1, 4, &[4992, 445, 480]);
        let mut buf = vec![0xff, 0x01, 0x04, 0x06, 0x00]; // a false header first
        buf.extend(&good);
        buf.extend([0xff, 0xff, 0xff]);
        assert_eq!(find_rtu_read_response(&buf, 1, 4, 3), Some(vec![4992, 445, 480]));
    }

    #[test]
    fn a_flipped_bit_or_dropped_byte_is_no_reply() {
        let good = build_rtu_read_response(1, 4, &[4992, 445, 480]);
        let mut flipped = good.clone();
        flipped[5] ^= 0x10;
        assert_eq!(find_rtu_read_response(&flipped, 1, 4, 3), None);
        let mut dropped = good.clone();
        dropped.remove(4);
        assert_eq!(find_rtu_read_response(&dropped, 1, 4, 3), None);
        assert_eq!(find_rtu_read_response(&good, 2, 4, 3), None, "another slave");
        assert_eq!(find_rtu_read_response(&good, 1, 4, 4), None, "another count");
    }

    #[test]
    fn finds_an_exception_reply() {
        let mut e = vec![0xff, 1, 0x84, 0x02];
        let crc = crc16modbus(&e[1..]);
        e.extend(crc.to_le_bytes());
        assert_eq!(find_rtu_exception(&e, 1, 4), Some(2));
        assert_eq!(find_rtu_exception(&build_rtu_read_response(1, 4, &[1]), 1, 4), None);
    }
}

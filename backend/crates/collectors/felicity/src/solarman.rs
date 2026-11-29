//! Solarman V5: Modbus RTU frames wrapped for Solarman (IGEN-Tech) Wi-Fi data
//! loggers on TCP port 8899.
//! Reference: https://pysolarmanv5.readthedocs.io/en/stable/solarmanv5_protocol.html

use std::time::Duration;

use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpStream;

use crate::modbus::{build_modbus_rtu_frame, parse_modbus_read_response, RegisterSource};

const V5_START: u8 = 0xa5;
const V5_END: u8 = 0x15;
const V5_CONTROL_REQUEST: u16 = 0x4510;
const V5_FRAME_TYPE_INVERTER: u8 = 0x02;

/// XOR of every byte except start, checksum and end.
fn checksum(frame: &[u8], length: usize) -> u8 {
    frame[1..length - 2].iter().fold(0u8, |a, b| a ^ b)
}

pub fn build_solarman_v5_frame(modbus_frame: &[u8], logger_serial: u32, sequence: u16) -> Vec<u8> {
    let payload_len = 15 + modbus_frame.len();
    let mut f = vec![V5_START];
    f.extend_from_slice(&(payload_len as u16).to_le_bytes());
    f.extend_from_slice(&V5_CONTROL_REQUEST.to_le_bytes());
    f.extend_from_slice(&sequence.to_le_bytes());
    f.extend_from_slice(&logger_serial.to_le_bytes());
    f.push(V5_FRAME_TYPE_INVERTER);
    f.extend_from_slice(&[0u8; 14]); // sensor type, total work time, power-on time, offset time
    f.extend_from_slice(modbus_frame);
    f.extend_from_slice(&[0, V5_END]);
    let len = f.len();
    f[len - 2] = checksum(&f, len);
    f
}

/// The inner Modbus RTU frame of a Solarman V5 response.
pub fn parse_solarman_v5_response(d: &[u8]) -> anyhow::Result<Vec<u8>> {
    if d.len() < 13 {
        anyhow::bail!("Solarman V5 frame too short: {} bytes", d.len());
    }
    if d[0] != V5_START {
        anyhow::bail!("Invalid Solarman V5 start byte: 0x{:x}", d[0]);
    }
    if d[d.len() - 1] != V5_END {
        anyhow::bail!("Invalid Solarman V5 end byte: 0x{:x}", d[d.len() - 1]);
    }
    let got = d[d.len() - 2];
    let expected = checksum(d, d.len());
    if got != expected {
        anyhow::bail!("Solarman V5 checksum mismatch: expected 0x{expected:x}, got 0x{got:x}");
    }
    // Header 11 bytes; response payload: type(1) status(1) work(4) power-on(4) offset(4) before Modbus.
    let start = 11 + 14;
    let end = d.len() - 2;
    if start >= end {
        anyhow::bail!("Solarman V5 response contains no Modbus data");
    }
    Ok(d[start..end].to_vec())
}

/// Total frame length announced by a partial response, None when not known yet.
pub fn expected_frame_length(d: &[u8]) -> Option<usize> {
    if d.len() < 3 || d[0] != V5_START {
        return None;
    }
    Some(11 + u16::from_le_bytes([d[1], d[2]]) as usize + 2)
}

pub struct SolarmanV5Client {
    stream: TcpStream,
    logger_serial: u32,
    slave_id: u8,
    sequence: u16,
    timeout: Duration,
}

impl SolarmanV5Client {
    pub async fn connect(host: &str, port: u16, logger_serial: u32, slave_id: u8) -> anyhow::Result<Self> {
        let timeout = Duration::from_secs(5);
        let stream = tokio::time::timeout(timeout, TcpStream::connect((host, port)))
            .await
            .map_err(|_| anyhow::anyhow!("Solarman V5 connection timeout to {host}:{port}"))??;
        tracing::info!(host, port, logger_serial, "Solarman V5 connected");
        Ok(SolarmanV5Client { stream, logger_serial, slave_id, sequence: 1, timeout })
    }

    async fn request(&mut self, modbus_frame: &[u8]) -> anyhow::Result<Vec<u8>> {
        let seq = self.sequence;
        self.sequence = self.sequence.wrapping_add(1);
        let frame = build_solarman_v5_frame(modbus_frame, self.logger_serial, seq);
        let timeout = self.timeout;
        tokio::time::timeout(timeout, async {
            self.stream.write_all(&frame).await?;
            let mut buf = Vec::new();
            let mut chunk = [0u8; 1024];
            loop {
                if let Some(n) = expected_frame_length(&buf) {
                    if buf.len() >= n {
                        return parse_solarman_v5_response(&buf[..n]);
                    }
                }
                let n = self.stream.read(&mut chunk).await?;
                if n == 0 {
                    anyhow::bail!("Solarman V5 logger closed the connection");
                }
                buf.extend_from_slice(&chunk[..n]);
            }
        })
        .await
        .map_err(|_| anyhow::anyhow!("Solarman V5 response timeout"))?
    }

    pub async fn read_holding_registers(&mut self, start: u16, quantity: u16) -> anyhow::Result<Vec<u16>> {
        let f = build_modbus_rtu_frame(self.slave_id, 0x03, start, quantity);
        parse_modbus_read_response(&self.request(&f).await?)
    }
}

impl RegisterSource for SolarmanV5Client {
    async fn read_input_registers(&mut self, start: u16, quantity: u16) -> anyhow::Result<Vec<u16>> {
        let f = build_modbus_rtu_frame(self.slave_id, 0x04, start, quantity);
        parse_modbus_read_response(&self.request(&f).await?)
    }
}

#[cfg(test)]
pub(crate) fn mock_v5_response(modbus: &[u8], logger_serial: u32) -> Vec<u8> {
    let payload_len = 14 + modbus.len();
    let mut f = vec![0xa5];
    f.extend_from_slice(&(payload_len as u16).to_le_bytes());
    f.extend_from_slice(&0x1510u16.to_le_bytes());
    f.extend_from_slice(&1u16.to_le_bytes());
    f.extend_from_slice(&logger_serial.to_le_bytes());
    f.push(0x02);
    f.push(0x01);
    f.extend_from_slice(&[0u8; 12]);
    f.extend_from_slice(modbus);
    let cs = f[1..].iter().fold(0u8, |a, b| a ^ b);
    f.push(cs);
    f.push(0x15);
    f
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::modbus::mock_rtu_response;

    const SERIAL: u32 = 2712345678;
    const VALUES: [u16; 14] = [2300, 500, 2200, 500, 1000, 800, 45, 120, 520, 15, 85, 35, 50, 3200];

    fn req() -> Vec<u8> {
        build_solarman_v5_frame(&build_modbus_rtu_frame(1, 0x04, 0, 14), SERIAL, 42)
    }

    #[test]
    fn start_and_end_markers() {
        let f = req();
        assert_eq!((f[0], f[f.len() - 1]), (0xa5, 0x15));
    }

    #[test]
    fn payload_length_field() {
        assert_eq!(u16::from_le_bytes([req()[1], req()[2]]), 15 + 8);
    }

    #[test]
    fn control_code() {
        let f = req();
        assert_eq!(u16::from_le_bytes([f[3], f[4]]), 0x4510);
    }

    #[test]
    fn logger_serial_le() {
        let f = req();
        assert_eq!(u32::from_le_bytes([f[7], f[8], f[9], f[10]]), SERIAL);
    }

    #[test]
    fn sequence_number() {
        let f = req();
        assert_eq!(u16::from_le_bytes([f[5], f[6]]), 42);
    }

    #[test]
    fn contains_inner_modbus_frame() {
        let f = req();
        assert_eq!(&f[26..34], build_modbus_rtu_frame(1, 0x04, 0, 14).as_slice());
    }

    #[test]
    fn frame_type_inverter() {
        assert_eq!(req()[11], 0x02);
    }

    #[test]
    fn valid_checksum() {
        let f = req();
        let expected = f[1..f.len() - 2].iter().fold(0u8, |a, b| a ^ b);
        assert_eq!(f[f.len() - 2], expected);
    }

    #[test]
    fn total_length() {
        let f = req();
        assert_eq!(f.len(), 11 + u16::from_le_bytes([f[1], f[2]]) as usize + 2);
    }

    #[test]
    fn extracts_modbus_frame() {
        let m = mock_rtu_response(1, 4, &VALUES);
        assert_eq!(parse_solarman_v5_response(&mock_v5_response(&m, SERIAL)).unwrap(), m);
    }

    #[test]
    fn invalid_start_byte() {
        let mut f = mock_v5_response(&mock_rtu_response(1, 4, &[100]), 123);
        f[0] = 0;
        assert!(parse_solarman_v5_response(&f).unwrap_err().to_string().contains("Invalid Solarman V5 start byte"));
    }

    #[test]
    fn invalid_end_byte() {
        let mut f = mock_v5_response(&mock_rtu_response(1, 4, &[100]), 123);
        let n = f.len();
        f[n - 1] = 0;
        assert!(parse_solarman_v5_response(&f).unwrap_err().to_string().contains("Invalid Solarman V5 end byte"));
    }

    #[test]
    fn checksum_mismatch() {
        let mut f = mock_v5_response(&mock_rtu_response(1, 4, &[100]), 123);
        let n = f.len();
        f[n - 2] ^= 0xff;
        assert!(parse_solarman_v5_response(&f).unwrap_err().to_string().contains("checksum mismatch"));
    }

    #[test]
    fn too_short() {
        assert!(parse_solarman_v5_response(&[0xa5, 0]).unwrap_err().to_string().contains("too short"));
    }

    #[test]
    fn expected_length() {
        assert_eq!(expected_frame_length(&[0xa5]), None);
        assert_eq!(expected_frame_length(&[0xa5, 0]), None);
        assert_eq!(expected_frame_length(&[0, 0x17, 0]), None);
        let f = build_solarman_v5_frame(&build_modbus_rtu_frame(1, 4, 0, 14), 123456, 1);
        assert_eq!(expected_frame_length(&f), Some(f.len()));
    }

    #[test]
    fn round_trip_register_read() {
        let v5 = mock_v5_response(&mock_rtu_response(1, 4, &VALUES), SERIAL);
        assert_eq!(parse_modbus_read_response(&parse_solarman_v5_response(&v5).unwrap()).unwrap(), VALUES.to_vec());
    }

    #[tokio::test]
    async fn client_reads_through_a_logger() {
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        tokio::spawn(async move {
            let (mut s, _) = l.accept().await.unwrap();
            let mut req = [0u8; 36];
            s.read_exact(&mut req).await.unwrap();
            let resp = mock_v5_response(&mock_rtu_response(1, 4, &VALUES), SERIAL);
            // Delivered in two chunks.
            s.write_all(&resp[..10]).await.unwrap();
            s.write_all(&resp[10..]).await.unwrap();
        });
        let mut c = SolarmanV5Client::connect("127.0.0.1", port, SERIAL, 1).await.unwrap();
        assert_eq!(c.read_input_registers(0, 14).await.unwrap(), VALUES.to_vec());
    }
}

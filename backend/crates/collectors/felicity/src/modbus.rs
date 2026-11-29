//! Modbus: RTU frames (CRC-16) and register-read clients over TCP, either
//! Modbus TCP (MBAP header) or RTU frames carried on a TCP socket (serial
//! bridges). The original's serial-port mode needs a local serial device;
//! RTU-over-TCP covers the networked setups.

use std::time::Duration;

use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpStream;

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

/// A Modbus TCP read request (MBAP header + PDU).
pub fn build_modbus_tcp_frame(transaction: u16, unit: u8, function_code: u8, start_addr: u16, quantity: u16) -> Vec<u8> {
    let mut f = transaction.to_be_bytes().to_vec();
    f.extend_from_slice(&[0, 0, 0, 6, unit, function_code]);
    f.extend_from_slice(&start_addr.to_be_bytes());
    f.extend_from_slice(&quantity.to_be_bytes());
    f
}

/// Register values of a Modbus TCP read response (whole ADU).
pub fn parse_modbus_tcp_response(r: &[u8], transaction: u16) -> anyhow::Result<Vec<u16>> {
    if r.len() < 9 {
        anyhow::bail!("Modbus response too short: {} bytes", r.len());
    }
    let tid = u16::from_be_bytes([r[0], r[1]]);
    if tid != transaction {
        anyhow::bail!("Modbus transaction mismatch: expected {transaction}, got {tid}");
    }
    let fc = r[7];
    if fc & 0x80 != 0 {
        anyhow::bail!("Modbus error: FC=0x{:x} error=0x{:x}", fc & 0x7f, r[8]);
    }
    let n = r[8] as usize;
    if r.len() < 9 + n {
        anyhow::bail!("Modbus response truncated: expected {}, got {}", 9 + n, r.len());
    }
    Ok(r[9..9 + n].chunks(2).map(|c| u16::from_be_bytes([c[0], *c.get(1).unwrap_or(&0)])).collect())
}

/// What the collector needs from any register source (Modbus TCP, RTU over TCP, Solarman V5).
pub trait RegisterSource: Send {
    fn read_input_registers(&mut self, start: u16, quantity: u16) -> impl std::future::Future<Output = anyhow::Result<Vec<u16>>> + Send;
}

pub enum Framing {
    Tcp,
    RtuOverTcp,
}

pub struct ModbusClient {
    stream: TcpStream,
    framing: Framing,
    unit: u8,
    transaction: u16,
    timeout: Duration,
}

impl ModbusClient {
    pub async fn connect(host: &str, port: u16, unit: u8, framing: Framing) -> anyhow::Result<ModbusClient> {
        let timeout = Duration::from_secs(5);
        let stream = tokio::time::timeout(timeout, TcpStream::connect((host, port)))
            .await
            .map_err(|_| anyhow::anyhow!("Modbus connection timeout to {host}:{port}"))??;
        tracing::info!(host, port, "Felicity Modbus connected");
        Ok(ModbusClient { stream, framing, unit, transaction: 0, timeout })
    }

    async fn read(&mut self, fc: u8, start: u16, quantity: u16) -> anyhow::Result<Vec<u16>> {
        let timeout = self.timeout;
        tokio::time::timeout(timeout, async {
            match self.framing {
                Framing::Tcp => {
                    self.transaction = self.transaction.wrapping_add(1);
                    let tid = self.transaction;
                    self.stream.write_all(&build_modbus_tcp_frame(tid, self.unit, fc, start, quantity)).await?;
                    let mut head = [0u8; 6];
                    self.stream.read_exact(&mut head).await?;
                    let len = u16::from_be_bytes([head[4], head[5]]) as usize;
                    let mut rest = vec![0u8; len];
                    self.stream.read_exact(&mut rest).await?;
                    let mut all = head.to_vec();
                    all.extend(rest);
                    parse_modbus_tcp_response(&all, tid)
                }
                Framing::RtuOverTcp => {
                    self.stream.write_all(&build_modbus_rtu_frame(self.unit, fc, start, quantity)).await?;
                    let mut head = [0u8; 3];
                    self.stream.read_exact(&mut head).await?;
                    let more = if head[1] & 0x80 != 0 { 2 } else { head[2] as usize + 2 };
                    let mut rest = vec![0u8; more];
                    self.stream.read_exact(&mut rest).await?;
                    let mut all = head.to_vec();
                    all.extend(rest);
                    parse_modbus_read_response(&all)
                }
            }
        })
        .await
        .map_err(|_| anyhow::anyhow!("Modbus response timeout"))?
    }

    pub async fn read_holding_registers(&mut self, start: u16, quantity: u16) -> anyhow::Result<Vec<u16>> {
        self.read(0x03, start, quantity).await
    }
}

impl RegisterSource for ModbusClient {
    async fn read_input_registers(&mut self, start: u16, quantity: u16) -> anyhow::Result<Vec<u16>> {
        self.read(0x04, start, quantity).await
    }
}

#[cfg(test)]
pub(crate) fn mock_rtu_response(slave: u8, fc: u8, values: &[u16]) -> Vec<u8> {
    let mut b = vec![slave, fc, (values.len() * 2) as u8];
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

    const VALUES: [u16; 14] = [2300, 500, 2200, 500, 1000, 800, 45, 120, 520, 15, 85, 35, 50, 3200];

    // crc16modbus
    #[test]
    fn crc_of_a_known_frame_matches_the_built_frame() {
        let crc = crc16modbus(&[0x01, 0x04, 0x00, 0x00, 0x00, 0x0e]);
        assert!(crc > 0);
        let f = build_modbus_rtu_frame(1, 0x04, 0, 14);
        assert_eq!(u16::from_le_bytes([f[6], f[7]]), crc);
        assert_eq!(crc, 0xce71, "reference CRC for 01 04 00 00 00 0E");
    }

    #[test]
    fn crc_differs_for_different_data() {
        assert_ne!(crc16modbus(&[1, 4, 0, 0, 0, 1]), crc16modbus(&[1, 4, 0, 0, 0, 2]));
    }

    #[test]
    fn crc_of_empty_buffer() {
        assert_eq!(crc16modbus(&[]), 0xffff);
    }

    // buildModbusRtuFrame
    #[test]
    fn builds_fc04_frame() {
        let f = build_modbus_rtu_frame(1, 0x04, 0, 14);
        assert_eq!(f.len(), 8);
        assert_eq!((f[0], f[1]), (1, 0x04));
        assert_eq!(u16::from_be_bytes([f[2], f[3]]), 0);
        assert_eq!(u16::from_be_bytes([f[4], f[5]]), 14);
        assert_eq!(u16::from_le_bytes([f[6], f[7]]), crc16modbus(&f[..6]));
    }

    #[test]
    fn builds_fc03_frame() {
        let f = build_modbus_rtu_frame(2, 0x03, 100, 5);
        assert_eq!((f[0], f[1]), (2, 0x03));
        assert_eq!(u16::from_be_bytes([f[2], f[3]]), 100);
        assert_eq!(u16::from_be_bytes([f[4], f[5]]), 5);
    }

    // parseModbusReadResponse
    #[test]
    fn parses_register_values() {
        assert_eq!(parse_modbus_read_response(&mock_rtu_response(1, 4, &VALUES)).unwrap(), VALUES.to_vec());
    }

    #[test]
    fn parses_a_single_register() {
        assert_eq!(parse_modbus_read_response(&mock_rtu_response(1, 4, &[65535])).unwrap(), vec![65535]);
    }

    #[test]
    fn modbus_error_response() {
        let mut b = vec![1, 0x84, 0x02];
        let crc = crc16modbus(&b);
        b.extend_from_slice(&crc.to_le_bytes());
        assert!(parse_modbus_read_response(&b).unwrap_err().to_string().contains("Modbus error"));
    }

    #[test]
    fn crc_mismatch() {
        let mut r = mock_rtu_response(1, 4, &[100]);
        let n = r.len();
        r[n - 1] ^= 0xff;
        assert!(parse_modbus_read_response(&r).unwrap_err().to_string().contains("CRC mismatch"));
    }

    #[test]
    fn truncated_response() {
        assert!(parse_modbus_read_response(&[1, 4]).unwrap_err().to_string().contains("too short"));
    }

    #[test]
    fn modbus_tcp_frames() {
        let f = build_modbus_tcp_frame(7, 1, 4, 0, 14);
        assert_eq!(f, vec![0, 7, 0, 0, 0, 6, 1, 4, 0, 0, 0, 14]);
        let mut resp = vec![0, 7, 0, 0, 0, 7, 1, 4, 4, 0x08, 0xfc, 0x01, 0xf4];
        assert_eq!(parse_modbus_tcp_response(&resp, 7).unwrap(), vec![2300, 500]);
        assert!(parse_modbus_tcp_response(&resp, 8).is_err());
        resp[7] = 0x84;
        assert!(parse_modbus_tcp_response(&resp, 7).unwrap_err().to_string().contains("Modbus error"));
    }

    #[tokio::test]
    async fn tcp_client_reads_from_a_server() {
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        tokio::spawn(async move {
            let (mut s, _) = l.accept().await.unwrap();
            let mut req = [0u8; 12];
            s.read_exact(&mut req).await.unwrap();
            let mut resp = vec![req[0], req[1], 0, 0, 0, 5, 1, 4, 2, 0x01, 0x02];
            resp[5] = 5;
            s.write_all(&resp).await.unwrap();
        });
        let mut c = ModbusClient::connect("127.0.0.1", port, 1, Framing::Tcp).await.unwrap();
        assert_eq!(c.read_input_registers(0, 1).await.unwrap(), vec![0x0102]);
    }

    #[tokio::test]
    async fn rtu_over_tcp_client_reads_from_a_server() {
        let l = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = l.local_addr().unwrap().port();
        tokio::spawn(async move {
            let (mut s, _) = l.accept().await.unwrap();
            let mut req = [0u8; 8];
            s.read_exact(&mut req).await.unwrap();
            s.write_all(&mock_rtu_response(1, 4, &[42, 43])).await.unwrap();
        });
        let mut c = ModbusClient::connect("127.0.0.1", port, 1, Framing::RtuOverTcp).await.unwrap();
        assert_eq!(c.read_input_registers(0, 2).await.unwrap(), vec![42, 43]);
    }
}

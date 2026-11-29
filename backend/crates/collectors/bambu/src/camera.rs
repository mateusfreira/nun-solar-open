//! One JPEG frame from the printer camera (P1/A1-style stream on TLS :6000).
//!
//! Handshake: an 80-byte auth packet (u32le 0x40, u32le 0x3000, u32le 0,
//! u32le 0, then the username `bblp` and the access code, each NUL-padded to
//! 32 bytes). The printer then streams frames: a 16-byte header whose first
//! u32le is the JPEG length, followed by the JPEG.

use std::time::Duration;

use tokio::io::{AsyncRead, AsyncReadExt, AsyncWrite, AsyncWriteExt};

pub const CAMERA_PORT: u16 = 6000;
const MAX_FRAME: usize = 8 * 1024 * 1024;

pub fn auth_packet(access_code: &str) -> [u8; 80] {
    let mut a = [0u8; 80];
    a[0..4].copy_from_slice(&0x40u32.to_le_bytes());
    a[4..8].copy_from_slice(&0x3000u32.to_le_bytes());
    let user = b"bblp";
    a[16..16 + user.len()].copy_from_slice(user);
    let code = access_code.as_bytes();
    let n = code.len().min(32);
    a[48..48 + n].copy_from_slice(&code[..n]);
    a
}

/// The first complete frame in `buf`: Ok(None) while more bytes are needed.
pub fn parse_frame(buf: &[u8]) -> anyhow::Result<Option<Vec<u8>>> {
    if buf.len() < 16 {
        return Ok(None);
    }
    let len = u32::from_le_bytes([buf[0], buf[1], buf[2], buf[3]]) as usize;
    if len == 0 || len > MAX_FRAME {
        anyhow::bail!("Unexpected camera frame size {len}");
    }
    if buf.len() < 16 + len {
        return Ok(None);
    }
    let jpeg = &buf[16..16 + len];
    let ok = len >= 4 && jpeg[0] == 0xff && jpeg[1] == 0xd8 && jpeg[len - 2] == 0xff && jpeg[len - 1] == 0xd9;
    if !ok {
        anyhow::bail!("Camera frame is not a JPEG (wrong access code?)");
    }
    Ok(Some(jpeg.to_vec()))
}

/// Authenticates on an open stream and reads one frame.
pub async fn frame_from<S: AsyncRead + AsyncWrite + Unpin>(mut stream: S, access_code: &str) -> anyhow::Result<Vec<u8>> {
    stream.write_all(&auth_packet(access_code)).await?;
    stream.flush().await?;
    let mut buf = Vec::with_capacity(64 * 1024);
    let mut chunk = vec![0u8; 32 * 1024];
    loop {
        if let Some(j) = parse_frame(&buf)? {
            return Ok(j);
        }
        let n = stream.read(&mut chunk).await?;
        if n == 0 {
            anyhow::bail!("Printer camera closed the connection (wrong access code or camera disabled?)");
        }
        buf.extend_from_slice(&chunk[..n]);
    }
}

/// One JPEG from the printer at `host` (8 s deadline, self-signed TLS).
pub async fn camera_frame(host: &str, access_code: &str) -> anyhow::Result<Vec<u8>> {
    let timeout = Duration::from_secs(8);
    let fut = async {
        let tls = nunsolar_collector_common::tls::connect(host, CAMERA_PORT, false, timeout).await?;
        frame_from(tls, access_code).await
    };
    tokio::time::timeout(timeout, fut).await.map_err(|_| anyhow::anyhow!("Printer camera timed out"))?
}

#[cfg(test)]
mod tests {
    use super::*;

    fn jpeg() -> Vec<u8> {
        vec![0xff, 0xd8, 1, 2, 3, 0xff, 0xd9]
    }

    fn framed(j: &[u8]) -> Vec<u8> {
        let mut f = (j.len() as u32).to_le_bytes().to_vec();
        f.extend_from_slice(&[0u8; 12]);
        f.extend_from_slice(j);
        f
    }

    #[test]
    fn auth_packet_layout() {
        let a = auth_packet("12345678");
        assert_eq!(&a[0..8], &[0x40, 0, 0, 0, 0, 0x30, 0, 0]);
        assert_eq!(&a[8..16], &[0u8; 8]);
        assert_eq!(&a[16..20], b"bblp");
        assert_eq!(a[20], 0);
        assert_eq!(&a[48..56], b"12345678");
        assert_eq!(a[56], 0);
    }

    #[test]
    fn frame_parsing() {
        let f = framed(&jpeg());
        assert_eq!(parse_frame(&f[..10]).unwrap(), None);
        assert_eq!(parse_frame(&f[..20]).unwrap(), None);
        assert_eq!(parse_frame(&f).unwrap(), Some(jpeg()));
        assert!(parse_frame(&framed(b"not a jpeg")).unwrap_err().to_string().contains("not a JPEG"));
        assert!(parse_frame(&[0u8; 16]).unwrap_err().to_string().contains("frame size 0"));
    }

    #[tokio::test]
    async fn reads_one_frame_after_auth() {
        let (a, mut b) = tokio::io::duplex(1024);
        let printer = tokio::spawn(async move {
            let mut auth = [0u8; 80];
            b.read_exact(&mut auth).await.unwrap();
            assert_eq!(&auth[48..52], b"code");
            let f = framed(&jpeg());
            b.write_all(&f[..9]).await.unwrap();
            b.write_all(&f[9..]).await.unwrap();
            b
        });
        assert_eq!(frame_from(a, "code").await.unwrap(), jpeg());
        printer.await.unwrap();
        let (a, b) = tokio::io::duplex(1024);
        drop(b);
        assert!(frame_from(a, "x").await.is_err());
    }
}

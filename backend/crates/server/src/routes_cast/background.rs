//! The photo shown behind the TV dashboard (a picture of the house makes the screen feel like home).
//! One file next to the database: <dataDir>/tv/background.<jpg|png|webp>. The dashboard shrinks the
//! photo before sending it, so what arrives here is already TV-sized.

use std::path::{Path, PathBuf};

pub const MAX_BACKGROUND_BYTES: usize = 4 * 1024 * 1024;
const TYPES: [(&str, &str); 3] = [("jpg", "image/jpeg"), ("png", "image/png"), ("webp", "image/webp")];

#[derive(Debug, Clone, PartialEq)]
pub struct BackgroundInfo {
    pub file: PathBuf,
    pub content_type: &'static str,
    pub size: u64,
    /// Changes whenever the photo does: the cache key for TVs and the preview.
    pub version: String,
}

/// Which image format the bytes really are — the request's Content-Type is not taken on trust.
pub fn sniff_image(buf: &[u8]) -> Option<&'static str> {
    if buf.len() >= 3 && buf[..3] == [0xff, 0xd8, 0xff] {
        return Some("jpg");
    }
    if buf.len() >= 8 && buf[..8] == [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a] {
        return Some("png");
    }
    if buf.len() >= 12 && &buf[..4] == b"RIFF" && &buf[8..12] == b"WEBP" {
        return Some("webp");
    }
    None
}

pub fn base36(mut n: u64) -> String {
    const DIGITS: &[u8] = b"0123456789abcdefghijklmnopqrstuvwxyz";
    if n == 0 {
        return "0".into();
    }
    let mut out = Vec::new();
    while n > 0 {
        out.push(DIGITS[(n % 36) as usize]);
        n /= 36;
    }
    out.reverse();
    String::from_utf8(out).unwrap()
}

pub struct TvBackground {
    dir: PathBuf,
}

impl TvBackground {
    pub fn new(data_dir: &Path) -> Self {
        TvBackground { dir: data_dir.join("tv") }
    }

    pub fn info(&self) -> Option<BackgroundInfo> {
        for (ext, content_type) in TYPES {
            let file = self.dir.join(format!("background.{ext}"));
            let Ok(st) = std::fs::metadata(&file) else { continue };
            if !st.is_file() {
                continue;
            }
            let mtime_ms = st
                .modified()
                .ok()
                .and_then(|t| t.duration_since(std::time::UNIX_EPOCH).ok())
                .map_or(0, |d| (d.as_secs_f64() * 1000.0).round() as u64);
            let version = format!("{}-{}", base36(st.len()), base36(mtime_ms));
            return Some(BackgroundInfo { file, content_type, size: st.len(), version });
        }
        None
    }

    /// Replaces the photo. Fails when the bytes are not a JPEG, PNG or WebP image.
    pub fn save(&self, buf: &[u8]) -> Result<BackgroundInfo, String> {
        let ext = sniff_image(buf).ok_or("not a JPEG, PNG or WebP image")?;
        std::fs::create_dir_all(&self.dir).map_err(|e| e.to_string())?;
        // Written beside the target and renamed, so a TV never downloads half a photo.
        let target = self.dir.join(format!("background.{ext}"));
        let tmp = self.dir.join(format!("background.{ext}.{}.tmp", std::process::id()));
        std::fs::write(&tmp, buf).map_err(|e| e.to_string())?;
        self.remove();
        std::fs::rename(&tmp, &target).map_err(|e| e.to_string())?;
        self.info().ok_or_else(|| "the photo could not be saved".into())
    }

    /// Returns false when there was no photo.
    pub fn remove(&self) -> bool {
        let mut removed = false;
        for (ext, _) in TYPES {
            if std::fs::remove_file(self.dir.join(format!("background.{ext}"))).is_ok() {
                removed = true;
            }
        }
        removed
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;

    pub fn jpeg() -> Vec<u8> {
        let mut v = vec![0xff, 0xd8, 0xff, 0xe0];
        v.extend(std::iter::repeat(7u8).take(600));
        v
    }
    pub fn png() -> Vec<u8> {
        let mut v = vec![0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a];
        v.extend(std::iter::repeat(3u8).take(900));
        v
    }
    pub fn webp() -> Vec<u8> {
        let mut v = b"RIFF".to_vec();
        v.extend_from_slice(&[1, 2, 3, 4]);
        v.extend_from_slice(b"WEBPVP8 ");
        v.extend(std::iter::repeat(0u8).take(40));
        v
    }

    #[test]
    fn recognises_images_by_their_bytes() {
        assert_eq!(sniff_image(&jpeg()), Some("jpg"));
        assert_eq!(sniff_image(&png()), Some("png"));
        assert_eq!(sniff_image(&webp()), Some("webp"));
        assert_eq!(sniff_image(b"<html><script>alert(1)</script></html>"), None);
        assert_eq!(sniff_image(&[]), None);
    }

    #[test]
    fn base36_like_javascript() {
        assert_eq!(base36(0), "0");
        assert_eq!(base36(35), "z");
        assert_eq!(base36(604), "gs");
    }
}

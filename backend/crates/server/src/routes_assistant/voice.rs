//! Voice cloning for Freira: the user's recordings and the voices trained from them.
//!   POST   /api/assistant/voice-samples/{id}?speaker=&lang=&text=   body: audio/wav (16-bit PCM mono)
//!   GET    /api/assistant/voice-samples?speaker=                    → { speaker, samples, totalSeconds }
//!   GET    /api/assistant/voice-samples/{id}/audio?speaker=         → the WAV
//!   DELETE /api/assistant/voice-samples/{id}?speaker=
//!   GET    /api/assistant/voice-samples/download.zip?speaker=       → LJSpeech dataset (wavs/ + metadata.csv)
//!   GET    /api/assistant/voice-models                              → trained Piper voices
//!   GET    /api/assistant/voice-models/{file}                       → <name>.onnx / <name>.onnx.json
//! On disk (next to the DB): <dataDir>/voice-samples/<speaker>/{wavs/<id>.wav, metadata.csv, samples.json}
//! and <dataDir>/voice-models/<name>.onnx(.json).

use std::path::{Path, PathBuf};
use std::sync::OnceLock;

use regex::Regex;
use serde_json::{json, Map, Value};

pub const MAX_WAV: usize = 8 * 1024 * 1024;

fn re(cell: &'static OnceLock<Regex>, p: &str) -> &'static Regex {
    cell.get_or_init(|| Regex::new(p).expect("regex"))
}
fn id_ok(id: &str) -> bool {
    static R: OnceLock<Regex> = OnceLock::new();
    re(&R, r"^[a-z]{2}-\d{3,4}$").is_match(id)
}
fn speaker_ok(s: &str) -> bool {
    static R: OnceLock<Regex> = OnceLock::new();
    re(&R, r"^[a-z0-9][a-z0-9_-]{0,39}$").is_match(s)
}
fn model_file_ok(f: &str) -> bool {
    static R: OnceLock<Regex> = OnceLock::new();
    re(&R, r"^[a-zA-Z0-9][\w-]{0,60}\.onnx(\.json)?$").is_match(f)
}

type Res<T> = Result<T, (u16, String)>;

fn bad(status: u16, m: &str) -> (u16, String) {
    (status, m.to_string())
}

/// Parse a PCM WAV header: 16-bit mono, 16–48 kHz → (rate, seconds).
pub fn wav_info(buf: &[u8]) -> Option<(u32, f64)> {
    if buf.len() < 44 || &buf[0..4] != b"RIFF" || &buf[8..12] != b"WAVE" {
        return None;
    }
    let u16le = |o: usize| u16::from_le_bytes([buf[o], buf[o + 1]]);
    let u32le = |o: usize| u32::from_le_bytes([buf[o], buf[o + 1], buf[o + 2], buf[o + 3]]);
    let mut o = 12usize;
    let mut fmt: Option<(u16, u16, u32, u16)> = None;
    while o + 8 <= buf.len() {
        let id = &buf[o..o + 4];
        let size = u32le(o + 4) as usize;
        if id == b"fmt " && o + 24 <= buf.len() {
            fmt = Some((u16le(o + 8), u16le(o + 10), u32le(o + 12), u16le(o + 22)));
        }
        if id == b"data" {
            let (format, channels, rate, bits) = fmt?;
            if format != 1 || channels != 1 || bits != 16 || !(16000..=48000).contains(&rate) {
                return None;
            }
            let bytes = size.min(buf.len() - o - 8);
            return Some((rate, bytes as f64 / 2.0 / rate as f64));
        }
        o += 8 + size + (size % 2);
    }
    None
}

pub fn crc32(buf: &[u8]) -> u32 {
    static T: OnceLock<[u32; 256]> = OnceLock::new();
    let t = T.get_or_init(|| {
        let mut t = [0u32; 256];
        for (n, slot) in t.iter_mut().enumerate() {
            let mut c = n as u32;
            for _ in 0..8 {
                c = if c & 1 != 0 { 0xedb8_8320 ^ (c >> 1) } else { c >> 1 };
            }
            *slot = c;
        }
        t
    });
    let mut c = 0xffff_ffffu32;
    for b in buf {
        c = t[((c ^ u32::from(*b)) & 0xff) as usize] ^ (c >> 8);
    }
    c ^ 0xffff_ffff
}

/// A stored (uncompressed) ZIP of (name, bytes) entries.
pub fn zip(entries: &[(String, Vec<u8>)]) -> Vec<u8> {
    let mut out = vec![];
    let mut central = vec![];
    for (name, data) in entries {
        let offset = out.len() as u32;
        let n = name.as_bytes();
        let crc = crc32(data);
        let len = data.len() as u32;
        out.extend_from_slice(&0x0403_4b50u32.to_le_bytes());
        out.extend_from_slice(&20u16.to_le_bytes());
        out.extend_from_slice(&0x0800u16.to_le_bytes());
        out.extend_from_slice(&0u16.to_le_bytes());
        out.extend_from_slice(&0u32.to_le_bytes());
        out.extend_from_slice(&crc.to_le_bytes());
        out.extend_from_slice(&len.to_le_bytes());
        out.extend_from_slice(&len.to_le_bytes());
        out.extend_from_slice(&(n.len() as u16).to_le_bytes());
        out.extend_from_slice(&0u16.to_le_bytes());
        out.extend_from_slice(n);
        out.extend_from_slice(data);
        let mut c = vec![0u8; 46];
        c[0..4].copy_from_slice(&0x0201_4b50u32.to_le_bytes());
        c[4..6].copy_from_slice(&20u16.to_le_bytes());
        c[6..8].copy_from_slice(&20u16.to_le_bytes());
        c[8..10].copy_from_slice(&0x0800u16.to_le_bytes());
        c[16..20].copy_from_slice(&crc.to_le_bytes());
        c[20..24].copy_from_slice(&len.to_le_bytes());
        c[24..28].copy_from_slice(&len.to_le_bytes());
        c[28..30].copy_from_slice(&(n.len() as u16).to_le_bytes());
        c[42..46].copy_from_slice(&offset.to_le_bytes());
        central.extend_from_slice(&c);
        central.extend_from_slice(n);
    }
    let dir_offset = out.len() as u32;
    let dir_len = central.len() as u32;
    out.extend_from_slice(&central);
    let mut end = vec![0u8; 22];
    end[0..4].copy_from_slice(&0x0605_4b50u32.to_le_bytes());
    end[8..10].copy_from_slice(&(entries.len() as u16).to_le_bytes());
    end[10..12].copy_from_slice(&(entries.len() as u16).to_le_bytes());
    end[12..16].copy_from_slice(&dir_len.to_le_bytes());
    end[16..20].copy_from_slice(&dir_offset.to_le_bytes());
    out.extend_from_slice(&end);
    out
}

pub struct Voices {
    pub data_dir: PathBuf,
}

impl Voices {
    fn samples_root(&self) -> PathBuf {
        self.data_dir.join("voice-samples")
    }
    fn models_root(&self) -> PathBuf {
        self.data_dir.join("voice-models")
    }
    fn speaker_dir(&self, s: &str) -> PathBuf {
        self.samples_root().join(s)
    }

    pub fn speaker_of(q: Option<&str>) -> Option<String> {
        let s = q.unwrap_or("default").to_lowercase();
        speaker_ok(&s).then_some(s)
    }

    fn read_index(&self, speaker: &str) -> Map<String, Value> {
        std::fs::read_to_string(self.speaker_dir(speaker).join("samples.json")).ok().and_then(|s| serde_json::from_str(&s).ok()).unwrap_or_default()
    }

    fn write_index(&self, speaker: &str, index: &Map<String, Value>) -> std::io::Result<()> {
        let dir = self.speaker_dir(speaker);
        let mut sorted: Vec<&Value> = index.values().collect();
        sorted.sort_by(|a, b| a["id"].as_str().cmp(&b["id"].as_str()));
        let mut buf = vec![];
        let mut ser = serde_json::Serializer::with_formatter(&mut buf, serde_json::ser::PrettyFormatter::with_indent(b" "));
        serde::Serialize::serialize(index, &mut ser).map_err(std::io::Error::other)?;
        std::fs::write(dir.join("samples.json"), buf)?;
        let csv: String = sorted
            .iter()
            .map(|s| {
                let t = s["text"].as_str().unwrap_or("");
                format!("{}|{t}|{t}\n", s["id"].as_str().unwrap_or(""))
            })
            .collect();
        std::fs::write(dir.join("metadata.csv"), csv)
    }

    pub fn list(&self, speaker: &str) -> Value {
        let mut samples: Vec<Value> = self.read_index(speaker).into_iter().map(|(_, v)| v).collect();
        samples.sort_by(|a, b| a["id"].as_str().cmp(&b["id"].as_str()));
        let total: f64 = samples.iter().filter_map(|s| s["seconds"].as_f64()).sum();
        json!({"speaker": speaker, "samples": samples, "totalSeconds": (total * 10.0).round() / 10.0})
    }

    pub fn save(&self, id: &str, speaker: Option<&str>, lang: Option<&str>, text: Option<&str>, is_wav: bool, body: &[u8]) -> Res<Value> {
        let speaker = Self::speaker_of(speaker);
        let lang = match lang {
            Some("en") => Some("en"),
            Some("pt") => Some("pt"),
            _ => None,
        };
        static PIPES: OnceLock<Regex> = OnceLock::new();
        let text = re(&PIPES, r"[|\r\n]+").replace_all(text.unwrap_or(""), " ").split_whitespace().collect::<Vec<_>>().join(" ");
        let (Some(speaker), Some(lang)) = (speaker, lang) else { return Err(bad(400, "need id (pt-001), speaker, lang (pt|en) and text")) };
        if !id_ok(id) || text.is_empty() || text.chars().count() > 400 {
            return Err(bad(400, "need id (pt-001), speaker, lang (pt|en) and text"));
        }
        if !is_wav {
            return Err(bad(415, "send the take as audio/wav"));
        }
        let (_, seconds) = wav_info(body).ok_or_else(|| bad(400, "not a 16-bit mono PCM WAV"))?;
        if !(0.5..=30.0).contains(&seconds) {
            return Err((400, format!("take is {seconds:.1} s (0.5–30 s)")));
        }
        let dir = self.speaker_dir(&speaker);
        let io = |e: std::io::Error| (500, e.to_string());
        std::fs::create_dir_all(dir.join("wavs")).map_err(io)?;
        std::fs::write(dir.join("wavs").join(format!("{id}.wav")), body).map_err(io)?;
        let mut index = self.read_index(&speaker);
        let meta = json!({
            "id": id, "lang": lang, "text": text, "seconds": (seconds * 100.0).round() / 100.0,
            "recordedAt": chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true),
        });
        index.insert(id.to_string(), meta.clone());
        self.write_index(&speaker, &index).map_err(io)?;
        tracing::info!(speaker, id, "Freira voice sample saved");
        Ok(meta)
    }

    pub fn audio(&self, id: &str, speaker: Option<&str>) -> Res<Vec<u8>> {
        let speaker = Self::speaker_of(speaker).filter(|_| id_ok(id)).ok_or_else(|| bad(400, "bad request"))?;
        std::fs::read(self.speaker_dir(&speaker).join("wavs").join(format!("{id}.wav"))).map_err(|_| bad(404, "not recorded"))
    }

    pub fn delete(&self, id: &str, speaker: Option<&str>) -> Res<Value> {
        let speaker = Self::speaker_of(speaker).filter(|_| id_ok(id)).ok_or_else(|| bad(400, "bad request"))?;
        let mut index = self.read_index(&speaker);
        if index.remove(id).is_none() {
            return Err(bad(404, "not recorded"));
        }
        let _ = std::fs::remove_file(self.speaker_dir(&speaker).join("wavs").join(format!("{id}.wav")));
        self.write_index(&speaker, &index).map_err(|e| (500, e.to_string()))?;
        Ok(json!({"ok": true}))
    }

    pub fn dataset_zip(&self, speaker: Option<&str>) -> Res<(String, Vec<u8>)> {
        let speaker = Self::speaker_of(speaker).ok_or_else(|| bad(400, "bad speaker"))?;
        let list = self.list(&speaker);
        let samples = list["samples"].as_array().cloned().unwrap_or_default();
        if samples.is_empty() {
            return Err(bad(404, "no samples yet"));
        }
        let dir = self.speaker_dir(&speaker);
        let read = |p: &Path| std::fs::read(p).map_err(|e| (500, e.to_string()));
        let mut entries = vec![(format!("{speaker}/metadata.csv"), read(&dir.join("metadata.csv"))?)];
        for s in &samples {
            let id = s["id"].as_str().unwrap_or("");
            entries.push((format!("{speaker}/wavs/{id}.wav"), read(&dir.join("wavs").join(format!("{id}.wav")))?));
        }
        Ok((format!("freira-voice-{speaker}.zip"), zip(&entries)))
    }

    pub fn models(&self) -> Value {
        let root = self.models_root();
        let mut files: Vec<String> = std::fs::read_dir(&root).map(|rd| rd.filter_map(|e| e.ok()).map(|e| e.file_name().to_string_lossy().into_owned()).collect()).unwrap_or_default();
        files.sort();
        static SUFFIX: OnceLock<Regex> = OnceLock::new();
        let models: Vec<Value> = files
            .iter()
            .filter(|x| x.ends_with(".onnx") && files.contains(&format!("{x}.json")) && model_file_ok(x))
            .map(|file| {
                let id = &file[..file.len() - ".onnx".len()];
                let cfg: Value = std::fs::read_to_string(root.join(format!("{file}.json"))).ok().and_then(|s| serde_json::from_str(&s).ok()).unwrap_or(json!({}));
                let code = cfg.pointer("/language/code").or_else(|| cfg.pointer("/espeak/voice")).and_then(Value::as_str).unwrap_or("").to_lowercase();
                let lang = if code.starts_with("en") { "en" } else { "pt" };
                let speaker = match cfg.get("dataset").and_then(Value::as_str) {
                    Some(d) => d.to_string(),
                    None => re(&SUFFIX, r"(?i)[-_](pt|en)([-_].*)?$").replace(id, "").into_owned(),
                }
                .to_lowercase();
                let bytes = std::fs::metadata(root.join(file)).map(|m| m.len()).unwrap_or(0);
                json!({"id": id, "speaker": speaker, "lang": lang, "url": format!("/api/assistant/voice-models/{file}"), "configUrl": format!("/api/assistant/voice-models/{file}.json"), "bytes": bytes})
            })
            .collect();
        json!({"models": models})
    }

    pub fn model_file(&self, file: &str) -> Res<(String, Vec<u8>)> {
        if !model_file_ok(file) {
            return Err(bad(404, "no such voice model"));
        }
        let bytes = std::fs::read(self.models_root().join(file)).map_err(|_| bad(404, "no such voice model"))?;
        Ok((if file.ends_with(".json") { "application/json" } else { "application/octet-stream" }.into(), bytes))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn wav(seconds: f64, rate: u32, channels: u16) -> Vec<u8> {
        let n = (seconds * rate as f64).round() as usize * channels as usize;
        let mut b = vec![0u8; 44 + n * 2];
        b[0..4].copy_from_slice(b"RIFF");
        b[4..8].copy_from_slice(&(36 + n as u32 * 2).to_le_bytes());
        b[8..12].copy_from_slice(b"WAVE");
        b[12..16].copy_from_slice(b"fmt ");
        b[16..20].copy_from_slice(&16u32.to_le_bytes());
        b[20..22].copy_from_slice(&1u16.to_le_bytes());
        b[22..24].copy_from_slice(&channels.to_le_bytes());
        b[24..28].copy_from_slice(&rate.to_le_bytes());
        b[28..32].copy_from_slice(&(rate * 2 * u32::from(channels)).to_le_bytes());
        b[32..34].copy_from_slice(&(2 * channels).to_le_bytes());
        b[34..36].copy_from_slice(&16u16.to_le_bytes());
        b[36..40].copy_from_slice(b"data");
        b[40..44].copy_from_slice(&(n as u32 * 2).to_le_bytes());
        for i in 0..n {
            let v = ((i as f64 / 10.0).sin() * 8000.0).round() as i16;
            b[44 + i * 2..46 + i * 2].copy_from_slice(&v.to_le_bytes());
        }
        b
    }

    struct Tmp(PathBuf);
    impl Drop for Tmp {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
    fn voices() -> (Voices, Tmp) {
        let dir = std::env::temp_dir().join(format!("nun-voice-{}", uuid::Uuid::new_v4()));
        std::fs::create_dir_all(&dir).unwrap();
        (Voices { data_dir: dir.clone() }, Tmp(dir))
    }
    fn post(v: &Voices, id: &str, body: &[u8], speaker: &str, lang: &str, text: &str) -> Res<Value> {
        v.save(id, Some(speaker), Some(lang), Some(text), true, body)
    }
    const TXT: &str = "Posso destrancar o carro?";

    #[test]
    fn stores_takes_as_ljspeech_and_lists_them() {
        let (v, _t) = voices();
        let r = post(&v, "pt-003", &wav(1.5, 22050, 1), "mateus", "pt", TXT).unwrap();
        assert_eq!((r["id"].as_str(), r["lang"].as_str(), r["seconds"].as_f64()), (Some("pt-003"), Some("pt"), Some(1.5)));
        assert!(v.data_dir.join("voice-samples/mateus/wavs/pt-003.wav").exists());
        post(&v, "en-001", &wav(2.0, 22050, 1), "mateus", "en", "Should I unlock | the car?").unwrap();
        assert_eq!(
            std::fs::read_to_string(v.data_dir.join("voice-samples/mateus/metadata.csv")).unwrap(),
            "en-001|Should I unlock the car?|Should I unlock the car?\npt-003|Posso destrancar o carro?|Posso destrancar o carro?\n"
        );
        let list = v.list("mateus");
        let ids: Vec<&str> = list["samples"].as_array().unwrap().iter().map(|s| s["id"].as_str().unwrap()).collect();
        assert_eq!(ids, ["en-001", "pt-003"]);
        assert_eq!(list["totalSeconds"].as_f64(), Some(3.5));
    }

    #[test]
    fn rerecording_replaces_and_delete_removes() {
        let (v, _t) = voices();
        post(&v, "pt-001", &wav(1.0, 22050, 1), "mateus", "pt", TXT).unwrap();
        post(&v, "pt-001", &wav(2.5, 22050, 1), "mateus", "pt", TXT).unwrap();
        let list = v.list("mateus");
        assert_eq!(list["samples"].as_array().unwrap().len(), 1);
        assert_eq!(list["samples"][0]["seconds"].as_f64(), Some(2.5));
        assert_eq!(v.audio("pt-001", Some("mateus")).unwrap().len(), wav(2.5, 22050, 1).len());
        assert!(v.delete("pt-001", Some("mateus")).is_ok());
        assert_eq!(v.list("mateus")["samples"].as_array().unwrap().len(), 0);
        assert_eq!(v.delete("pt-001", Some("mateus")).unwrap_err().0, 404);
    }

    #[test]
    fn rejects_bad_input() {
        let (v, _t) = voices();
        assert_eq!(post(&v, "pt-1", &wav(1.0, 22050, 1), "mateus", "pt", TXT).unwrap_err().0, 400);
        assert_eq!(post(&v, "pt-001", &wav(1.0, 22050, 1), "../x", "pt", TXT).unwrap_err().0, 400);
        assert_eq!(post(&v, "pt-001", &wav(1.0, 22050, 2), "mateus", "pt", TXT).unwrap_err().0, 400);
        assert_eq!(post(&v, "pt-001", &wav(0.2, 22050, 1), "mateus", "pt", TXT).unwrap_err().0, 400);
        assert_eq!(post(&v, "pt-001", b"hello", "mateus", "pt", TXT).unwrap_err().0, 400);
        assert_eq!(v.save("pt-001", Some("mateus"), Some("pt"), Some(TXT), false, &wav(1.0, 22050, 1)).unwrap_err().0, 415);
        assert_eq!(v.model_file("../../secret.onnx").unwrap_err().0, 404);
    }

    #[test]
    fn downloads_the_dataset_as_a_zip_with_valid_crcs() {
        let (v, _t) = voices();
        post(&v, "pt-001", &wav(1.0, 22050, 1), "mateus", "pt", TXT).unwrap();
        post(&v, "pt-002", &wav(1.2, 22050, 1), "mateus", "pt", TXT).unwrap();
        let (name, z) = v.dataset_zip(Some("mateus")).unwrap();
        assert_eq!(name, "freira-voice-mateus.zip");
        let u32at = |o: usize| u32::from_le_bytes([z[o], z[o + 1], z[o + 2], z[o + 3]]);
        let u16at = |o: usize| u16::from_le_bytes([z[o], z[o + 1]]) as usize;
        let mut names = vec![];
        let mut o = 0;
        while u32at(o) == 0x0403_4b50 {
            let (crc, size, nlen) = (u32at(o + 14), u32at(o + 18) as usize, u16at(o + 26));
            names.push(String::from_utf8(z[o + 30..o + 30 + nlen].to_vec()).unwrap());
            assert_eq!(crc32(&z[o + 30 + nlen..o + 30 + nlen + size]), crc);
            o += 30 + nlen + size;
        }
        assert_eq!(names, ["mateus/metadata.csv", "mateus/wavs/pt-001.wav", "mateus/wavs/pt-002.wav"]);
        assert_eq!(u32at(z.len() - 22), 0x0605_4b50);
        assert_eq!(u16at(z.len() - 12), 3);
        assert_eq!(v.dataset_zip(Some("nobody")).unwrap_err().0, 404);
    }

    #[test]
    fn crc32_matches_zlib() {
        assert_eq!(crc32(b"123456789"), 0xcbf4_3926);
    }

    #[test]
    fn lists_and_serves_trained_voice_models() {
        let (v, _t) = voices();
        let models = v.data_dir.join("voice-models");
        std::fs::create_dir_all(&models).unwrap();
        std::fs::write(models.join("mateus-pt.onnx"), [0u8; 10]).unwrap();
        std::fs::write(models.join("mateus-pt.onnx.json"), r#"{"dataset":"mateus","language":{"code":"pt_BR"}}"#).unwrap();
        std::fs::write(models.join("orphan.onnx"), [0u8; 1]).unwrap();
        assert_eq!(
            v.models(),
            json!({"models": [{"id": "mateus-pt", "speaker": "mateus", "lang": "pt", "url": "/api/assistant/voice-models/mateus-pt.onnx", "configUrl": "/api/assistant/voice-models/mateus-pt.onnx.json", "bytes": 10}]})
        );
        let (ct, cfg) = v.model_file("mateus-pt.onnx.json").unwrap();
        assert_eq!(ct, "application/json");
        assert_eq!(serde_json::from_slice::<Value>(&cfg).unwrap()["dataset"], "mateus");
    }

    #[test]
    fn parses_wav_headers() {
        assert_eq!(wav_info(&wav(2.0, 22050, 1)), Some((22050, 2.0)));
        assert_eq!(wav_info(&[0u8; 10]), None);
    }
}

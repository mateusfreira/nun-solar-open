//! A small MQTT 3.1.1 client: CONNECT, SUBSCRIBE, PUBLISH (QoS 0/1), PUBACK,
//! PINGREQ. Enough for the EcoFlow cloud broker and Bambu printers, over any
//! stream (usually TLS from [`crate::tls`]). The full `rumqttc` stack would
//! pull a second rustls version into the build; this is a few hundred lines.

use std::time::Duration;

use tokio::io::{AsyncRead, AsyncReadExt, AsyncWrite, AsyncWriteExt};
use tokio::sync::mpsc;

#[derive(Debug, Clone)]
pub struct Options {
    pub client_id: String,
    pub username: Option<String>,
    pub password: Option<String>,
    pub keep_alive_secs: u16,
    pub clean_session: bool,
}

impl Options {
    pub fn new(client_id: impl Into<String>) -> Self {
        Options { client_id: client_id.into(), username: None, password: None, keep_alive_secs: 60, clean_session: true }
    }
    pub fn credentials(mut self, user: impl Into<String>, pass: impl Into<String>) -> Self {
        self.username = Some(user.into());
        self.password = Some(pass.into());
        self
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Packet {
    ConnAck { session_present: bool, code: u8 },
    Publish { topic: String, payload: Vec<u8>, qos: u8, pkid: Option<u16> },
    PubAck(u16),
    SubAck { pkid: u16, codes: Vec<u8> },
    PingResp,
    Other(u8),
}

/// An incoming application message.
#[derive(Debug, Clone, PartialEq)]
pub struct Message {
    pub topic: String,
    pub payload: Vec<u8>,
}

fn put_str(out: &mut Vec<u8>, s: &str) {
    out.extend_from_slice(&(s.len() as u16).to_be_bytes());
    out.extend_from_slice(s.as_bytes());
}

fn put_bin(out: &mut Vec<u8>, b: &[u8]) {
    out.extend_from_slice(&(b.len() as u16).to_be_bytes());
    out.extend_from_slice(b);
}

fn frame(header: u8, body: Vec<u8>) -> Vec<u8> {
    let mut out = vec![header];
    let mut len = body.len();
    loop {
        let mut byte = (len % 128) as u8;
        len /= 128;
        if len > 0 {
            byte |= 0x80;
        }
        out.push(byte);
        if len == 0 {
            break;
        }
    }
    out.extend(body);
    out
}

pub fn encode_connect(o: &Options) -> Vec<u8> {
    let mut b = vec![];
    put_str(&mut b, "MQTT");
    b.push(4); // protocol level 3.1.1
    let mut flags = 0u8;
    if o.clean_session {
        flags |= 0x02;
    }
    if o.username.is_some() {
        flags |= 0x80;
    }
    if o.password.is_some() {
        flags |= 0x40;
    }
    b.push(flags);
    b.extend_from_slice(&o.keep_alive_secs.to_be_bytes());
    put_str(&mut b, &o.client_id);
    if let Some(u) = &o.username {
        put_str(&mut b, u);
    }
    if let Some(p) = &o.password {
        put_bin(&mut b, p.as_bytes());
    }
    frame(0x10, b)
}

pub fn encode_publish(topic: &str, payload: &[u8], qos: u8, pkid: u16) -> Vec<u8> {
    let mut b = vec![];
    put_str(&mut b, topic);
    if qos > 0 {
        b.extend_from_slice(&pkid.to_be_bytes());
    }
    b.extend_from_slice(payload);
    frame(0x30 | ((qos & 3) << 1), b)
}

pub fn encode_subscribe(pkid: u16, topics: &[(&str, u8)]) -> Vec<u8> {
    let mut b = pkid.to_be_bytes().to_vec();
    for (t, q) in topics {
        put_str(&mut b, t);
        b.push(*q);
    }
    frame(0x82, b)
}

pub fn encode_puback(pkid: u16) -> Vec<u8> {
    frame(0x40, pkid.to_be_bytes().to_vec())
}

pub fn encode_pingreq() -> Vec<u8> {
    vec![0xC0, 0]
}

pub fn encode_disconnect() -> Vec<u8> {
    vec![0xE0, 0]
}

/// Decodes one packet from the front of `buf`: the packet and the bytes it used,
/// or None when more bytes are needed.
pub fn decode(buf: &[u8]) -> anyhow::Result<Option<(Packet, usize)>> {
    if buf.len() < 2 {
        return Ok(None);
    }
    let header = buf[0];
    let mut len: usize = 0;
    let mut mult: usize = 1;
    let mut i = 1;
    loop {
        if i >= buf.len() {
            return Ok(None);
        }
        let byte = buf[i];
        len += (byte & 0x7f) as usize * mult;
        i += 1;
        if byte & 0x80 == 0 {
            break;
        }
        mult *= 128;
        if mult > 128 * 128 * 128 {
            anyhow::bail!("malformed MQTT remaining length");
        }
    }
    if buf.len() < i + len {
        return Ok(None);
    }
    let body = &buf[i..i + len];
    let total = i + len;
    let u16_at = |b: &[u8], at: usize| -> anyhow::Result<u16> {
        b.get(at..at + 2).map(|x| u16::from_be_bytes([x[0], x[1]])).ok_or_else(|| anyhow::anyhow!("short MQTT packet"))
    };
    let p = match header >> 4 {
        2 => Packet::ConnAck { session_present: body.first().map_or(false, |b| b & 1 == 1), code: *body.get(1).unwrap_or(&0xff) },
        3 => {
            let qos = (header >> 1) & 3;
            let tlen = u16_at(body, 0)? as usize;
            let topic = String::from_utf8_lossy(body.get(2..2 + tlen).ok_or_else(|| anyhow::anyhow!("short MQTT publish"))?).into_owned();
            let mut at = 2 + tlen;
            let pkid = if qos > 0 {
                let id = u16_at(body, at)?;
                at += 2;
                Some(id)
            } else {
                None
            };
            Packet::Publish { topic, payload: body[at..].to_vec(), qos, pkid }
        }
        4 => Packet::PubAck(u16_at(body, 0)?),
        9 => Packet::SubAck { pkid: u16_at(body, 0)?, codes: body[2..].to_vec() },
        13 => Packet::PingResp,
        t => Packet::Other(t),
    };
    Ok(Some((p, total)))
}

enum Out {
    Raw(Vec<u8>),
}

/// A connected client. Dropping it (or the connection failing) closes the
/// message channel returned by [`Client::connect`].
#[derive(Clone)]
pub struct Client {
    tx: mpsc::UnboundedSender<Out>,
    next_id: std::sync::Arc<std::sync::atomic::AtomicU16>,
}

impl Client {
    /// Sends CONNECT on `stream`, waits for CONNACK, then runs the connection
    /// in a background task. Incoming PUBLISHes arrive on the receiver; it
    /// closes when the connection ends.
    pub async fn connect<S>(mut stream: S, opts: &Options, timeout: Duration) -> anyhow::Result<(Client, mpsc::UnboundedReceiver<Message>)>
    where
        S: AsyncRead + AsyncWrite + Unpin + Send + 'static,
    {
        stream.write_all(&encode_connect(opts)).await?;
        stream.flush().await?;
        let mut buf: Vec<u8> = Vec::with_capacity(4096);
        let ack = tokio::time::timeout(timeout, async {
            let mut chunk = [0u8; 4096];
            loop {
                if let Some((p, used)) = decode(&buf)? {
                    buf.drain(..used);
                    return Ok::<Packet, anyhow::Error>(p);
                }
                let n = stream.read(&mut chunk).await?;
                if n == 0 {
                    anyhow::bail!("MQTT broker closed the connection before CONNACK");
                }
                buf.extend_from_slice(&chunk[..n]);
            }
        })
        .await
        .map_err(|_| anyhow::anyhow!("MQTT CONNACK timed out"))??;
        match ack {
            Packet::ConnAck { code: 0, .. } => {}
            Packet::ConnAck { code, .. } => anyhow::bail!("MQTT connection refused: {}", connack_reason(code)),
            other => anyhow::bail!("expected CONNACK, got {other:?}"),
        }

        let (out_tx, mut out_rx) = mpsc::unbounded_channel::<Out>();
        let (msg_tx, msg_rx) = mpsc::unbounded_channel::<Message>();
        let keep_alive = Duration::from_secs(opts.keep_alive_secs.max(5) as u64);
        let (mut rd, mut wr) = tokio::io::split(stream);
        tokio::spawn(async move {
            let mut ping = tokio::time::interval(keep_alive / 2);
            ping.tick().await;
            let mut chunk = vec![0u8; 16 * 1024];
            let mut last_rx = tokio::time::Instant::now();
            // Bytes that arrived with the CONNACK are handled first.
            let mut pending = !buf.is_empty();
            loop {
                if pending {
                    pending = false;
                        loop {
                            match decode(&buf) {
                                Ok(Some((p, used))) => {
                                    buf.drain(..used);
                                    if let Packet::Publish { topic, payload, qos, pkid } = p {
                                        if qos == 1 {
                                            if let Some(id) = pkid {
                                                if wr.write_all(&encode_puback(id)).await.is_err() { return; }
                                            }
                                        }
                                        if msg_tx.send(Message { topic, payload }).is_err() { return; }
                                    }
                                }
                                Ok(None) => break,
                                Err(_) => return,
                            }
                        }
                    continue;
                }
                tokio::select! {
                    n = rd.read(&mut chunk) => {
                        let n = match n { Ok(0) | Err(_) => return, Ok(n) => n };
                        last_rx = tokio::time::Instant::now();
                        buf.extend_from_slice(&chunk[..n]);
                        pending = true;
                    }
                    out = out_rx.recv() => {
                        match out {
                            Some(Out::Raw(bytes)) => {
                                if wr.write_all(&bytes).await.is_err() || wr.flush().await.is_err() { return; }
                            }
                            None => { let _ = wr.write_all(&encode_disconnect()).await; return; }
                        }
                    }
                    _ = ping.tick() => {
                        if last_rx.elapsed() > keep_alive * 2 { return; }
                        if wr.write_all(&encode_pingreq()).await.is_err() || wr.flush().await.is_err() { return; }
                    }
                }
            }
        });
        Ok((Client { tx: out_tx, next_id: std::sync::Arc::new(std::sync::atomic::AtomicU16::new(1)) }, msg_rx))
    }

    fn id(&self) -> u16 {
        loop {
            let id = self.next_id.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            if id != 0 {
                return id;
            }
        }
    }

    fn raw(&self, bytes: Vec<u8>) -> anyhow::Result<()> {
        self.tx.send(Out::Raw(bytes)).map_err(|_| anyhow::anyhow!("MQTT connection closed"))
    }

    pub fn subscribe(&self, topic: &str, qos: u8) -> anyhow::Result<()> {
        let id = self.id();
        self.raw(encode_subscribe(id, &[(topic, qos)]))
    }

    pub fn publish(&self, topic: &str, payload: &[u8], qos: u8) -> anyhow::Result<()> {
        let id = if qos > 0 { self.id() } else { 0 };
        self.raw(encode_publish(topic, payload, qos, id))
    }

    pub fn is_closed(&self) -> bool {
        self.tx.is_closed()
    }
}

pub fn connack_reason(code: u8) -> &'static str {
    match code {
        1 => "unacceptable protocol version",
        2 => "identifier rejected",
        3 => "server unavailable",
        4 => "bad user name or password",
        5 => "not authorized",
        _ => "unknown reason",
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn connect_packet_layout() {
        let o = Options::new("c1").credentials("u", "p");
        let b = encode_connect(&o);
        assert_eq!(b[0], 0x10);
        assert_eq!(&b[2..8], &[0, 4, b'M', b'Q', b'T', b'T']);
        assert_eq!(b[8], 4);
        assert_eq!(b[9], 0xC2);
        assert_eq!(&b[10..12], &[0, 60]);
        assert_eq!(b[1] as usize, b.len() - 2);
    }

    #[test]
    fn publish_round_trip_and_partial() {
        let p = encode_publish("a/b", b"hello", 1, 7);
        assert_eq!(decode(&p[..3]).unwrap(), None);
        let (pk, used) = decode(&p).unwrap().unwrap();
        assert_eq!(used, p.len());
        assert_eq!(pk, Packet::Publish { topic: "a/b".into(), payload: b"hello".to_vec(), qos: 1, pkid: Some(7) });
    }

    #[test]
    fn long_remaining_length() {
        let payload = vec![b'x'; 300];
        let p = encode_publish("t", &payload, 0, 0);
        assert_eq!(&p[1..3], &[0xaf, 0x02]); // 303 = 0x2f + 2*128
        let (pk, _) = decode(&p).unwrap().unwrap();
        assert!(matches!(pk, Packet::Publish { payload: ref x, .. } if x.len() == 300));
    }

    #[test]
    fn suback_and_connack() {
        assert_eq!(decode(&[0x20, 2, 0, 0]).unwrap().unwrap().0, Packet::ConnAck { session_present: false, code: 0 });
        assert_eq!(decode(&[0x90, 3, 0, 1, 0]).unwrap().unwrap().0, Packet::SubAck { pkid: 1, codes: vec![0] });
        assert_eq!(encode_subscribe(1, &[("x", 1)]), vec![0x82, 6, 0, 1, 0, 1, b'x', 1]);
    }

    #[tokio::test]
    async fn client_against_a_scripted_broker() {
        let (client_side, mut broker) = tokio::io::duplex(4096);
        let broker_task = tokio::spawn(async move {
            let mut b = vec![0u8; 1024];
            let n = broker.read(&mut b).await.unwrap();
            assert_eq!(b[0], 0x10);
            assert!(n > 10);
            broker.write_all(&[0x20, 2, 0, 0]).await.unwrap();
            broker.write_all(&encode_publish("dev/report", b"{\"x\":1}", 0, 0)).await.unwrap();
            let n = broker.read(&mut b).await.unwrap();
            assert_eq!(b[0], 0x82, "subscribe after connect");
            assert!(n >= 5);
            broker
        });
        let (client, mut rx) = Client::connect(client_side, &Options::new("t"), Duration::from_secs(2)).await.unwrap();
        client.subscribe("dev/report", 0).unwrap();
        let m = rx.recv().await.unwrap();
        assert_eq!(m.topic, "dev/report");
        assert_eq!(m.payload, b"{\"x\":1}");
        let broker = broker_task.await.unwrap();
        drop(broker);
        assert!(rx.recv().await.is_none(), "channel closes with the connection");
    }
}

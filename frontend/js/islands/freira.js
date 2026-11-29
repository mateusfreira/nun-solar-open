// Island for Freira (Widgets.Freira): the assistant connection, storage, and everything that
// needs the microphone or the speakers. register(on, emit): on(kind, fn) handles a message from
// Elm, emit({kind, ...}) answers it. The conversation and the voice state machine are in Elm.
//
//   freira.init               → freira.boot {conversation, store: {freira-*}, skipTier1}
//   freira.save {conversation}, freira.store.set {key, value}
//   settings.saved {settings} → freira.flag {on}      (Settings saved: the bubble follows freira_enabled)
//   freira.ws.open / .send {msg} / .abort {id}  → freira.ws.status {connected}, freira.ws.event {event},
//                                                  freira.ws.unavailable {msg} (Elm then asks over HTTP)
//   freira.voice.start {lang} / .stop → freira.voice.ready {tts, stt} | .blocked {message} | .error {message}
//   freira.vad.start / .pause / .speaking {on} → freira.vad.speechStart {t} / .speechEnd {t} / .misfire
//   freira.stt.transcribe {lang, hint} → freira.stt.result {text, lang?} | freira.stt.error {message}
//   freira.tts.enqueue {text, lang} / .stop → freira.tts.start {t, text} / freira.tts.end
//   freira.rec.start / .stop / .play / .download → freira.rec.started / .level / .uploading / .silent / .saved / .error
//
// Playwright replaces the microphone, speech recognition and speech with window.__freiraMock
// (the same contract as the original dashboard's mockEngines()).

const store = {
  get: (k) => { try { return localStorage.getItem(k); } catch { return null; } },
  set: (k, v) => { try { v == null ? localStorage.removeItem(k) : localStorage.setItem(k, v); } catch { /* private mode */ } },
};
const token = () => store.get('nunsolar-token');
const auth = () => (token() ? { Authorization: `Bearer ${token()}` } : {});

/* ── secure context (microphone needs HTTPS or localhost) ─────────────── */

const SECURE_URL = 'https://nun-server.tail734a7c.ts.net:3444';
const HOME_HOSTS = new Set(['192.168.1.128', 'nun-server', 'nun-server.lan', 'nun-server.local']);
const secureUrlFor = (host) => (host && HOME_HOSTS.has(host) ? `https://${host}:3443` : SECURE_URL);

export function micBlockedReason(lang) {
  if (typeof window === 'undefined' || window.isSecureContext !== false) return null;
  const host = location.hostname;
  const url = secureUrlFor(host) + location.pathname;
  const home = host && HOME_HOSTS.has(host);
  if (lang === 'pt') {
    return `O navegador só libera o microfone em página segura (HTTPS). Abra o NunSolar em ${url}` +
      (home ? ' e aceite o aviso de certificado (Avançado → continuar).' : '');
  }
  return `The browser only allows the microphone on a secure page (HTTPS). Open NunSolar at ${url}` +
    (home ? ' and accept the certificate warning (Advanced → proceed).' : '');
}

/* ── audio helpers ─────────────────────────────────────────────────────── */

function resample(x, from, to) {
  if (from === to) return x;
  const ratio = from / to;
  const n = Math.max(0, Math.floor(x.length / ratio));
  const out = new Float32Array(n);
  for (let i = 0; i < n; i++) {
    const p = i * ratio;
    const i0 = Math.floor(p);
    const i1 = Math.min(x.length - 1, i0 + 1);
    const t = p - i0;
    out[i] = x[i0] * (1 - t) + x[i1] * t;
  }
  return out;
}

/** Mono PCM (any rate) → 16-bit mono WAV at `rate`. */
export function encodeWav(samples, fromRate, rate) {
  const data = resample(samples, fromRate, rate);
  const n = data.length;
  const buf = new ArrayBuffer(44 + n * 2);
  const v = new DataView(buf);
  const str = (o, s) => { for (let i = 0; i < s.length; i++) v.setUint8(o + i, s.charCodeAt(i)); };
  str(0, 'RIFF'); v.setUint32(4, 36 + n * 2, true); str(8, 'WAVE');
  str(12, 'fmt '); v.setUint32(16, 16, true); v.setUint16(20, 1, true); v.setUint16(22, 1, true);
  v.setUint32(24, rate, true); v.setUint32(28, rate * 2, true); v.setUint16(32, 2, true); v.setUint16(34, 16, true);
  str(36, 'data'); v.setUint32(40, n * 2, true);
  for (let i = 0; i < n; i++) {
    const s = Math.max(-1, Math.min(1, data[i]));
    v.setInt16(44 + i * 2, s < 0 ? s * 0x8000 : s * 0x7fff, true);
  }
  return buf;
}

/** Drop leading/trailing silence, keeping ~150 ms of air on each side. */
export function trimSilence(x, rate, threshold = 0.02) {
  const win = Math.max(1, Math.round(rate * 0.02));
  const loud = (i) => {
    let m = 0;
    for (let k = i; k < Math.min(x.length, i + win); k++) m = Math.max(m, Math.abs(x[k]));
    return m > threshold;
  };
  let a = 0;
  while (a < x.length && !loud(a)) a += win;
  let b = x.length - win;
  while (b > a && !loud(b)) b -= win;
  if (a >= x.length) return x;
  const pad = Math.round(rate * 0.15);
  return x.slice(Math.max(0, a - pad), Math.min(x.length, b + win + pad));
}

function takeLevels(samples) {
  let peak = 0, sum = 0;
  for (let i = 0; i < samples.length; i++) { const a = Math.abs(samples[i]); peak = Math.max(peak, a); sum += a * a; }
  const rms = Math.sqrt(sum / Math.max(1, samples.length));
  return { peak, rmsDb: rms > 0 ? 20 * Math.log10(rms) : -120 };
}

/* ── engines ───────────────────────────────────────────────────────────── */

/** Playwright's stand-in: the page drives the "microphone" with __freiraMock.say(text, lang). */
function mockEngines(m) {
  m.spoken ??= [];
  m.spokenLangs ??= [];
  m.sttCalls ??= [];
  m.stops ??= 0;
  let timers = [];
  const queue = [];
  const play = () => {
    const item = queue[0];
    if (!item) return;
    m.spoken.push(item.text);
    m.spokenLangs.push(item.lang);
    item.cb.onStart();
    timers.push(setTimeout(() => { queue.shift(); item.cb.onEnd(); play(); }, m.ttsMs ?? 400));
  };
  return {
    tts: 'mock',
    stt: 'mock',
    vad: async (h) => {
      m.speechStart = () => h.onSpeechStart();
      m.speechEnd = (t, lang) => { const a = new Float32Array(16); a.__text = t; a.__lang = lang; h.onSpeechEnd(a); };
      m.say = (t, lang) => { m.speechStart(); setTimeout(() => m.speechEnd(t, lang), 60); };
      return { start: async () => {}, pause: async () => {}, destroy: async () => {}, setSpeaking: () => {} };
    },
    transcribe: async (a, opts) => {
      m.sttCalls.push({ lang: opts.lang, hint: opts.hint });
      const lang = opts.lang === 'pt' || opts.lang === 'en' ? opts.lang : a.__lang;
      return { text: String(a.__text ?? ''), ...(lang ? { lang } : {}) };
    },
    enqueue: (text, lang, cb) => { queue.push({ text, lang, cb }); if (queue.length === 1) play(); },
    stopTts: () => { m.stops++; timers.forEach(clearTimeout); timers = []; queue.length = 0; },
  };
}

/**
 * The open build's own engines: an energy-based voice detector on the microphone, speech
 * recognition on the server (POST /api/assistant/stt, whisper.cpp), and the browser's voice.
 */
function realEngines() {
  let speaking = false;
  const queue = [];
  const voiceFor = (lang) => {
    const voices = window.speechSynthesis ? speechSynthesis.getVoices() : [];
    const want = lang === 'pt' ? 'pt' : 'en';
    return voices.find((v) => v.lang.toLowerCase().startsWith(want)) || null;
  };
  const play = () => {
    const item = queue[0];
    if (!item) return;
    if (!window.speechSynthesis) { queue.shift(); item.cb.onStart(); setTimeout(() => { item.cb.onEnd(); play(); }, 50); return; }
    const u = new SpeechSynthesisUtterance(item.text);
    u.lang = item.lang === 'pt' ? 'pt-BR' : 'en-US';
    const v = voiceFor(item.lang);
    if (v) u.voice = v;
    u.onstart = () => item.cb.onStart();
    const end = () => { if (queue[0] === item) { queue.shift(); item.cb.onEnd(); play(); } };
    u.onend = end;
    u.onerror = end;
    speechSynthesis.speak(u);
  };
  return {
    tts: 'speech',
    stt: 'whisper.cpp (servidor)',
    vad: async (h) => {
      const stream = await navigator.mediaDevices.getUserMedia({ audio: { channelCount: 1, echoCancellation: true, noiseSuppression: true } });
      const ctx = new AudioContext();
      const src = ctx.createMediaStreamSource(stream);
      const node = ctx.createScriptProcessor(2048, 1, 1);
      let listening = false;
      let inSpeech = false;
      let loudFor = 0, quietFor = 0;
      let chunks = [];
      let pre = [];
      const frameMs = (2048 / ctx.sampleRate) * 1000;
      node.onaudioprocess = (e) => {
        if (!listening) return;
        const d = new Float32Array(e.inputBuffer.getChannelData(0));
        let sum = 0;
        for (let i = 0; i < d.length; i++) sum += d[i] * d[i];
        const rms = Math.sqrt(sum / d.length);
        const threshold = speaking ? 0.06 : 0.02;
        if (!inSpeech) {
          pre.push(d); if (pre.length > 6) pre.shift();
          loudFor = rms > threshold ? loudFor + frameMs : 0;
          if (loudFor >= 120) { inSpeech = true; quietFor = 0; chunks = [...pre]; h.onSpeechStart(); }
        } else {
          chunks.push(d);
          quietFor = rms > threshold ? 0 : quietFor + frameMs;
          if (quietFor >= 700) {
            inSpeech = false; loudFor = 0; pre = [];
            const n = chunks.reduce((a, c) => a + c.length, 0);
            if (n * 1000 / ctx.sampleRate < 400) { h.onMisfire(); return; }
            const raw = new Float32Array(n);
            let o = 0;
            for (const c of chunks) { raw.set(c, o); o += c.length; }
            h.onSpeechEnd(resample(raw, ctx.sampleRate, 16000));
          }
        }
      };
      src.connect(node);
      node.connect(ctx.destination);
      return {
        start: async () => { if (ctx.state === 'suspended') await ctx.resume(); listening = true; },
        pause: async () => { listening = false; inSpeech = false; },
        destroy: async () => { listening = false; node.disconnect(); stream.getTracks().forEach((t) => t.stop()); await ctx.close(); },
        setSpeaking: (on) => { speaking = on; },
      };
    },
    transcribe: async (audio, opts) => {
      const forced = opts.lang === 'pt' || opts.lang === 'en' ? opts.lang : '';
      const res = await fetch(`/api/assistant/stt${forced ? `?lang=${forced}` : ''}`, {
        method: 'POST', headers: { 'Content-Type': 'audio/wav', ...auth() }, body: encodeWav(audio, 16000, 16000),
      });
      const data = await res.json().catch(() => ({}));
      if (!res.ok) throw new Error(data.error || `HTTP ${res.status}`);
      return { text: String(data.text ?? ''), ...(forced || data.lang ? { lang: forced || data.lang } : {}) };
    },
    enqueue: (text, lang, cb) => { queue.push({ text, lang, cb }); if (queue.length === 1) play(); },
    stopTts: () => { queue.length = 0; if (window.speechSynthesis) speechSynthesis.cancel(); },
  };
}

// Page-wide engines: reopening voice mode reuses them.
let engines = null;
const getEngines = () => {
  const mock = window.__freiraMock;
  if (mock) return (engines ??= mockEngines(mock));
  return (engines ??= realEngines());
};

export default function register(onKind, emit) {
  // Handlers are also kept here, for freira.batch (messages that must run in order).
  const handlers = {};
  const on = (kind, fn) => { handlers[kind] = fn; onKind(kind, fn); };
  on('freira.batch', ({ msgs }) => (msgs || []).forEach((m) => { const h = m && handlers[m.kind]; if (h) h(m); }));

  /* ── storage ── */
  on('freira.init', () => {
    store.set('freira-chats', null); // the old multi-chat list is no longer kept
    let conversation = null;
    try { conversation = JSON.parse(sessionStorage.getItem('freira-conversation') || 'null'); } catch { conversation = null; }
    const entries = {};
    try {
      for (let i = 0; i < localStorage.length; i++) {
        const k = localStorage.key(i);
        if (k && k.startsWith('freira-')) entries[k] = localStorage.getItem(k);
      }
    } catch { /* storage blocked */ }
    emit({ kind: 'freira.boot', conversation, store: entries, skipTier1: store.get('nun-skip-tier1') === '1' });
  });
  on('freira.save', ({ conversation }) => {
    try {
      if (!conversation) sessionStorage.removeItem('freira-conversation');
      else sessionStorage.setItem('freira-conversation', JSON.stringify(conversation));
    } catch { /* quota: keep in memory */ }
  });
  on('freira.store.set', ({ key, value }) => store.set(key, value));

  // Settings → "Freira assistant (beta)": turning it on or off takes effect without a reload.
  on('settings.saved', ({ settings }) => emit({ kind: 'freira.flag', on: !!settings && String(settings.freira_enabled) === '1' }));

  // ⌘/Ctrl-K is Freira's, not the browser's search box.
  window.addEventListener('keydown', (e) => {
    if ((e.metaKey || e.ctrlKey) && e.key && e.key.toLowerCase() === 'k' && document.querySelector('[data-testid="freira-launcher"], [data-testid="freira-widget"]')) e.preventDefault();
  });

  /* ── assistant connection ── */
  let ws = null;
  let opening = null;
  const wsUrl = () => `${location.protocol === 'https:' ? 'wss:' : 'ws:'}//${location.host}/api/assistant/ws${token() ? `?token=${encodeURIComponent(token())}` : ''}`;
  const open = () => {
    if (ws && ws.readyState === WebSocket.OPEN) return Promise.resolve(ws);
    if (opening) return opening;
    opening = new Promise((resolve) => {
      let sock;
      try { sock = new WebSocket(wsUrl()); } catch { opening = null; resolve(null); return; }
      const timer = setTimeout(() => sock.close(), 4000);
      sock.onopen = () => { clearTimeout(timer); ws = sock; opening = null; emit({ kind: 'freira.ws.status', connected: true }); resolve(sock); };
      sock.onmessage = (m) => { try { emit({ kind: 'freira.ws.event', event: JSON.parse(m.data) }); } catch { /* ignore */ } };
      sock.onclose = () => {
        clearTimeout(timer);
        if (ws === sock) ws = null;
        emit({ kind: 'freira.ws.status', connected: false });
        if (opening) { opening = null; resolve(null); }
      };
      sock.onerror = () => sock.close();
    });
    return opening;
  };
  on('freira.ws.open', () => { void open(); });
  on('freira.ws.send', async ({ msg }) => {
    const sock = await open();
    if (sock) sock.send(JSON.stringify(msg));
    else emit({ kind: 'freira.ws.unavailable', msg });
  });
  // Tell the server to stop working on a dropped turn, so the local model is free for the next question.
  on('freira.ws.abort', ({ id }) => { if (ws && ws.readyState === WebSocket.OPEN) ws.send(JSON.stringify({ type: 'abort', id })); });

  /* ── voice mode ── */
  let vad = null;
  let lastAudio = null;
  let voiceOn = false;
  on('freira.voice.start', async ({ lang }) => {
    const blocked = micBlockedReason(lang);
    if (blocked) { emit({ kind: 'freira.voice.blocked', message: blocked }); return; }
    const e = getEngines();
    voiceOn = true;
    try {
      vad = await e.vad({
        onSpeechStart: () => { if (voiceOn) emit({ kind: 'freira.vad.speechStart', t: performance.now() }); },
        onSpeechEnd: (audio) => { if (!voiceOn) return; lastAudio = audio; emit({ kind: 'freira.vad.speechEnd', t: performance.now() }); },
        onMisfire: () => { if (voiceOn) emit({ kind: 'freira.vad.misfire' }); },
      });
    } catch (err) {
      emit({ kind: 'freira.voice.error', message: `${lang === 'pt' ? 'Microfone indisponível' : 'Microphone unavailable'}: ${err && err.message}` });
      return;
    }
    emit({ kind: 'freira.voice.ready', tts: e.tts, stt: e.stt });
  });
  on('freira.voice.stop', async () => {
    voiceOn = false;
    const v = vad;
    vad = null;
    lastAudio = null;
    if (v) await v.destroy().catch(() => {});
  });
  on('freira.vad.start', () => { vad?.start().catch((err) => emit({ kind: 'freira.voice.error', message: `Microphone: ${err.message}` })); });
  on('freira.vad.pause', () => { void vad?.pause(); });
  on('freira.vad.speaking', ({ on: speaking }) => vad?.setSpeaking(!!speaking));
  on('freira.stt.transcribe', async ({ lang, hint }) => {
    const audio = lastAudio;
    lastAudio = null;
    if (!audio) { emit({ kind: 'freira.stt.result', text: '' }); return; }
    try {
      const r = await getEngines().transcribe(audio, { lang, hint });
      emit({ kind: 'freira.stt.result', text: r.text, ...(r.lang ? { lang: r.lang } : {}) });
    } catch (err) {
      emit({ kind: 'freira.stt.error', message: err && err.message });
    }
  });
  on('freira.tts.enqueue', ({ text, lang }) => {
    getEngines().enqueue(text, lang, {
      onStart: () => emit({ kind: 'freira.tts.start', t: performance.now(), text }),
      onEnd: () => emit({ kind: 'freira.tts.end' }),
    });
  });
  on('freira.tts.stop', () => { if (engines) engines.stopTts(); });

  /* ── voice recorder (voice cloning samples, 16-bit mono 22050 Hz WAV) ── */
  let rec = null;
  let player = null;
  on('freira.rec.start', async ({ lang }) => {
    if (rec) return;
    const blocked = micBlockedReason(store.get('freira-lang') === 'en' ? 'en' : 'pt');
    if (blocked) { emit({ kind: 'freira.rec.error', message: blocked }); return; }
    try {
      const stream = await navigator.mediaDevices.getUserMedia({ audio: { channelCount: 1, echoCancellation: false, noiseSuppression: false, autoGainControl: false } });
      const ctx = new AudioContext();
      const src = ctx.createMediaStreamSource(stream);
      const node = ctx.createScriptProcessor(4096, 1, 1);
      const chunks = [];
      let lastEmit = 0;
      node.onaudioprocess = (e) => {
        const d = new Float32Array(e.inputBuffer.getChannelData(0));
        chunks.push(d);
        let m = 0;
        for (let i = 0; i < d.length; i++) m = Math.max(m, Math.abs(d[i]));
        const now = performance.now();
        if (now - lastEmit > 80) { lastEmit = now; emit({ kind: 'freira.rec.level', level: m }); }
      };
      src.connect(node);
      node.connect(ctx.destination);
      rec = { ctx, stream, node, chunks };
      emit({ kind: 'freira.rec.started' });
    } catch (err) {
      emit({ kind: 'freira.rec.error', message: `${lang === 'pt' ? 'Microfone indisponível' : 'Microphone unavailable'}: ${err && err.message}` });
    }
  });
  on('freira.rec.stop', async ({ speaker, id, lang, text }) => {
    const r = rec;
    if (!r) return;
    rec = null;
    r.node.disconnect();
    r.stream.getTracks().forEach((t) => t.stop());
    const rate = r.ctx.sampleRate;
    await r.ctx.close();
    const n = r.chunks.reduce((a, c) => a + c.length, 0);
    const raw = new Float32Array(n);
    let o = 0;
    for (const c of r.chunks) { raw.set(c, o); o += c.length; }
    const take = trimSilence(raw, rate);
    const { peak, rmsDb } = takeLevels(take);
    if (take.length / rate < 0.5) { emit({ kind: 'freira.rec.silent' }); return; }
    const warning = peak > 0.99 ? 'clipped' : rmsDb < -40 ? 'quiet' : null;
    emit({ kind: 'freira.rec.uploading', ...(warning ? { warning } : {}) });
    try {
      const q = new URLSearchParams({ speaker, lang, text });
      const res = await fetch(`/api/assistant/voice-samples/${id}?${q}`, { method: 'POST', headers: { ...auth(), 'Content-Type': 'audio/wav' }, body: encodeWav(take, rate, 22050) });
      if (!res.ok) throw new Error((await res.json().catch(() => null))?.error ?? `HTTP ${res.status}`);
      emit({ kind: 'freira.rec.saved', sample: await res.json(), advance: !warning });
    } catch (err) {
      emit({ kind: 'freira.rec.error', message: `${lang === 'pt' ? 'Falha ao enviar' : 'Upload failed'}: ${err && err.message}` });
    }
  });
  on('freira.rec.play', async ({ speaker, id }) => {
    try {
      const res = await fetch(`/api/assistant/voice-samples/${id}/audio?speaker=${encodeURIComponent(speaker)}`, { headers: auth() });
      if (!res.ok) throw new Error(`HTTP ${res.status}`);
      const url = URL.createObjectURL(await res.blob());
      player?.pause();
      player = new Audio(url);
      player.onended = () => URL.revokeObjectURL(url);
      await player.play();
    } catch (err) {
      emit({ kind: 'freira.rec.error', message: `Could not play: ${err && err.message}` });
    }
  });
  on('freira.rec.download', async ({ speaker }) => {
    const res = await fetch(`/api/assistant/voice-samples/download.zip?speaker=${encodeURIComponent(speaker)}`, { headers: auth() });
    if (!res.ok) { emit({ kind: 'freira.rec.error', message: `HTTP ${res.status}` }); return; }
    const url = URL.createObjectURL(await res.blob());
    const a = document.createElement('a');
    a.href = url;
    a.download = `freira-voice-${speaker}.zip`;
    a.click();
    setTimeout(() => URL.revokeObjectURL(url), 10_000);
  });
}

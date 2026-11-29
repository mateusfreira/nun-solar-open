// Island for the Cameras page: the live players, as custom elements Elm renders
// only while a stream should run (removing the element stops it).
//
//   <nunsolar-go2rtc src="/api/cameras/go2rtc/api/ws?src=cam-<id>" mode="mse,hls,mjpeg">
//     go2rtc's <video-rtc> player on the server's websocket proxy (MSE in
//     Chrome/Firefox/desktop Safari, HLS on iOS, MJPEG as the last resort).
//   <nunsolar-nest-stream device-id="<id>" muted="true|false">
//     WebRTC live view of a Nest camera through /api/cameras/:id/stream; reports
//     its state with a `neststate` event ({detail: {state, error}}).
import { VideoRTC } from '../vendor/go2rtc/video-rtc.js';

class Go2rtcPlayer extends HTMLElement {
  connectedCallback() {
    if (this.player) return;
    if (!customElements.get('video-rtc')) customElements.define('video-rtc', VideoRTC);
    const el = document.createElement('video-rtc');
    el.style.display = 'block';
    el.style.width = '100%';
    el.style.height = '100%';
    el.mode = this.getAttribute('mode') || 'mse,hls,mjpeg';
    el.background = false;
    this.appendChild(el);
    this.player = el;
    // `src` must be set after the element is in the DOM (the viewer connects on attach).
    el.src = this.getAttribute('src');
  }

  disconnectedCallback() {
    const el = this.player;
    this.player = null;
    if (!el) return;
    try { el.ondisconnect(); } catch { /* not connected */ }
    el.remove();
  }
}

async function api(method, path, body) {
  const res = await fetch(path, {
    method,
    headers: body ? { 'Content-Type': 'application/json' } : {},
    body: body ? JSON.stringify(body) : undefined,
  });
  const data = await res.json().catch(() => ({}));
  if (!res.ok) throw new Error(data.error || `HTTP ${res.status}`);
  return data;
}

/**
 * The SDM API wants the offer to carry audio + video + a data channel and does
 * not trickle ICE, so the full offer goes out once gathering completes. Sessions
 * live five minutes; they are extended 30 s before they expire.
 */
class NestStream extends HTMLElement {
  static get observedAttributes() { return ['muted']; }

  attributeChangedCallback(name, _old, value) {
    if (name === 'muted' && this.video) this.video.muted = value !== 'false';
  }

  report(state, error = '') {
    this.dispatchEvent(new CustomEvent('neststate', { detail: { state, error } }));
  }

  connectedCallback() {
    if (this.started) return;
    this.started = true;
    this.deviceId = this.getAttribute('device-id');
    this.video = document.createElement('video');
    this.video.autoplay = true;
    this.video.playsInline = true;
    this.video.muted = this.getAttribute('muted') !== 'false';
    Object.assign(this.video.style, { width: '100%', height: '100%', objectFit: 'contain', display: 'block' });
    this.appendChild(this.video);
    this.start();
  }

  disconnectedCallback() { this.teardown(); }

  teardown() {
    clearTimeout(this.extendTimer);
    if (this.session) {
      api('DELETE', `/api/cameras/${this.deviceId}/stream/${this.session}`).catch(() => {});
      this.session = null;
    }
    if (this.pc) { this.pc.close(); this.pc = null; }
    if (this.video) this.video.srcObject = null;
  }

  scheduleExtend(expiresAt) {
    const delay = Math.max(new Date(expiresAt).getTime() - Date.now() - 30_000, 10_000);
    this.extendTimer = setTimeout(async () => {
      if (!this.session) return;
      try {
        const res = await api('POST', `/api/cameras/${this.deviceId}/stream/extend`, { mediaSessionId: this.session });
        this.session = res.mediaSessionId; // Google returns a NEW session id on extend
        this.scheduleExtend(res.expiresAt);
      } catch {
        this.teardown();
        this.report('error', 'Stream expired — press play to reconnect');
      }
    }, delay);
  }

  async start() {
    try {
      const pc = new RTCPeerConnection();
      this.pc = pc;
      pc.addTransceiver('audio', { direction: 'recvonly' });
      pc.addTransceiver('video', { direction: 'recvonly' });
      pc.createDataChannel('dataChannel');
      pc.ontrack = (event) => {
        if (event.streams[0]) {
          this.video.srcObject = event.streams[0];
          this.report('live');
        }
      };
      pc.onconnectionstatechange = () => {
        if (pc.connectionState === 'failed' || pc.connectionState === 'disconnected') this.report('error', 'Connection lost');
      };
      const offer = await pc.createOffer();
      await pc.setLocalDescription(offer);
      await new Promise((resolve) => {
        if (pc.iceGatheringState === 'complete') return resolve();
        const check = () => {
          if (pc.iceGatheringState === 'complete') { pc.removeEventListener('icegatheringstatechange', check); resolve(); }
        };
        pc.addEventListener('icegatheringstatechange', check);
        setTimeout(resolve, 3000); // don't hang forever on gathering
      });
      if (!this.pc) return; // stopped meanwhile
      const res = await api('POST', `/api/cameras/${this.deviceId}/stream`, { offerSdp: pc.localDescription.sdp });
      await pc.setRemoteDescription({ type: 'answer', sdp: res.answerSdp });
      this.session = res.mediaSessionId;
      this.scheduleExtend(res.expiresAt);
    } catch (err) {
      this.teardown();
      this.report('error', (err && err.message) || 'Failed to start stream');
    }
  }
}

if (!customElements.get('nunsolar-go2rtc')) customElements.define('nunsolar-go2rtc', Go2rtcPlayer);
if (!customElements.get('nunsolar-nest-stream')) customElements.define('nunsolar-nest-stream', NestStream);

export default function register(_on, _emit) {}

// Island for Off-grid Start (/planner/off-grid): the 3D house, and reading
// electricity bills in the browser.
//
//   <og-house-3d panels="8" batteries="2" inverters="2" station="0" sun="0.8" grid="true" pct="64" level="4">
//
// station="1": a power station (battery + inverter in one box) stands by the
// wall instead of the wall inverters and batteries (`data-station-shown`).
//
// three.js is big, so it lives in its own bundle (assets/house3d.js), loaded
// once, the first time the element shows up. When the scene is up the element
// gets `data-ready="1"` (CSS then hides the SVG house drawn after it); without
// WebGL (old TV sticks, locked-down browsers) it gets `data-fallback="1"` and
// the SVG house stays.

const ATTRS = ['panels', 'batteries', 'inverters', 'station', 'sun', 'grid', 'pct', 'level'];

let loading = null;
function loadHouse3D() {
  if (window.OgHouse3D) return Promise.resolve(window.OgHouse3D);
  if (!loading) {
    loading = new Promise((resolve, reject) => {
      const s = document.createElement('script');
      const v = document.querySelector('meta[name="nunsolar-build"]')?.content;
      s.src = `${window.NUNSOLAR_ASSETS || '/assets/'}house3d.js${v ? `?v=${v}` : ''}`;
      s.async = true;
      s.onload = () => (window.OgHouse3D ? resolve(window.OgHouse3D) : reject(new Error('house3d did not load')));
      s.onerror = () => { loading = null; reject(new Error('house3d did not load')); };
      document.head.appendChild(s);
    });
  }
  return loading;
}

function hasWebGL2() {
  try {
    const c = document.createElement('canvas');
    const gl = c.getContext('webgl2');
    if (!gl) return false;
    gl.getExtension('WEBGL_lose_context')?.loseContext();
    return true;
  } catch {
    return false;
  }
}

const num = (v, d = 0) => {
  const n = Number(v);
  return Number.isFinite(n) ? n : d;
};

class OgHouse3D extends HTMLElement {
  static get observedAttributes() { return ATTRS; }

  state() {
    return {
      panels: Math.max(0, Math.round(num(this.getAttribute('panels')))),
      batteries: Math.max(0, Math.round(num(this.getAttribute('batteries')))),
      // -1 (no attribute): one inverter once there is a panel or a battery
      inverters: this.hasAttribute('inverters') ? Math.max(0, Math.round(num(this.getAttribute('inverters')))) : -1,
      station: this.getAttribute('station') === '1',
      sun: Math.min(1, Math.max(0, num(this.getAttribute('sun'), 0.75))),
      grid: this.getAttribute('grid') !== 'false',
      pct: Math.min(100, Math.max(0, num(this.getAttribute('pct')))),
      level: num(this.getAttribute('level'), 1),
    };
  }

  connectedCallback() {
    this.connected = true;
    if (this.scene || this.starting || this.dataset.fallback) return;
    if (!hasWebGL2()) { this.dataset.fallback = '1'; return; }
    this.starting = true;
    loadHouse3D()
      .then((lib) => {
        this.starting = false;
        if (!this.connected || this.scene) return;
        try {
          this.scene = lib.create(this);
          this.scene.update(this.state());
          this.dataset.ready = '1';
        } catch (e) {
          console.warn('og-house-3d: no 3D house', e);
          this.scene = null;
          this.replaceChildren();
          this.dataset.fallback = '1';
        }
      })
      .catch((e) => {
        this.starting = false;
        console.warn('og-house-3d:', e);
        this.dataset.fallback = '1';
      });
  }

  attributeChangedCallback() {
    if (this.scene) this.scene.update(this.state());
  }

  disconnectedCallback() {
    this.connected = false;
    const s = this.scene;
    this.scene = null;
    if (s) {
      try { s.dispose(); } catch { /* already gone */ }
      delete this.dataset.ready;
    }
  }
}

if (!customElements.get('og-house-3d')) customElements.define('og-house-3d', OgHouse3D);

// ── Bills, read in the browser (no AI model needed) ───────────────────────
//   offgrid.readBill {id, name, mime, url (data: URL)}
//     → offgrid.billProgress {id, stage, pct} … → offgrid.billResult {id, result | error}
// The reader (pdf.js + Tesseract.js) is assets/billreader.js, loaded on the first upload.

let readerLoading = null;
function loadBillReader() {
  if (window.OgBillReader) return Promise.resolve(window.OgBillReader);
  if (!readerLoading) {
    readerLoading = new Promise((resolve, reject) => {
      const s = document.createElement('script');
      const v = document.querySelector('meta[name="nunsolar-build"]')?.content;
      s.src = `${window.NUNSOLAR_ASSETS || '/assets/'}billreader.js${v ? `?v=${v}` : ''}`;
      s.async = true;
      s.onload = () => (window.OgBillReader ? resolve(window.OgBillReader) : reject(new Error('billreader did not load')));
      s.onerror = () => { readerLoading = null; reject(new Error('billreader did not load')); };
      document.head.appendChild(s);
    });
  }
  return readerLoading;
}

export default function register(on, emit) {
  // A new level: when its top (the Back / Next bar above the card) is above
  // the screen, because Next was clicked at the bottom of a long level, glide
  // back up to it. Runs after Elm has drawn the new card.
  on('offgrid.levelChanged', () => {
    requestAnimationFrame(() => {
      const top = document.querySelector('[data-testid="og-nav-top"]');
      if (!top) return;
      const y = top.getBoundingClientRect().top;
      if (y >= 0) return;
      const reduce = window.matchMedia('(prefers-reduced-motion: reduce)').matches;
      window.scrollTo({ top: Math.max(0, window.scrollY + y - 12), behavior: reduce ? 'auto' : 'smooth' });
    });
  });
  // The shopping list: copy it (Elm shows "Copied"), or print just the list.
  on('offgrid.copy', async ({ text }) => {
    try {
      await navigator.clipboard.writeText(text);
    } catch (_) {
      const t = document.createElement('textarea');
      t.value = text;
      document.body.appendChild(t);
      t.select();
      try { document.execCommand('copy'); } catch (_) { /* nothing more to try */ }
      t.remove();
    }
  });
  on('offgrid.print', () => {
    document.body.classList.add('og-printing');
    const done = () => { document.body.classList.remove('og-printing'); window.removeEventListener('afterprint', done); };
    window.addEventListener('afterprint', done);
    window.print();
  });
  on('offgrid.readBill', async ({ id, name, mime, url }) => {
    const progress = (p) => emit({ kind: 'offgrid.billProgress', id, stage: p.stage, pct: p.pct || 0 });
    try {
      progress({ stage: 'start', pct: 0 });
      const blob = await (await fetch(url)).blob();
      const file = mime && blob.type !== mime ? new Blob([blob], { type: mime }) : blob;
      const reader = await loadBillReader();
      const t0 = performance.now();
      const result = await reader.read(file, { name, onProgress: progress });
      console.info(`og bill: read ${name} in ${Math.round(performance.now() - t0)} ms (${result.source}, ${result.months.length} months)`);
      emit({ kind: 'offgrid.billResult', id, result });
    } catch (e) {
      console.warn('og bill: could not read in the browser', e);
      emit({ kind: 'offgrid.billResult', id, error: String((e && e.message) || e) });
    }
  });
}

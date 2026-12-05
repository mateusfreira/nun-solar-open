// The only JavaScript the app needs: starts Elm and connects its ports to the
// browser (theme, title, storage) and to NunDB for live updates.
import NunDb from 'nun-db';
import en from '../locales/en.json';
import ptBR from '../locales/pt-BR.json';
import islands from './islands/index.js';

const store = {
  get: (k) => { try { return localStorage.getItem(k); } catch { return null; } },
  set: (k, v) => { try { v == null ? localStorage.removeItem(k) : localStorage.setItem(k, v); } catch { /* private mode */ } },
};

// When the demo ends on the server, any /api answer says so: go back to the real home.
let leavingDemo = false;
const origOpen = XMLHttpRequest.prototype.open;
XMLHttpRequest.prototype.open = function (...args) {
  this.addEventListener('load', () => {
    if (leavingDemo || this.status < 400) return;
    try {
      const body = JSON.parse(this.responseText);
      if (body && body.code === 'demo_ended') { leavingDemo = true; window.location.assign('/'); }
    } catch { /* not JSON */ }
  });
  return origOpen.apply(this, args);
};

const params = new URLSearchParams(location.search);
const kiosk = params.get('kiosk') === '1';
if (kiosk) document.documentElement.classList.add('kiosk');
// A page sent to a TV carries its language in the address.
if (kiosk && params.get('lang')) store.set('nunsolar-locale', ['pt', 'pt-BR'].includes(params.get('lang')) ? 'pt-BR' : 'en');

const storedEntries = {};
for (let i = 0; i < (globalThis.localStorage?.length ?? 0); i++) {
  const k = localStorage.key(i);
  if (k && k.startsWith('nunsolar-')) storedEntries[k] = localStorage.getItem(k);
}

const programs = { tv: 'TvMain', offgrid: 'OffGridMain' };
const program = window.Elm[programs[window.NUNSOLAR_PAGE] || 'Main'];
const app = program.init({
  node: document.getElementById('root'),
  flags: {
    page: window.NUNSOLAR_PAGE || 'app',
    kiosk,
    now: Date.now(),
    width: window.innerWidth,
    height: window.innerHeight,
    storage: storedEntries,
    href: location.href,
    navigatorLang: navigator.language || '',
    locales: { en, 'pt-BR': ptBR },
  },
});

const ports = app.ports || {};
const sub = (name, fn) => ports[name] && ports[name].subscribe(fn);
const send = (name, value) => ports[name] && ports[name].send(value);

// ── Theme ────────────────────────────────────────────────────────────────
let themeMq = null;
const applyTheme = (theme) => {
  if (themeMq) { themeMq.onchange = null; themeMq = null; }
  if (theme === 'auto') {
    themeMq = window.matchMedia('(prefers-color-scheme: dark)');
    const apply = () => document.documentElement.setAttribute('data-theme', themeMq.matches ? 'dark' : 'light');
    apply();
    themeMq.onchange = apply;
  } else {
    document.documentElement.setAttribute('data-theme', theme);
  }
  store.set('nunsolar-theme', theme);
};
sub('setTheme', applyTheme);
applyTheme(store.get('nunsolar-theme') || 'dark');

sub('setTitle', (t) => { document.title = t; });
sub('setLang', (l) => { document.documentElement.lang = l; });
sub('storageSet', ([k, v]) => store.set(k, v));
sub('confirmDialog', ([id, text]) => send('confirmAnswer', [id, window.confirm(text)]));
sub('scrollToTop', () => window.scrollTo(0, 0));
window.addEventListener('resize', () => send('viewport', [window.innerWidth, window.innerHeight]));

// ── Live updates (NunDB) ─────────────────────────────────────────────────
let db = null;
let dbKey = '';
const watched = new Set();
let lastStatus = null;

const report = (connected) => {
  if (connected !== lastStatus) { lastStatus = connected; send('liveStatus', connected); }
};

const watch = (key) => {
  if (!db || watched.has(key)) return;
  watched.add(key);
  db.watch(key, (e) => {
    if (e && e.value !== undefined && e.value !== null) send('liveMessage', { key, value: e.value });
  }, true).catch(() => watched.delete(key));
};

sub('liveConnect', (cfg) => {
  const key = JSON.stringify(cfg);
  if (key === dbKey && db) return;
  if (db) { try { db.goOffline(); } catch { /* already closed */ } }
  watched.clear();
  dbKey = key;
  lastStatus = null;
  try {
    db = new NunDb({ url: cfg.url, db: cfg.db, user: cfg.user, token: cfg.pwd });
  } catch (err) {
    console.warn('NunDB connection failed', err);
    report(false);
    return;
  }
  (cfg.keys || []).forEach(watch);
});
sub('liveWatch', (keys) => keys.forEach(watch));
setInterval(() => report(!!(db && db._connected)), 1000);

// Page islands: each registers handlers for its own `kind`s.
const handlers = {};
const on = (kind, fn) => { handlers[kind] = fn; };
const emit = (value) => send('fromJs', value);
islands.forEach((register) => register(on, emit));
sub('js', (msg) => {
  const h = msg && handlers[msg.kind];
  if (h) { try { h(msg); } catch (err) { console.error('island', msg.kind, err); } }
  else console.warn('no island handler for', msg && msg.kind);
});

window.NunSolarApp = app;

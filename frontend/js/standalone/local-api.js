// The public Off-grid Start page has no NunSolar server. These are the few
// /api/planner/* answers the page needs, made in the browser with the same JSON
// as backend/crates/server/src/routes_offgrid.rs:
//   GET  /api/settings              → {}            (no electricity price, R$)
//   GET  /api/planner/offgrid       → {plan}        (localStorage)
//   PUT  /api/planner/offgrid       → {ok}          (localStorage)
//   GET  /api/planner/geocode       → Open-Meteo geocoding, straight from the browser
//   GET  /api/planner/climate       → Open-Meteo archive (cached per month in localStorage)
//   POST /api/planner/bills/read    → 503: the browser already tried (pdf.js + OCR); type the months
// Elm's Http uses XMLHttpRequest, so /api/* requests are answered by a small
// stand-in; every other request goes to the network as usual.

import { planSaved } from './analytics.js';

const PLAN_KEY = 'nunsolar-offgrid-plan';
const CLIMATE_KEY = 'nunsolar-offgrid-climate:';
const MAX_MONTHS = 36;
const ARCHIVE_LAG_DAYS = 6;

const store = {
  get: (k) => { try { return localStorage.getItem(k); } catch { return null; } },
  set: (k, v) => { try { localStorage.setItem(k, v); } catch { /* full or private mode */ } },
};

class HttpError extends Error {
  constructor(status, message) { super(message); this.status = status; }
}

const round = (v, d) => Math.round(v * 10 ** d) / 10 ** d;

async function getJson(url) {
  let res;
  try { res = await fetch(url); } catch (e) { throw new Error(String(e.message || e)); }
  if (!res.ok) throw new Error(`HTTP ${res.status}`);
  return res.json();
}

// ── Geocode ──────────────────────────────────────────────────────────────
export function geocodeResults(data) {
  return ((data && data.results) || [])
    .filter((r) => typeof r.name === 'string' && typeof r.latitude === 'number' && typeof r.longitude === 'number')
    .map((r) => ({ name: r.name, admin: r.admin1 || '', country: r.country || '', lat: r.latitude, lon: r.longitude }));
}

async function geocode(q) {
  const name = (q.get('q') || '').trim();
  if ([...name].length < 2) throw new HttpError(400, 'Type at least 2 letters of the city');
  const lang = (q.get('lang') || '').toLowerCase().startsWith('pt') ? 'pt' : 'en';
  const url = 'https://geocoding-api.open-meteo.com/v1/search?' + new URLSearchParams({ name, count: '6', language: lang, format: 'json' });
  try {
    return geocodeResults(await getJson(url));
  } catch (e) {
    throw new HttpError(502, `City search is not available right now (${e.message})`);
  }
}

// ── Climate ──────────────────────────────────────────────────────────────
const pad = (n) => String(n).padStart(2, '0');
const monthKey = (y, m) => `${y}-${pad(m)}`; // m: 1..12
const parseMonth = (s) => {
  const m = /^(\d{4})-(\d{2})$/.exec((s || '').trim());
  return m && +m[2] >= 1 && +m[2] <= 12 ? { y: +m[1], m: +m[2] } : null;
};
const nextMonth = ({ y, m }) => (m === 12 ? { y: y + 1, m: 1 } : { y, m: m + 1 });
const monthEnd = ({ y, m }) => new Date(Date.UTC(y, m, 0)); // day 0 of next month
const isoDay = (d) => d.toISOString().slice(0, 10);

export function monthsBetween(from, to) {
  const out = [];
  let c = from;
  while ((c.y < to.y || (c.y === to.y && c.m <= to.m)) && out.length <= MAX_MONTHS) {
    out.push(c);
    c = nextMonth(c);
  }
  return out;
}

/** Archive daily answer → one object per day, radiation in kWh/m² (MJ/m² ÷ 3.6). */
export function archiveDays(data) {
  const daily = (data && data.daily) || {};
  const col = (k) => daily[k] || [];
  const [dates, sun, shine, cloud, rain, temp] = ['time', 'shortwave_radiation_sum', 'sunshine_duration', 'cloud_cover_mean', 'precipitation_sum', 'temperature_2m_mean'].map(col);
  const num = (v) => (typeof v === 'number' ? v : null);
  const out = [];
  dates.forEach((date, i) => {
    const mj = num(sun[i]);
    if (typeof date !== 'string' || mj === null) return;
    const s = num(shine[i]);
    out.push({
      date,
      sunKwhM2: round(mj / 3.6, 2),
      sunshineHours: s === null ? null : round(s / 3600, 1),
      cloudCover: num(cloud[i]),
      rainMm: num(rain[i]),
      tempC: num(temp[i]),
    });
  });
  return out;
}

/** Monthly averages, cloudy days (below 60 % of the period's average sun) and the longest run of them. */
export function summarize(days) {
  const suns = days.map((d) => d.sunKwhM2).filter((v) => typeof v === 'number');
  const avg = suns.length ? suns.reduce((a, b) => a + b, 0) / suns.length : 0;
  const cloudy = (d) => typeof d.sunKwhM2 === 'number' && d.sunKwhM2 < avg * 0.6;
  const byMonth = new Map();
  for (const d of days) {
    const k = d.date.slice(0, 7);
    if (!byMonth.has(k)) byMonth.set(k, []);
    byMonth.get(k).push(d);
  }
  const mean = (ds, k) => {
    const xs = ds.map((d) => d[k]).filter((v) => typeof v === 'number');
    return xs.length ? round(xs.reduce((a, b) => a + b, 0) / xs.length, 1) : null;
  };
  const months = [...byMonth.keys()].sort().map((m) => {
    const ds = byMonth.get(m);
    return {
      month: m,
      days: ds.length,
      avgSunKwhM2: mean(ds, 'sunKwhM2'),
      sunshineHours: mean(ds, 'sunshineHours'),
      cloudCover: mean(ds, 'cloudCover'),
      tempC: mean(ds, 'tempC'),
      rainMm: round(ds.map((d) => d.rainMm).filter((v) => typeof v === 'number').reduce((a, b) => a + b, 0), 1),
      cloudyDays: ds.filter(cloudy).length,
    };
  });
  let best = 0, run = 0, bestEnd = 0;
  days.forEach((d, i) => {
    if (cloudy(d)) {
      run += 1;
      if (run > best) { best = run; bestEnd = i; }
    } else run = 0;
  });
  const streak = best === 0 ? null : { days: best, from: days[bestEnd + 1 - best].date, to: days[bestEnd].date };
  return { avgSunKwhM2: round(avg, 2), months, worstCloudyStreak: streak };
}

async function climate(q, today = new Date()) {
  const lat = parseFloat(q.get('lat'));
  const lon = parseFloat(q.get('lon'));
  if (!Number.isFinite(lat) || !Number.isFinite(lon)) throw new HttpError(400, 'lat and lon are required');
  if (lat < -90 || lat > 90 || lon < -180 || lon > 180) throw new HttpError(400, 'lat or lon out of range');
  const from = parseMonth(q.get('from'));
  const to = parseMonth(q.get('to'));
  if (!from || !to) throw new HttpError(400, 'from and to must be months like 2025-01');
  if (from.y > to.y || (from.y === to.y && from.m > to.m)) throw new HttpError(400, 'from must not be after to');
  const months = monthsBetween(from, to);
  if (months.length > MAX_MONTHS) throw new HttpError(400, `At most ${MAX_MONTHS} months`);

  const lastAvailable = new Date(Date.UTC(today.getUTCFullYear(), today.getUTCMonth(), today.getUTCDate() - ARCHIVE_LAG_DAYS));
  const kind = `${CLIMATE_KEY}${lat.toFixed(2)},${lon.toFixed(2)}:`;
  const have = new Map();
  const missing = [];
  const unavailable = [];
  for (const m of months) {
    const key = monthKey(m.y, m.m);
    if (Date.UTC(m.y, m.m - 1, 1) > lastAvailable.getTime()) { unavailable.push(key); continue; }
    const cached = store.get(kind + key);
    if (cached) {
      try { have.set(key, JSON.parse(cached)); continue; } catch { /* re-fetch */ }
    }
    missing.push(m);
  }
  if (missing.length) {
    const first = missing[0];
    const last = missing[missing.length - 1];
    const end = new Date(Math.min(monthEnd(last).getTime(), lastAvailable.getTime()));
    const url = `https://archive-api.open-meteo.com/v1/archive?latitude=${lat.toFixed(4)}&longitude=${lon.toFixed(4)}`
      + `&start_date=${monthKey(first.y, first.m)}-01&end_date=${isoDay(end)}`
      + '&daily=shortwave_radiation_sum%2Csunshine_duration%2Ccloud_cover_mean%2Cprecipitation_sum%2Ctemperature_2m_mean&timezone=auto';
    let data;
    try { data = await getJson(url); } catch (e) {
      throw new HttpError(502, `The weather history is not available right now (${e.message})`);
    }
    const fetched = new Map();
    for (const d of archiveDays(data)) {
      const k = d.date.slice(0, 7);
      if (!fetched.has(k)) fetched.set(k, []);
      fetched.get(k).push(d);
    }
    for (const m of missing) {
      const key = monthKey(m.y, m.m);
      const days = fetched.get(key);
      if (!days) continue;
      // past weather does not change: keep full months for the next visit
      if (monthEnd(m).getTime() <= lastAvailable.getTime()) store.set(kind + key, JSON.stringify(days));
      have.set(key, days);
    }
  }
  const days = [...have.keys()].sort().flatMap((k) => have.get(k));
  return { ...summarize(days), lat, lon, days, unavailableMonths: unavailable };
}

// ── Plan ─────────────────────────────────────────────────────────────────
function getPlan() {
  try { return { plan: JSON.parse(store.get(PLAN_KEY) || '{}') || {} }; } catch { return { plan: {} }; }
}

function putPlan(body) {
  let v;
  try { v = JSON.parse(body || ''); } catch { throw new HttpError(400, 'The plan must be JSON'); }
  const plan = v && v.plan !== undefined ? v.plan : v;
  if (!plan || typeof plan !== 'object' || Array.isArray(plan)) throw new HttpError(400, 'The plan must be an object');
  store.set(PLAN_KEY, JSON.stringify(plan));
  planSaved(plan);
  return { ok: true };
}

// ── Routing ──────────────────────────────────────────────────────────────
export async function handle(method, href, body) {
  const url = new URL(href, location.href);
  const q = url.searchParams;
  const route = `${method.toUpperCase()} ${url.pathname}`;
  switch (route) {
    case 'GET /api/settings': return {};
    case 'GET /api/planner/offgrid': return getPlan();
    case 'PUT /api/planner/offgrid': return putPlan(body);
    case 'GET /api/planner/geocode': return geocode(q);
    case 'GET /api/planner/climate': return climate(q);
    case 'POST /api/planner/bills/read':
      throw new HttpError(503, 'Could not find the monthly history in this bill. Type the months below.');
    default: throw new HttpError(404, 'Not found');
  }
}

const isLocal = (href) => {
  try {
    const u = new URL(href, location.href);
    return u.origin === location.origin && u.pathname.startsWith('/api/');
  } catch { return false; }
};

/**
 * Answer same-origin /api/* XMLHttpRequests in the browser. Only what Elm's
 * Http uses is implemented: open, setRequestHeader, send, abort, the load /
 * error / timeout events, status, statusText, response(Text), responseURL and
 * getAllResponseHeaders.
 */
export function install() {
  const Real = window.XMLHttpRequest;
  function LocalXHR() {
    const real = new Real();
    let local = null; // { method, url } when this request is answered here
    const target = new EventTarget();
    const self = this;
    const state = { status: 0, statusText: '', response: '', aborted: false };
    const fire = (type) => {
      const ev = new Event(type);
      const h = self['on' + type];
      if (typeof h === 'function') h.call(self, ev);
      target.dispatchEvent(ev);
    };
    this.upload = real.upload;
    this.timeout = 0;
    this.withCredentials = false;
    this.responseType = '';
    this.open = (method, url, ...rest) => {
      if (isLocal(url)) { local = { method, url: new URL(url, location.href).href }; return; }
      local = null;
      real.open(method, url, ...rest);
    };
    this.setRequestHeader = (k, v) => { if (!local) real.setRequestHeader(k, v); };
    this.addEventListener = (type, fn, opts) => { target.addEventListener(type, fn, opts); real.addEventListener(type, (e) => { if (!local) fn.call(self, e); }, opts); };
    this.removeEventListener = (type, fn, opts) => target.removeEventListener(type, fn, opts);
    this.abort = () => { if (local) { state.aborted = true; fire('abort'); } else real.abort(); };
    this.getAllResponseHeaders = () => (local ? 'content-type: application/json\r\n' : real.getAllResponseHeaders());
    this.getResponseHeader = (k) => (local ? (k.toLowerCase() === 'content-type' ? 'application/json' : null) : real.getResponseHeader(k));
    this.send = (body) => {
      if (!local) {
        real.timeout = self.timeout;
        real.withCredentials = self.withCredentials;
        real.responseType = self.responseType;
        real.send(body);
        return;
      }
      const reqBody = typeof body === 'string' ? body : null;
      Promise.resolve()
        .then(() => handle(local.method, local.url, reqBody))
        .then((json) => { state.status = 200; state.statusText = 'OK'; state.response = JSON.stringify(json); })
        .catch((e) => {
          state.status = e instanceof HttpError ? e.status : 500;
          state.statusText = 'Error';
          state.response = JSON.stringify({ error: e.message || String(e) });
        })
        .then(() => { if (!state.aborted) { fire('load'); fire('loadend'); } });
    };
    for (const p of ['status', 'statusText', 'response', 'responseText', 'responseURL', 'readyState']) {
      Object.defineProperty(this, p, {
        get: () => {
          if (!local) return real[p];
          if (p === 'responseText' || p === 'response') return state.response;
          if (p === 'responseURL') return local.url;
          if (p === 'readyState') return state.status ? 4 : 1;
          return state[p];
        },
      });
    }
  }
  window.XMLHttpRequest = LocalXHR;
}

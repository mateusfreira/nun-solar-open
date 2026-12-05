// Privacy-friendly visit counter for the public Off-grid Start page, the same one
// the NunSolar site uses (NunDB, https://blog.freira.dev/nun-db-js/examples/analitcs-real-time/).
//
// No cookies, no third-party trackers: a random id in localStorage tells return
// visits apart, and the page only bumps counters. The config comes from
// window.NUNSOLAR_ANALYTICS (written by build.mjs; leave it out and nothing is sent).
// Its NunDB user may ONLY increment keys starting with visits, user_, date_,
// page_, lang_ and tz_: it cannot read, set, remove or watch anything.
//
// Counted per visit: visits, date_<day>, page_<path>, lang_, tz_, user_<id>, plus
//   page_offgrid-day-<day>       planner visits that day
//   page_offgrid-host-<host>     where the page is served from (forks show up apart)
//   page_offgrid-step-<n>        once per visitor, the first time they reach level n (1–9)
// Nothing about the plan itself (bills, city, money) ever leaves the browser.

const VISITOR_KEY = 'nunsolar-visitor';
const STEPS_KEY = 'nunsolar-offgrid-steps';

let ws = null;
let ready = false;
const queue = [];

function clean(s) {
  return String(s || 'unknown').replace(/[^A-Za-z0-9_\-\/.]/g, '_').slice(0, 120);
}

function enabled(cfg) {
  if (!cfg || !cfg.url || !cfg.db || !cfg.user || !cfg.token || !window.WebSocket) return false;
  // Local development, the LAN and the e2e tests don't count, unless ?track=1.
  const local = location.protocol === 'file:' ||
    /^(localhost|127\.0\.0\.1|\[::1\]|10\.\d+\.\d+\.\d+|192\.168\.\d+\.\d+|100\.\d+\.\d+\.\d+|.*\.local|.*\.test|.*\.localhost)$/.test(location.hostname);
  return !local || new URLSearchParams(location.search).get('track') === '1';
}

function send(key) {
  const cmd = 'increment ' + clean(key) + ' 1';
  if (ready) ws.send(cmd);
  else queue.push(cmd);
}

function store(k, v) {
  try {
    if (v === undefined) return localStorage.getItem(k);
    localStorage.setItem(k, v);
  } catch (e) {}
  return null;
}

export function start(cfg = window.NUNSOLAR_ANALYTICS) {
  if (ws || !enabled(cfg)) return;
  let userId = store(VISITOR_KEY);
  if (!userId) {
    userId = Date.now() + '_' + crypto.getRandomValues(new Uint32Array(1))[0];
    store(VISITOR_KEY, userId);
  }
  let tz = '';
  try { tz = Intl.DateTimeFormat().resolvedOptions().timeZone; } catch (e) {}
  const day = new Date().toISOString().slice(0, 10);
  try {
    ws = new WebSocket(cfg.url);
  } catch (e) {
    return;
  }
  ws.onopen = () => {
    ws.send('use-db ' + cfg.db + ' ' + cfg.user + ' ' + cfg.token);
    ready = true;
    queue.splice(0).forEach((c) => ws.send(c));
  };
  ws.onerror = () => {};
  ['visits', 'date_' + day, 'page_' + location.pathname, 'lang_' + navigator.language, 'tz_' + tz,
    'page_offgrid-day-' + day, 'page_offgrid-host-' + location.hostname, 'user_' + userId].forEach(send);
}

// The plan was saved: count the levels this visitor reached for the first time.
export function planSaved(plan) {
  if (!ws || !plan) return;
  const reached = Math.max(Number(plan.unlocked) || 0, Number(plan.level) || 0);
  let done = [];
  try { done = JSON.parse(store(STEPS_KEY) || '[]'); } catch (e) {}
  let changed = false;
  for (let n = 1; n <= Math.min(reached, 9); n++) {
    if (!done.includes(n)) {
      done.push(n);
      changed = true;
      send('page_offgrid-step-' + n);
    }
  }
  if (changed) store(STEPS_KEY, JSON.stringify(done));
}

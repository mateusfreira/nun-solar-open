// Reads a Brazilian electricity bill from its text lines: the monthly
// consumption history ("Histórico de consumo"), the reference month, the total
// to pay, the price per kWh, the connection type (→ the grid minimum) and the
// utility. Pure: no DOM, no network, so it can be tested on plain strings.
//
//   parseBill(lines, { source: 'pdf' | 'ocr', now: Date })
//     lines: strings, or { items: [{ text, x0, x1 }] } rows (PDF text layer / OCR
//            words, left to right). Plain strings get one x per character, which
//            is enough for fixed-width text.
//   → { months: [{ month: 'YYYY-MM', kwh, paid }], tariff, phase, gridMinKwh,
//       utility, warnings, source }   (the shape of POST /api/planner/bills/read)
//
// Warnings are i18n keys (offgrid.warn.*); the page shows them translated.

const MONTHS = [
  ['jan', 'janeiro', 'january'],
  ['fev', 'fevereiro', 'feb', 'february'],
  ['mar', 'marco', 'março', 'march'],
  ['abr', 'abril', 'apr', 'april'],
  ['mai', 'maio', 'may'],
  ['jun', 'junho', 'june'],
  ['jul', 'julho', 'july'],
  ['ago', 'agosto', 'aug', 'august'],
  ['set', 'setembro', 'sep', 'sept', 'september'],
  ['out', 'outubro', 'oct', 'october'],
  ['nov', 'novembro', 'november'],
  ['dez', 'dezembro', 'dec', 'december'],
];
const NAME_TO_MONTH = new Map();
MONTHS.forEach((names, i) => names.forEach((n) => NAME_TO_MONTH.set(n, i + 1)));
const NAMES = [...NAME_TO_MONTH.keys()].sort((a, b) => b.length - a.length).join('|');

// "JAN/25", "JAN 25", "JAN/2025", "jan-25", "JANEIRO/2025", "JAN25" or "01/2025"
// (never the "12/2025" of a date like "10/12/2025").
const LABEL_RE = new RegExp(
  `(?<![\\p{L}\\d])(?:(${NAMES})\\.?\\s?[/\\-.]?\\s?((?:20)?\\d{2})(?![\\d/,.]\\d)|(?<![\\d/.])(0?[1-9]|1[0-2])\\s?[/\\-.]\\s?(20\\d{2})(?![\\d/]))(?![\\p{L}\\d])`,
  'giu',
);
// Brazilian numbers: 1.234 / 1.234,5 / 245 / 245,30 (not part of a date or a code).
const NUM_RE = /(?<![\d/.,:\p{L}])(\d{1,3}(?:\.\d{3})+(?:,\d+)?|\d+(?:,\d+)?)(?![\d/:]|[.,]\d|(?!kwh)\p{L})/giu;
const MONEY_RE = /(?<![\d.,])(\d{1,3}(?:\.\d{3})*,\d{2})(?![\d,])/g;

const UTILITIES = [
  [/\bcemig\b/i, 'CEMIG'],
  [/\benel\b/i, 'Enel'],
  [/\blight\s*(s\.?\s*a|servi[cç]os|energia)|\blight\b(?=.*(rio|energia|conta))/i, 'Light'],
  [/\bcopel\b/i, 'Copel'],
  [/\bcpfl\b/i, 'CPFL'],
  [/\bcelesc\b/i, 'Celesc'],
  [/\bequatorial\b/i, 'Equatorial'],
  [/\benergisa\b/i, 'Energisa'],
  [/\bcoelba\b/i, 'Coelba'],
  [/\bcelpe\b/i, 'Celpe'],
  [/\bcosern\b/i, 'Cosern'],
  [/\bneoenergia\b/i, 'Neoenergia'],
  [/\bedp\b/i, 'EDP'],
  [/\bcoelce\b/i, 'Enel'],
  [/\beletropaulo\b/i, 'Enel'],
  [/\bceee\b/i, 'CEEE'],
  [/\brge\b/i, 'RGE'],
  [/\bcelg\b/i, 'Equatorial'],
  [/\bamazonas\s+energia\b/i, 'Amazonas Energia'],
  [/\bceb\b/i, 'Neoenergia'],
  [/\bdmed\b/i, 'DMED'],
];

/** "1.234,5" → 1234.5, "245" → 245, "0,95123" → 0.95123 */
export function brNumber(s) {
  const t = String(s).trim();
  if (!/^\d[\d.]*(,\d+)?$/.test(t)) return NaN;
  return Number(t.replace(/\./g, '').replace(',', '.'));
}

const monthKey = (y, m) => `${y}-${String(m).padStart(2, '0')}`;

function labelToMonth(m) {
  if (m[1]) {
    const month = NAME_TO_MONTH.get(stripAccents(m[1]).toLowerCase());
    let year = Number(m[2]);
    if (year < 100) year += 2000;
    return month && year >= 2000 && year <= 2100 ? monthKey(year, month) : null;
  }
  return monthKey(Number(m[4]), Number(m[3]));
}

const stripAccents = (s) => s.normalize('NFD').replace(/[̀-ͯ]/g, '');

/** A row as text plus the x (centre) of every character. */
function toRow(line) {
  if (typeof line === 'string') {
    // keep the spaces: in fixed-width text they are the column positions
    const text = cleanText(line, false).replace(/\s+$/, '');
    return { text, xs: [...text].map((_, i) => i + 0.5), unit: 1 };
  }
  let text = '';
  const xs = [];
  const items = (line.items || []).filter((it) => it && it.text && it.text.trim());
  items.forEach((it, idx) => {
    if (idx > 0) { text += ' '; xs.push(it.x0); }
    const s = cleanText(it.text);
    const w = (it.x1 - it.x0) / Math.max(1, s.length);
    for (let i = 0; i < s.length; i++) { text += s[i]; xs.push(it.x0 + w * (i + 0.5)); }
  });
  const widths = items.map((it) => (it.x1 - it.x0) / Math.max(1, it.text.length)).filter((w) => w > 0).sort((a, b) => a - b);
  return { text, xs, unit: widths.length ? widths[Math.floor(widths.length / 2)] : 1 };
}

// OCR noise: "R$***245,30" → "R$ 245,30"; odd quotes and bars become spaces.
function cleanText(s, collapse = true) {
  const t = String(s)
    .replace(/ /g, ' ')
    .replace(/R\s?\$\s*\*+/g, 'R$ ')
    .replace(/[|¦“”"]/g, ' ');
  return collapse ? t.replace(/\s+/g, ' ').trim() : t;
}

const centre = (row, start, end) => (row.xs[start] + row.xs[Math.max(start, end - 1)]) / 2;

function labelsIn(row) {
  const out = [];
  for (const m of row.text.matchAll(LABEL_RE)) {
    const month = labelToMonth(m);
    if (month) out.push({ month, start: m.index, end: m.index + m[0].length, x: centre(row, m.index, m.index + m[0].length) });
  }
  return out;
}

function numbersIn(row, skip = []) {
  const out = [];
  for (const m of row.text.matchAll(NUM_RE)) {
    const start = m.index;
    const end = start + m[0].length;
    if (skip.some((s) => start < s.end && end > s.start)) continue;
    const value = brNumber(m[1]);
    if (Number.isFinite(value)) out.push({ value, raw: m[1], start, end, x: centre(row, start, end), money: /,\d{2}$/.test(m[1]) && /R\$\s*$/.test(row.text.slice(Math.max(0, start - 4), start)) });
  }
  return out;
}

const plausibleKwh = (n) => Number.isFinite(n.value) && n.value > 0 && n.value < 100000 && !n.money && !/,\d{3,}$/.test(n.raw);

/**
 * The history table: months with their kWh. Three layouts:
 *  - one month per row ("JAN/25  312  30"): the first number after the label;
 *  - months side by side ("JAN/25 FEV/25 …" over "312 298 …"), or a bar chart
 *    whose values sit above the month labels: each label takes the number in
 *    the nearest row that lines up with it.
 */
function readHistory(rows) {
  const found = [];
  rows.forEach((row, ri) => {
    const labels = labelsIn(row);
    if (!labels.length) return;
    const nums = numbersIn(row, labels);
    const inline = [];
    // A header row ("AGO/2026  11/09/2026  324,56": due date and amount) is
    // not a history row: history rows never carry a full date.
    const headerLike = labels.length === 1 && /\b\d{1,2}\/\d{1,2}\/\d{4}\b/.test(row.text);
    labels.forEach((l, i) => {
      const until = i + 1 < labels.length ? labels[i + 1].start : row.text.length;
      const n = nums.find((x) => x.start >= l.end && x.start < until);
      if (n && plausibleKwh(n) && !headerLike) inline.push({ month: l.month, kwh: n.value, row: ri, how: 'row' });
    });
    if (labels.length >= 3 && inline.length < labels.length / 2) {
      found.push(...sideBySide(rows, ri, labels));
    } else {
      found.push(...inline);
    }
  });
  // One-label rows are only a table when there are a few of them.
  const rowMonths = new Set(found.filter((f) => f.how === 'row').map((f) => f.month));
  return found.filter((f) => f.how !== 'row' || rowMonths.size >= 3);
}

function sideBySide(rows, ri, labels) {
  const gaps = labels.slice(1).map((l, i) => l.x - labels[i].x).filter((g) => g > 0).sort((a, b) => a - b);
  const tol = gaps.length ? gaps[Math.floor(gaps.length / 2)] * 0.5 : rows[ri].unit * 4;
  const window = 14;
  const candidates = [];
  for (let d = 1; d <= window; d++) {
    for (const dir of [1, -1]) {
      const r = rows[ri + d * dir];
      if (!r || labelsIn(r).length) continue;
      const nums = numbersIn(r).filter(plausibleKwh);
      if (nums.length) candidates.push({ d, dir, nums });
    }
  }
  const matchRow = (c) => labels.map((l) => {
    const best = c.nums.reduce((b, n) => (Math.abs(n.x - l.x) < tol && (!b || Math.abs(n.x - l.x) < Math.abs(b.x - l.x)) ? n : b), null);
    return best;
  });
  // A whole row of values (a table): the nearest one, below first.
  for (const c of candidates) {
    const m = matchRow(c);
    if (m.filter(Boolean).length >= Math.max(3, labels.length * 0.6)) {
      return labels.map((l, i) => (m[i] ? { month: l.month, kwh: m[i].value, how: 'table' } : null)).filter(Boolean);
    }
  }
  // A bar chart: each label takes the nearest value above it that lines up.
  return labels
    .map((l) => {
      for (const c of candidates.filter((x) => x.dir === -1)) {
        const n = matchRow({ nums: c.nums })[labels.indexOf(l)];
        if (n) return { month: l.month, kwh: n.value, how: 'chart' };
      }
      return null;
    })
    .filter(Boolean);
}

const REF_RE = /(refer[eê]ncia|referente|\bref\b\.?|m[eê]s\s*\/\s*ano|m[eê]s\s+de\s+faturamento|compet[eê]ncia|conta\s+(?:de|do\s+m[eê]s))/i;

function readReference(rows) {
  for (let i = 0; i < rows.length; i++) {
    const kw = rows[i].text.match(REF_RE);
    if (!kw) continue;
    // on the same row after the keyword, or on the next row (label under the title)
    const same = labelsIn(rows[i]).filter((l) => l.start >= kw.index);
    if (same.length === 1) return same[0].month;
    if (same.length === 0 && rows[i + 1]) {
      const next = labelsIn(rows[i + 1]);
      if (next.length === 1) return next[0].month;
    }
  }
  return null;
}

function readRefKwh(rows) {
  for (const row of rows) {
    const t = stripAccents(row.text).toLowerCase();
    if (!/kwh/.test(t) || !/(consumo|energia|ativ)/.test(t) || /hist|media|m[eé]dia\s+di/.test(t)) continue;
    if (labelsIn(row).length) continue;
    const n = numbersIn(row).find((x) => plausibleKwh(x) && !/,\d{2}$/.test(x.raw) && x.value >= 1);
    if (n) return n.value;
  }
  return null;
}

const TOTAL_RE = /(total\s+a\s+pagar|valor\s+a\s+pagar|valor\s+total|total\s+da\s+fatura|valor\s+do\s+documento|total\s+geral|valor\s+cobrado)/i;

function readTotal(rows) {
  for (let i = 0; i < rows.length; i++) {
    const kw = rows[i].text.match(TOTAL_RE);
    if (!kw) continue;
    for (let j = i; j <= i + 2 && j < rows.length; j++) {
      const text = j === i ? rows[j].text.slice(kw.index + kw[0].length) : rows[j].text;
      const m = [...text.matchAll(MONEY_RE)].map((x) => brNumber(x[1])).find((v) => v > 0 && v < 1e6);
      if (m) return m;
    }
  }
  return null;
}

function readTariff(rows) {
  const pick = (text) => {
    const m = [...text.matchAll(/(?<![\d.,])([0-4],\d{2,8})(?![\d,])/g)].map((x) => brNumber(x[1])).find((v) => v >= 0.2 && v < 5);
    return m ?? null;
  };
  for (const row of rows) {
    if (/tarifa|pre[çc]o\s*(unit|m[eé]dio)|r\$\s*\/\s*kwh/i.test(row.text)) {
      const v = pick(row.text);
      if (v) return v;
    }
  }
  // An item row "Energia Elétrica kWh 245 0,95123 233,12": the unit price.
  for (const row of rows) {
    if (!/kwh/i.test(row.text)) continue;
    const m = [...row.text.matchAll(/(?<![\d.,])([0-4],\d{4,8})(?![\d,])/g)].map((x) => brNumber(x[1])).find((v) => v >= 0.2 && v < 5);
    if (m) return m;
  }
  return null;
}

// "Bifásico" on the supply line; a footnote listing all three ("30 kWh
// monofásico, 50 bifásico…") does not count.
function readPhase(rows) {
  const kinds = (t) => {
    const s = stripAccents(t).toLowerCase();
    return ['tri', 'bi', 'mono'].filter((k) => new RegExp(`\\b${k}fasic`).test(s));
  };
  const seen = new Set(rows.flatMap((r) => kinds(r.text)));
  if (seen.size === 1) return [...seen][0];
  for (const r of rows) {
    const k = kinds(r.text);
    if (k.length === 1 && /fornecimento|liga[cç][aã]o|tipo|classe|modalidade|fases?\b/i.test(r.text)) return k[0];
  }
  return null;
}

const GRID_MIN = { mono: 30, bi: 50, tri: 100 };

function readUtility(text) {
  for (const [re, name] of UTILITIES) if (re.test(text)) return name;
  return null;
}

export function parseBill(lines, opts = {}) {
  const source = opts.source || 'pdf';
  const now = opts.now || new Date();
  const thisMonth = monthKey(now.getFullYear(), now.getMonth() + 1);
  const rows = (lines || []).map(toRow).filter((r) => r.text.trim());
  const all = rows.map((r) => r.text).join('\n');
  const warnings = [];

  const months = new Map();
  let future = 0;
  const add = (month, kwh) => {
    if (!month || !(kwh > 0 && kwh < 100000)) return;
    if (month > thisMonth) { future++; return; }
    if (!months.has(month)) months.set(month, { month, kwh, paid: null });
  };
  readHistory(rows).forEach((h) => add(h.month, h.kwh));
  const hadHistory = months.size > 0;

  // The header row of a bill ("OUT/2026  10/11/2026  R$ 312,45") when OCR lost
  // its titles: the latest month, alone on a row with no kWh after it.
  const latest = [...months.keys()].sort().pop();
  const headerRow = latest ? rows.find((r) => {
    const ls = labelsIn(r);
    return ls.length === 1 && ls[0].month === latest && !numbersIn(r, ls).some((n) => n.start > ls[0].end && plausibleKwh(n));
  }) : null;
  const ref = readReference(rows) || (headerRow ? latest : null);
  if (ref && !months.has(ref)) {
    const k = readRefKwh(rows);
    if (k) add(ref, k);
  }
  const headerMoney = headerRow && [...headerRow.text.matchAll(/R\$\s*(\d{1,3}(?:\.\d{3})*,\d{2})(?![\d,])/g)].map((m) => brNumber(m[1]));
  const total = readTotal(rows) ?? (headerMoney && headerMoney.length === 1 ? headerMoney[0] : null);
  if (total && ref && months.has(ref)) months.get(ref).paid = total;

  const tariff = readTariff(rows);
  const phase = readPhase(rows);

  if (future) warnings.push('offgrid.warn.future');
  if (!hadHistory) warnings.push('offgrid.warn.noHistory');
  else if (source === 'ocr') warnings.push('offgrid.warn.ocr');

  return {
    months: [...months.values()].sort((a, b) => (a.month < b.month ? -1 : 1)),
    tariff,
    phase,
    gridMinKwh: phase ? GRID_MIN[phase] : null,
    utility: readUtility(all),
    warnings,
    source,
  };
}

// Reads an electricity bill in the browser, with no server and no AI model:
//   1. a PDF with text → pdf.js text (with positions) → rows → parse.js;
//   2. a photo, or a scanned PDF (pages 1–2 drawn on a canvas) → Tesseract.js
//      OCR in Portuguese → rows → parse.js.
// Built as its own bundle (assets/billreader.js) and loaded only when someone
// uploads a bill; the OCR engine, its Portuguese model and the PDF worker are
// served from /assets/ocr/ (no CDN), fetched only when needed.
//
//   window.OgBillReader.read(blob, { name, onProgress }) → Promise<result>
//   window.OgBillReader.parseLines(lines, opts)          → result (parse.js)
//   onProgress({ stage: 'pdf' | 'ocr-load' | 'ocr', pct })

import './streams-polyfill.js';
import * as pdfjs from 'pdfjs-dist/legacy/build/pdf.mjs';
import { createWorker } from 'tesseract.js';
import { parseBill } from './parse.js';

const OCR = new URL('ocr/', new URL(window.NUNSOLAR_ASSETS || '/assets/', location.href)).href;
pdfjs.GlobalWorkerOptions.workerSrc = `${OCR}pdf.worker.js`;

/** Words with boxes → rows, top to bottom, each left to right. */
function toRows(words) {
  const ws = words.filter((w) => w.text && w.text.trim() && w.y1 > w.y0);
  if (!ws.length) return [];
  const heights = ws.map((w) => w.y1 - w.y0).sort((a, b) => a - b);
  const tol = heights[Math.floor(heights.length / 2)] * 0.55;
  ws.sort((a, b) => (a.y0 + a.y1) / 2 - (b.y0 + b.y1) / 2);
  const rows = [];
  for (const w of ws) {
    const yc = (w.y0 + w.y1) / 2;
    const row = rows[rows.length - 1];
    if (row && Math.abs(yc - row.yc) <= tol) {
      row.words.push(w);
      row.yc = (row.yc * (row.words.length - 1) + yc) / row.words.length;
    } else {
      rows.push({ yc, words: [w] });
    }
  }
  return rows.map((r) => ({ items: r.words.sort((a, b) => a.x0 - b.x0).map((w) => ({ text: w.text, x0: w.x0, x1: w.x1 })) }));
}

async function pdfPages(blob) {
  const data = new Uint8Array(await blob.arrayBuffer());
  return pdfjs.getDocument({
    data,
    cMapUrl: `${OCR}cmaps/`,
    cMapPacked: true,
    standardFontDataUrl: `${OCR}standard_fonts/`,
    isEvalSupported: false,
  }).promise;
}

async function pdfTextRows(doc, maxPages = 3) {
  const rows = [];
  let chars = 0;
  for (let p = 1; p <= Math.min(doc.numPages, maxPages); p++) {
    const page = await doc.getPage(p);
    const tc = await page.getTextContent();
    const words = [];
    for (const it of tc.items) {
      if (!it.str || !it.str.trim()) continue;
      const [, , , d, x, y] = it.transform;
      const h = Math.abs(it.height || d) || 8;
      chars += it.str.trim().length;
      // PDF y grows upwards: flip it so rows go top to bottom.
      words.push({ text: it.str, x0: x, x1: x + (it.width || h * 0.5 * it.str.length), y0: -y - h, y1: -y });
    }
    rows.push(...toRows(words));
  }
  return { rows, chars };
}

async function pdfPageCanvas(doc, n) {
  const page = await doc.getPage(n);
  const base = page.getViewport({ scale: 1 });
  const viewport = page.getViewport({ scale: Math.min(4, 2200 / base.width) });
  const canvas = document.createElement('canvas');
  canvas.width = Math.round(viewport.width);
  canvas.height = Math.round(viewport.height);
  const ctx = canvas.getContext('2d');
  ctx.fillStyle = '#fff';
  ctx.fillRect(0, 0, canvas.width, canvas.height);
  await page.render({ canvasContext: ctx, viewport }).promise;
  return canvas;
}

/** A photo → a canvas big enough for OCR (small text needs ~20 px letters). */
async function imageCanvas(blob) {
  const bmp = await createImageBitmap(blob, { imageOrientation: 'from-image' });
  const scale = bmp.width < 1600 ? Math.min(3, 2000 / bmp.width) : bmp.width > 3200 ? 3200 / bmp.width : 1;
  const canvas = document.createElement('canvas');
  canvas.width = Math.round(bmp.width * scale);
  canvas.height = Math.round(bmp.height * scale);
  const ctx = canvas.getContext('2d');
  ctx.fillStyle = '#fff';
  ctx.fillRect(0, 0, canvas.width, canvas.height);
  ctx.drawImage(bmp, 0, 0, canvas.width, canvas.height);
  bmp.close?.();
  return canvas;
}

let workerP = null;
let ocrProgress = () => {};
function ocrWorker(onProgress) {
  if (!workerP) {
    onProgress({ stage: 'ocr-load', pct: 0 });
    workerP = createWorker('por', 1, {
      workerPath: `${OCR}worker.min.js`,
      corePath: OCR,
      langPath: OCR,
      gzip: true,
      workerBlobURL: false,
      logger: (m) => { if (m.status === 'recognizing text') ocrProgress(m.progress || 0); },
    }).catch((e) => { workerP = null; throw e; });
  }
  return workerP;
}

async function ocrRows(canvases, onProgress) {
  const worker = await ocrWorker(onProgress);
  const rows = [];
  for (let i = 0; i < canvases.length; i++) {
    ocrProgress = (p) => onProgress({ stage: 'ocr', pct: Math.round(((i + p) / canvases.length) * 100) });
    onProgress({ stage: 'ocr', pct: Math.round((i / canvases.length) * 100) });
    const { data } = await worker.recognize(canvases[i], {}, { blocks: true, text: false });
    const words = [];
    for (const b of data.blocks || []) {
      for (const p of b.paragraphs || []) {
        for (const l of p.lines || []) {
          for (const w of l.words || []) {
            if (w.confidence < 10) continue;
            words.push({ text: w.text, x0: w.bbox.x0, x1: w.bbox.x1, y0: w.bbox.y0, y1: w.bbox.y1 });
          }
        }
      }
    }
    rows.push(...toRows(words));
  }
  return rows;
}

/** Fields the OCR result lacks are taken from the PDF text (and the other way round). */
function merge(primary, extra) {
  if (!extra) return primary;
  const out = { ...primary };
  for (const k of ['tariff', 'phase', 'gridMinKwh', 'utility']) if (out[k] == null && extra[k] != null) out[k] = extra[k];
  return out;
}

const isPdf = (blob, name) => blob.type === 'application/pdf' || /\.pdf$/i.test(name || '');

async function read(blob, { name = '', onProgress = () => {}, now } = {}) {
  const opts = (source) => ({ source, now: now ? new Date(now) : new Date() });
  if (isPdf(blob, name)) {
    onProgress({ stage: 'pdf', pct: 0 });
    const doc = await pdfPages(blob);
    try {
      const { rows, chars } = await pdfTextRows(doc);
      const fromText = chars > 0 ? parseBill(rows, opts('pdf')) : null;
      if (fromText && fromText.months.length) return fromText;
      // No text layer (a scan), or a history that is only a picture: OCR pages 1–2.
      const canvases = [];
      for (let n = 1; n <= Math.min(2, doc.numPages); n++) canvases.push(await pdfPageCanvas(doc, n));
      const fromOcr = parseBill(await ocrRows(canvases, onProgress), opts('ocr'));
      return merge(fromOcr, fromText);
    } finally {
      doc.destroy();
    }
  }
  let canvas;
  try {
    canvas = await imageCanvas(blob);
  } catch {
    return { months: [], tariff: null, phase: null, gridMinKwh: null, utility: null, warnings: ['offgrid.warn.badImage'], source: 'ocr' };
  }
  const rows = await ocrRows([canvas], onProgress);
  if (window.OgBillReaderDebug) window.OgBillReaderDebug.rows = rows;
  return parseBill(rows, opts('ocr'));
}

window.OgBillReader = { read, parseLines: parseBill };

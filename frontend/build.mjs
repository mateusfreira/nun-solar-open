// Builds the frontend into dist/: Elm (optimized) + the small JS bridge
// (NunDB live updates, theme, title) + the stylesheets + index.html / tv.html.
import { execFileSync } from 'node:child_process';
import { cpSync, mkdirSync, readFileSync, readdirSync, rmSync, writeFileSync, existsSync } from 'node:fs';
import { join } from 'node:path';
import * as esbuild from 'esbuild';

const dev = process.argv.includes('--dev');
const out = 'dist';
rmSync(out, { recursive: true, force: true });
mkdirSync(join(out, 'assets'), { recursive: true });

const elm = existsSync('node_modules/.bin/elm') ? 'node_modules/.bin/elm' : 'elm';
execFileSync(elm, ['make', 'src/Main.elm', ...(dev ? [] : ['--optimize']), '--output', join(out, 'assets/elm.js')], { stdio: 'inherit' });
// The TV page has its own small program: a TV stick never downloads the dashboard.
execFileSync(elm, ['make', 'src/TvMain.elm', ...(dev ? [] : ['--optimize']), '--output', join(out, 'assets/tv-elm.js')], { stdio: 'inherit' });

// minify elm: the optimized Elm output is safe to minify (smaller pages, e.g. on a TV stick).
if (!dev) {
  for (const f of ['elm.js', 'tv-elm.js']) {
    const file = join(out, 'assets', f);
    const { code } = await esbuild.transform(readFileSync(file, 'utf8'), { minify: true, target: 'chrome90' });
    writeFileSync(file, code);
  }
}

await esbuild.build({
  entryPoints: ['js/main.js'],
  bundle: true,
  minify: !dev,
  format: 'iife',
  target: ['chrome90'],
  outfile: join(out, 'assets/main.js'),
});
// The Off-grid Start 3D house (three.js): its own bundle, loaded only by that page.
await esbuild.build({
  entryPoints: ['js/house3d/scene.js'],
  bundle: true,
  minify: !dev,
  format: 'iife',
  target: ['chrome90'],
  outfile: join(out, 'assets/house3d.js'),
});
// Off-grid Start bill reader (pdf.js + Tesseract.js): its own bundle, loaded on
// the first bill upload. The OCR engine, its Portuguese model (tessdata_best_int,
// Apache-2.0) and the PDF worker are served from assets/ocr/, never from a CDN.
await esbuild.build({
  entryPoints: ['js/billreader/index.js'],
  bundle: true,
  minify: !dev,
  format: 'iife',
  target: ['chrome92', 'safari15'],
  outfile: join(out, 'assets/billreader.js'),
});
{
  const ocr = join(out, 'assets/ocr');
  mkdirSync(ocr, { recursive: true });
  const nm = 'node_modules';
  cpSync(join(nm, 'tesseract.js/dist/worker.min.js'), join(ocr, 'worker.min.js'));
  for (const f of readdirSync(join(nm, 'tesseract.js-core')).filter((f) => f.endsWith('-lstm.wasm.js'))) {
    cpSync(join(nm, 'tesseract.js-core', f), join(ocr, f));
  }
  cpSync(join(nm, '@tesseract.js-data/por/4.0.0_best_int/por.traineddata.gz'), join(ocr, 'por.traineddata.gz'));
  // .js so it is served as JavaScript (a module worker needs that MIME type).
  cpSync(join(nm, 'pdfjs-dist/legacy/build/pdf.worker.min.mjs'), join(ocr, 'pdf.worker.js'));
  cpSync(join(nm, 'pdfjs-dist/cmaps'), join(ocr, 'cmaps'), { recursive: true });
  cpSync(join(nm, 'pdfjs-dist/standard_fonts'), join(ocr, 'standard_fonts'), { recursive: true });
}

// One stylesheet, in the same order the original app loads them.
const css = [
  'global.css', 'mobile-energy.css', 'mobile-planning.css', 'mobile-admin.css',
  'energy-flow-page.css', 'flow-scene.css', 'central.css', 'scene-planner.css',
  'onboarding.css', 'library.css', 'tv-cast.css', 'tv.css', 'open.css',
  ...readdirSync('styles').filter((f) => f.startsWith('open-')).sort(),
].filter((f) => existsSync(join('styles', f))).map((f) => `/* ${f} */\n` + readFileSync(join('styles', f), 'utf8')).join('\n');
writeFileSync(join(out, 'assets/app.css'), css);
cpSync('public', out, { recursive: true });

const build = Date.now().toString(36);
const page = (title, kind) => `<!DOCTYPE html>
<html lang="en">
  <head>
    <meta charset="UTF-8" />
    <meta name="viewport" content="width=device-width, initial-scale=1.0" />
    <meta name="nunsolar-build" content="${build}" />
    <title>${title}</title>
    <link rel="stylesheet" href="/assets/app.css?v=${build}" />
  </head>
  <body>
    <div id="root"></div>
    <script>window.NUNSOLAR_PAGE = ${JSON.stringify(kind)};</script>
    <script src="/assets/${kind === 'tv' ? 'tv-elm' : 'elm'}.js?v=${build}"></script>
    <script src="/assets/main.js?v=${build}"></script>
  </body>
</html>
`;
writeFileSync(join(out, 'index.html'), page('NunSolar - Solar Dashboard', 'app'));
writeFileSync(join(out, 'tv.html'), page('NunSolar TV', 'tv'));
console.log(`frontend built (${dev ? 'dev' : 'optimized'}) → ${out}/`);

// ── The public Off-grid Start page: dist-offgrid/ ───────────────────────
// A static folder that works from any path (GitHub Pages serves it under
// /<repo>/): every URL is relative, and js/standalone/local-api.js answers the
// page's /api calls in the browser (plan in localStorage, weather from Open-Meteo).
{
  const sa = 'dist-offgrid';
  rmSync(sa, { recursive: true, force: true });
  mkdirSync(join(sa, 'assets'), { recursive: true });
  const elmOut = join(sa, 'assets/offgrid-elm.js');
  execFileSync(elm, ['make', 'src/OffGridMain.elm', ...(dev ? [] : ['--optimize']), '--output', elmOut], { stdio: 'inherit' });
  let code = readFileSync(elmOut, 'utf8');
  if (!dev) code = (await esbuild.transform(code, { minify: true, target: 'chrome90' })).code;
  // the page's own pictures ("/assets/brands/…") live next to it here
  writeFileSync(elmOut, code.replace(/(["'`])\/assets\//g, '$1assets/'));
  await esbuild.build({
    entryPoints: ['js/standalone/main.js'],
    bundle: true,
    minify: !dev,
    format: 'iife',
    target: ['chrome90'],
    outfile: join(sa, 'assets/main.js'),
  });
  for (const f of ['app.css', 'house3d.js', 'billreader.js', 'ocr', 'brands']) {
    cpSync(join(out, 'assets', f), join(sa, 'assets', f), { recursive: true });
  }
  // Visit counter (js/standalone/analytics.js): The Freira's NunDB, with a public
  // increment-only token. A fork sets OFFGRID_ANALYTICS=off, or its own JSON config.
  const analyticsEnv = process.env.OFFGRID_ANALYTICS;
  const analytics = analyticsEnv === 'off' ? null : analyticsEnv ? JSON.parse(analyticsEnv) : {
    url: 'wss://ws-staging.nundb.org',
    db: 'nunsolar-site-analytics',
    user: 'site',
    token: 'site-928a8841d72d4d9ab4822ae6',
  };
  writeFileSync(join(sa, '.nojekyll'), '');
  writeFileSync(join(sa, 'index.html'), `<!DOCTYPE html>
<html lang="pt-BR">
  <head>
    <meta charset="UTF-8" />
    <meta name="viewport" content="width=device-width, initial-scale=1.0" />
    <meta name="nunsolar-build" content="${build}" />
    <meta name="description" content="Das suas contas de luz ao seu sistema solar off-grid: painéis, baterias e inversor com preços reais. From your electricity bills to your own off-grid solar system." />
    <title>Comece off-grid · NunSolar</title>
    <link rel="stylesheet" href="assets/app.css?v=${build}" />
  </head>
  <body>
    <div id="root"></div>
    <script>window.NUNSOLAR_PAGE = 'offgrid'; window.NUNSOLAR_ASSETS = 'assets/';${analytics ? ` window.NUNSOLAR_ANALYTICS = ${JSON.stringify(analytics)};` : ''}</script>
    <script src="assets/offgrid-elm.js?v=${build}"></script>
    <script src="assets/main.js?v=${build}"></script>
  </body>
</html>
`);
  console.log(`Off-grid Start page built → ${sa}/`);
}

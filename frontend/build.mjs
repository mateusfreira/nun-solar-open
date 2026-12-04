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

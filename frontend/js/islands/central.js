// Island for the central pages (/central, /device-map, /planner): the few things
// Elm cannot do on its own. register(on, emit): on(kind, fn) handles a message
// from Elm, emit({kind, ...}) answers it.
//   central.storage.get {keys}      → central.storage {values: {key: value|null}}  (any localStorage key)
//   central.confirm {id, text}      → central.confirmed {id, ok}                    (window.confirm)
// Plus DOM-level helpers that need element geometry:
//   • .map-scene > .map-stage: the 1000×560 property map is scaled to its box (ResizeObserver),
//     like the original's useLayoutEffect.
//   • .dmap-scene (Device Map): palette drops and marker drags become fractions of the scene box
//     → central.dmap.place {id, x, y, persist}; a drag swallows the click that follows it.
export default function register(on, emit) {
  on('central.storage.get', ({ keys }) => {
    const values = {};
    for (const k of keys || []) {
      try { values[k] = localStorage.getItem(k); } catch { values[k] = null; }
    }
    emit({ kind: 'central.storage', values });
  });

  on('central.confirm', ({ id, text }) => {
    emit({ kind: 'central.confirmed', id, ok: window.confirm(text) });
  });

  if (typeof document === 'undefined') return;

  // ── Property map scaling ────────────────────────────────────────────────
  const observed = new WeakSet();
  const ro = typeof ResizeObserver !== 'undefined'
    ? new ResizeObserver((entries) => entries.forEach((e) => scaleMap(e.target)))
    : null;
  function scaleMap(scene) {
    const stage = scene.querySelector(':scope > .map-stage');
    if (stage) stage.style.transform = `translate(-50%, -50%) scale(${scene.clientWidth / 1000})`;
  }
  function scan() {
    document.querySelectorAll('.map-scene').forEach((scene) => {
      const stage = scene.querySelector(':scope > .map-stage');
      if (stage && !stage.style.transform) scaleMap(scene);
      if (ro && !observed.has(scene)) { observed.add(scene); ro.observe(scene); }
    });
  }
  const mo = new MutationObserver(scan);
  const start = () => { scan(); mo.observe(document.body, { childList: true, subtree: true }); };
  if (document.body) start(); else document.addEventListener('DOMContentLoaded', start);

  // ── Device Map geometry ─────────────────────────────────────────────────
  const clamp = (v) => Math.max(0.02, Math.min(0.98, v));
  const frac = (scene, x, y) => {
    const r = scene.getBoundingClientRect();
    return { x: clamp((x - r.left) / r.width), y: clamp((y - r.top) / r.height) };
  };
  const closest = (e, sel) => (e.target && e.target.closest ? e.target.closest(sel) : null);

  document.addEventListener('dragstart', (e) => {
    const chip = closest(e, '.dmap-chip');
    if (chip && chip.dataset.id && e.dataTransfer) e.dataTransfer.setData('text/plain', chip.dataset.id);
  });
  document.addEventListener('dragover', (e) => {
    if (closest(e, '.dmap-scene')) e.preventDefault();
  });
  document.addEventListener('drop', (e) => {
    const scene = closest(e, '.dmap-scene');
    if (!scene) return;
    e.preventDefault();
    const id = e.dataTransfer && e.dataTransfer.getData('text/plain');
    if (id) emit({ kind: 'central.dmap.place', id, ...frac(scene, e.clientX, e.clientY), persist: true });
  });

  let downId = null;
  let dragging = false;
  let downXY = { x: 0, y: 0 };
  let downScene = null;
  let justDragged = false;
  document.addEventListener('pointerdown', (e) => {
    if (closest(e, '.dmap-marker-x')) return;
    const marker = closest(e, '.dmap-marker');
    if (!marker || !marker.dataset.id) return;
    downId = marker.dataset.id;
    downScene = marker.closest('.dmap-scene');
    downXY = { x: e.clientX, y: e.clientY };
    dragging = false;
  });
  window.addEventListener('pointermove', (e) => {
    if (!downId || !downScene) return;
    if (!dragging && Math.hypot(e.clientX - downXY.x, e.clientY - downXY.y) > 5) dragging = true;
    if (dragging) emit({ kind: 'central.dmap.place', id: downId, ...frac(downScene, e.clientX, e.clientY), persist: false });
  });
  window.addEventListener('pointerup', (e) => {
    if (downId && dragging && downScene) {
      emit({ kind: 'central.dmap.place', id: downId, ...frac(downScene, e.clientX, e.clientY), persist: true });
      justDragged = true;
      setTimeout(() => { justDragged = false; }, 0);
    }
    downId = null; dragging = false; downScene = null;
  });
  document.addEventListener('click', (e) => {
    if (justDragged && closest(e, '.dmap-marker')) {
      justDragged = false;
      e.stopPropagation();
      e.preventDefault();
    }
  }, true);
}

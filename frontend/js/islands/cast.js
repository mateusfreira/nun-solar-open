// Island for the TV pages (Sidebar → TV, the Cast control, the TV dashboard).
// register(on, emit): on(kind, fn) handles a message from Elm, emit({kind, ...}) answers it.
//
//   cast.place          → cast.placed {left}: where the Cast popover opens (beside the sidebar)
//   cast.photo.upload   {id, input}: shrink the chosen photo to TV size, PUT it to
//                       /api/cast/background → cast.photo.saving / .bad / .error / .done {background}
//   tv.photo.check      {id}: HEAD /tv/background; once a new photo has fully loaded →
//                       tv.photo {url | null}

// The TV page (tv.html): its own root sizing (tv.css), and a TV has no keyboard, so language
// and stillness come in the address (/tv?lang=pt-BR, ?motion=0). Runs before the app starts.
if (typeof window !== 'undefined' && window.NUNSOLAR_PAGE === 'tv') {
  document.documentElement.classList.add('tv');
  try {
    const params = new URLSearchParams(window.location.search);
    const lang = params.get('lang');
    if (lang === 'en' || lang === 'pt-BR') localStorage.setItem('nunsolar-locale', lang);
    if (params.get('motion') === '0') document.documentElement.classList.add('tv-still');
    const token = params.get('token');
    if (token) localStorage.setItem('nunsolar-token', token);
  } catch {
    /* storage blocked: the page still works with the defaults */
  }
}

/**
 * Makes a photo TV-sized before it is uploaded: fitted inside maxW × maxH and re-encoded as JPEG.
 * A phone photo goes from ~5 MB to a few hundred kB, and re-encoding drops what the camera wrote
 * into the file (such as where it was taken). Rejects when the browser cannot read it as an image.
 */
export async function shrinkPhoto(file, maxW = 1920, maxH = 1200, quality = 0.84) {
  const bitmap = await createImageBitmap(file, { imageOrientation: 'from-image' });
  try {
    const scale = Math.min(1, maxW / bitmap.width, maxH / bitmap.height);
    const canvas = document.createElement('canvas');
    canvas.width = Math.max(1, Math.round(bitmap.width * scale));
    canvas.height = Math.max(1, Math.round(bitmap.height * scale));
    const ctx = canvas.getContext('2d');
    if (!ctx) throw new Error('no 2d canvas');
    ctx.drawImage(bitmap, 0, 0, canvas.width, canvas.height);
    return await new Promise((resolve, reject) => {
      canvas.toBlob((blob) => (blob ? resolve(blob) : reject(new Error('could not encode the photo'))), 'image/jpeg', quality);
    });
  } finally {
    bitmap.close();
  }
}

const authHeaders = () => {
  try { const t = localStorage.getItem('nunsolar-token'); return t ? { Authorization: `Bearer ${t}` } : {}; } catch { return {}; }
};

export default function register(on, emit) {
  on('cast.place', () => {
    const rail = document.querySelector('.sidebar') || document.querySelector('[data-testid="cast-control"]');
    if (rail) emit({ kind: 'cast.placed', left: Math.round(rail.getBoundingClientRect().right) + 8 });
  });

  on('cast.photo.upload', async ({ id, input }) => {
    const file = input && input.files && input.files[0];
    if (input) input.value = '';
    if (!file) return;
    emit({ kind: 'cast.photo.saving', id });
    let photo;
    try { photo = await shrinkPhoto(file); } catch { emit({ kind: 'cast.photo.bad', id }); return; }
    try {
      const res = await fetch('/api/cast/background', { method: 'PUT', headers: { 'Content-Type': 'image/jpeg', ...authHeaders() }, body: photo });
      const data = await res.json().catch(() => ({}));
      if (!res.ok) throw new Error(data.error || `HTTP ${res.status}`);
      emit({ kind: 'cast.photo.done', id, background: data.background ?? null });
    } catch (err) {
      emit({ kind: 'cast.photo.error', id, error: err instanceof Error ? err.message : String(err) });
    }
  });

  // The TV dashboard's photo: asked again now and then, swapped in only once it has fully arrived.
  let current = '';
  on('tv.photo.check', async () => {
    try {
      const res = await fetch('/tv/background', { method: 'HEAD', cache: 'no-store' });
      const isImage = res.ok && (res.headers.get('content-type') || '').startsWith('image/');
      const version = isImage ? res.headers.get('etag') || res.headers.get('last-modified') || 'photo' : '';
      if (version === current) return;
      current = version;
      if (!version) { emit({ kind: 'tv.photo', url: null }); return; }
      const next = `/tv/background?v=${encodeURIComponent(version)}`;
      const img = new Image();
      img.onload = () => { if (current === version) emit({ kind: 'tv.photo', url: next }); };
      img.src = next;
    } catch {
      /* server away: keep the photo we have */
    }
  });

  // The TV's liveness socket (/ws): "connected" only once it has stayed open for 2 s, so a
  // server that accepts and drops every connection still counts as away.
  let liveOpen = false;
  on('tv.live.open', () => {
    if (liveOpen) return;
    liveOpen = true;
    const connect = () => {
      let confirm = null;
      let sock;
      try {
        const token = (() => { try { return localStorage.getItem('nunsolar-token'); } catch { return null; } })();
        sock = new WebSocket(`${location.protocol === 'https:' ? 'wss:' : 'ws:'}//${location.host}/ws${token ? `?token=${encodeURIComponent(token)}` : ''}`);
      } catch { setTimeout(connect, 3000); return; }
      sock.onopen = () => { confirm = setTimeout(() => emit({ kind: 'tv.live', connected: true }), 2000); };
      sock.onclose = () => {
        if (confirm) clearTimeout(confirm);
        emit({ kind: 'tv.live', connected: false });
        setTimeout(connect, 3000);
      };
      sock.onerror = () => { try { sock.close(); } catch { /* closed */ } };
    };
    connect();
  });
}

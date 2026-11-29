// Island for the devices pages. register(on, emit): on(kind, fn) handles a message from Elm,
// emit({kind, ...}) answers it.

/** Clipboard API needs a secure context; a plain-http LAN address falls back to a hidden textarea. */
async function copyText(text) {
  try {
    if (navigator.clipboard && window.isSecureContext) {
      await navigator.clipboard.writeText(text);
      return true;
    }
  } catch { /* fall through */ }
  try {
    const ta = document.createElement('textarea');
    ta.value = text;
    ta.setAttribute('readonly', '');
    ta.style.position = 'fixed';
    ta.style.opacity = '0';
    document.body.appendChild(ta);
    ta.select();
    const ok = document.execCommand('copy');
    document.body.removeChild(ta);
    return ok;
  } catch {
    return false;
  }
}

export default function register(on, emit) {
  // "Let your AI do it": copy the onboarding prompt.
  on('devices.copy', async ({ text }) => {
    const ok = await copyText(String(text ?? ''));
    emit({ kind: 'devices.copied', ok });
  });
}

// Island for the "Maintenance and warranty" section of a Library item.
//   maintenance.receipt {itemId, files, input, keep} → receiptRead {itemId, provider, fields} or receiptFailed {itemId, error};
//                                                      with keep, also receiptKept {itemId, documentId} once the file is a Library document
import { uploadOne } from './library.js';

/** Raw file body (no multipart): the server reads the purchase data with a model and saves nothing. */
function readReceipt(itemId, file) {
  return new Promise((resolve, reject) => {
    const q = new URLSearchParams({ filename: file.name });
    const xhr = new XMLHttpRequest();
    xhr.open('POST', `/api/maintenance/items/${encodeURIComponent(itemId)}/receipt?${q}`);
    xhr.setRequestHeader('Content-Type', file.type || 'application/octet-stream');
    xhr.onload = () => {
      let body = null;
      try { body = JSON.parse(xhr.responseText); } catch { /* not JSON */ }
      if (xhr.status >= 200 && xhr.status < 300 && body && body.fields) resolve(body);
      else reject(new Error((body && body.error) || `Reading failed: ${xhr.status}`));
    };
    xhr.onerror = () => reject(new Error('Reading failed: network error'));
    xhr.send(file);
  });
}

export default function register(on, emit) {
  on('maintenance.receipt', ({ itemId, files, input, keep }) => {
    const file = Array.from(files || [])[0];
    // Clear the file input so choosing the same file again fires a change.
    if (input && input.tagName === 'INPUT') { try { input.value = ''; } catch { /* ignore */ } }
    if (!file) {
      emit({ kind: 'maintenance.receiptFailed', itemId, error: 'No file chosen' });
      return;
    }
    readReceipt(itemId, file).then(
      (body) => emit({ kind: 'maintenance.receiptRead', itemId, provider: body.provider, fields: body.fields }),
      (err) => emit({ kind: 'maintenance.receiptFailed', itemId, error: err.message }),
    );
    // At the same time the file is kept as a document of the item. When that fails the read still counts.
    if (keep) {
      uploadOne(itemId, 'receipt', file, () => {}, file.name).then(
        (doc) => { if (doc && doc.id) emit({ kind: 'maintenance.receiptKept', itemId, documentId: doc.id }); },
        () => { /* ignored */ },
      );
    }
  });
}

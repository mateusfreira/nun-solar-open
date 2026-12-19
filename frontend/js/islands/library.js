// Island for the Offgrid Library page. register(on, emit): on(kind, fn) handles
// a message from Elm, emit({kind, ...}) answers it.
//   library.upload {itemId, docKind, files, input} → uploadStart / uploadProgress / uploadDone per file, then uploadsFinished
//   library.prompt {id, text, value}               → promptAnswer {id, value|null}

/** Raw file body (no multipart) with upload progress, like the original client. Without a title the server uses the file name. */
export function uploadOne(itemId, docKind, file, onProgress, title) {
  return new Promise((resolve, reject) => {
    const q = new URLSearchParams({ filename: file.name, kind: docKind || 'manual' });
    if (title) q.set('title', title);
    const xhr = new XMLHttpRequest();
    xhr.open('POST', `/api/library/items/${encodeURIComponent(itemId)}/documents?${q}`);
    xhr.setRequestHeader('Content-Type', file.type || 'application/octet-stream');
    xhr.upload.onprogress = (e) => { if (e.lengthComputable) onProgress(e.loaded / e.total); };
    xhr.onload = () => {
      let body = null;
      try { body = JSON.parse(xhr.responseText); } catch { /* not JSON */ }
      if (xhr.status >= 200 && xhr.status < 300) resolve(body);
      else reject(new Error((body && body.error) || `Upload failed: ${xhr.status}`));
    };
    xhr.onerror = () => reject(new Error('Upload failed: network error'));
    xhr.send(file);
  });
}

export default function register(on, emit) {
  on('library.upload', async ({ itemId, docKind, files, input }) => {
    const list = Array.from(files || []);
    // Clear the file input so choosing the same file again fires a change.
    if (input && input.tagName === 'INPUT') { try { input.value = ''; } catch { /* ignore */ } }
    for (const file of list) {
      emit({ kind: 'library.uploadStart', name: file.name });
      try {
        await uploadOne(itemId, docKind, file, (progress) => emit({ kind: 'library.uploadProgress', name: file.name, progress }));
        emit({ kind: 'library.uploadDone', name: file.name });
      } catch (err) {
        emit({ kind: 'library.uploadDone', name: file.name, error: err.message });
      }
    }
    emit({ kind: 'library.uploadsFinished' });
  });

  on('library.prompt', ({ id, text, value }) => {
    const answer = window.prompt(text, value);
    emit({ kind: 'library.promptAnswer', id, value: answer == null ? '' : answer });
  });
}

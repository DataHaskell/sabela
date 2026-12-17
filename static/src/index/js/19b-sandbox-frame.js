// ── Output frames via /sandbox-frame ──────────────────────────────
// An <iframe srcdoc> inherits the shell's hash-locked CSP (CSP3), which blocks
// every inline <script> a widget needs. /sandbox-frame is a same-origin page
// with its own header CSP; the output HTML is delivered over postMessage and
// document.write()n there (after a doctype, so body height is content height),
// so it keeps that CSP and stays opaque-origin.
const _sandboxFrames = new Map();
let _sandboxListenerWired = false;

function _onSandboxMessage(e) {
  const type = e.data && e.data.type;
  if (type !== 'sabelaFrameReady' && type !== 'sabelaFrameRendered') return;
  for (const [iframe, entry] of _sandboxFrames.entries()) {
    if (!iframe.isConnected || iframe._sandboxLoad !== entry.token) {
      _sandboxFrames.delete(iframe);
      continue;
    }
    const win = iframe.contentWindow;
    if (!win || e.source !== win) continue;
    if (type === 'sabelaFrameReady') {
      win.postMessage({ type: 'sabelaFrameDoc', html: entry.html }, '*');
    } else if (type === 'sabelaFrameRendered') {
      _sandboxFrames.delete(iframe);
      if (entry.onDone) entry.onDone();
    }
    return;
  }
}

function loadSandboxFrame(iframe, html, onDone) {
  if (!_sandboxListenerWired) {
    _sandboxListenerWired = true;
    window.addEventListener('message', _onSandboxMessage);
  }
  const token = (iframe._sandboxLoad = (iframe._sandboxLoad || 0) + 1);
  _sandboxFrames.set(iframe, { token, html, onDone });
  iframe.src = '/sandbox-frame';
}

// ── Widget postMessage bridge ─────────────────────────────────────
const _widgetDebounceTimers = new Map();
const _widgetPending = new Map();
const _widgetInFlight = new Set();
const _frameWindowCache = new WeakMap();
let _activeTextInput = null;
let _lastWidgetPostAt = 0;

function isWidgetTickActive() {
  return Date.now() - _lastWidgetPostAt < 1500;
}

function clearWidgetTimersForCell(cellId) {
  const prefix = cellId + ':';
  for (const [key, timer] of _widgetDebounceTimers.entries()) {
    if (key.startsWith(prefix)) {
      clearTimeout(timer);
      _widgetDebounceTimers.delete(key);
    }
  }
  for (const key of _widgetPending.keys()) {
    if (key.startsWith(prefix)) _widgetPending.delete(key);
  }
}

function flushWidgetUpdate(key) {
  _widgetDebounceTimers.delete(key);
  if (_widgetInFlight.has(key)) return;
  const next = _widgetPending.get(key);
  if (!next) return;
  _widgetPending.delete(key);
  _widgetInFlight.add(key);
  _lastWidgetPostAt = Date.now();
  fetch('/api/widget', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ wuCellId: next.cellId, wuName: next.name, wuValue: next.value }),
  })
    .catch(() => {})
    .finally(() => {
      _widgetInFlight.delete(key);
      if (_widgetPending.has(key)) {
        scheduleWidgetFlush(key, 40);
      }
    });
}

function scheduleWidgetFlush(key, delayMs) {
  if (_widgetDebounceTimers.has(key)) return;
  _widgetDebounceTimers.set(
    key,
    setTimeout(() => flushWidgetUpdate(key), delayMs)
  );
}

function registerOutputFrame(iframe, cellIdHint) {
  if (!iframe || !iframe.contentWindow) return;
  const isPreview = !!iframe.closest('#design-preview');
  const cell = !isPreview && iframe.closest('.cell[data-id]');
  const parsed = cell ? Number(cell.dataset.id) : Number(cellIdHint);
  const cellId = !isPreview && !Number.isNaN(parsed) ? parsed : null;
  _frameWindowCache.set(iframe.contentWindow, { cellId, iframe, isPreview });
}

function lookupFrameWindow(source) {
  if (!source) return null;
  const cached = _frameWindowCache.get(source);
  if (cached && cached.iframe && cached.iframe.isConnected && cached.iframe.contentWindow === source) {
    return cached;
  }
  const preview = document.querySelector('#design-preview iframe');
  if (preview && preview.contentWindow === source) {
    const info = { cellId: null, iframe: preview, isPreview: true };
    _frameWindowCache.set(source, info);
    return info;
  }
  const frames = document.querySelectorAll('.cell[data-id] .cell-output.mime-html iframe');
  for (const f of frames) {
    if (f.contentWindow === source) {
      const cell = f.closest('.cell[data-id]');
      const cellId = cell ? Number(cell.dataset.id) : null;
      const info = {
        cellId: cellId != null && !Number.isNaN(cellId) ? cellId : null,
        iframe: f,
        isPreview: false,
      };
      _frameWindowCache.set(source, info);
      return info;
    }
  }
  return null;
}

function cellIdForFrameWindow(source) {
  const info = lookupFrameWindow(source);
  return info && !info.isPreview ? info.cellId : null;
}

function isKnownOutputWindow(source) {
  return !!lookupFrameWindow(source);
}

// MDN postMessage security: verify both origin and source window so no
// cross-origin tab, popup, or opener can inject widget or frameQuery messages.
function isTrustedMessage(e) {
  if (!e || !e.source) return false;
  if (e.source === window) return e.origin === window.location.origin;
  if (e.origin !== window.location.origin && e.origin !== 'null') return false;
  return isKnownOutputWindow(e.source);
}

// Only called after isTrustedMessage(e) has verified e.source is a known output
// iframe. Opaque-origin sandboxed iframes (sandbox="allow-scripts") have
// e.origin === 'null' and require '*' as targetOrigin for postMessage replies.
function targetOriginForEvent(e) {
  if (e && e.origin === 'null') return '*';
  return e && e.origin ? e.origin : window.location.origin;
}

window.addEventListener('message', (e) => {
  if (!isTrustedMessage(e)) return;
  const d = e.data;
  if (!d || typeof d !== 'object') return;
  const info = lookupFrameWindow(e.source);
  const replyOrigin = targetOriginForEvent(e);
  if (d.type === 'widgetReady') {
    const cellId = info && !info.isPreview ? info.cellId : null;
    if (cellId != null && typeof dispatchWidgetUi === 'function') {
      dispatchWidgetUi(
        { type: 'WidgetReady', cellId, widgetId: d.widgetId, kind: d.kind },
        e.source,
        replyOrigin
      );
    }
    return;
  }
  if (d.type === 'widgetUiCommit') {
    const cellId = info && !info.isPreview ? info.cellId : null;
    if (cellId != null && typeof dispatchWidgetUi === 'function') {
      dispatchWidgetUi({
        type: 'WidgetUiCommit',
        cellId,
        widgetId: d.widgetId,
        kind: d.kind,
        state: d.state,
      });
    }
    return;
  }
  if (d.type === 'sabelaGrid' && d.themed) {
    markThemedOutput(e.source);
    return;
  }
  if (d.type === 'frameQuery') {
    if (!info || info.isPreview || info.cellId == null) return;
    relayFrameQuery(e.source, d, replyOrigin);
    return;
  }
  if (d.type === 'sabelaResize') {
    resizeOutputFrame(e.source, d.height);
    return;
  }
  if (d.type === 'sabelaExpand') {
    toggleOutputFullscreen(e.source, !!d.expanded);
    return;
  }
  if (d.type === 'sabelaOpenViz') {
    if (info && !info.isPreview && info.cellId != null) {
      if (typeof chartFromTable === 'function') chartFromTable(info.cellId);
      else if (typeof openDesigner === 'function') openDesigner(info.cellId);
    }
    return;
  }
  if (d.type === 'sabelaInsertCode') {
    if (info && !info.isPreview && info.cellId != null && typeof d.code === 'string' && d.code.trim()) {
      addCell(info.cellId, 'CodeCell', 'Haskell', d.code.trim());
    }
    return;
  }
  if (d.type === 'sabelaViz') {
    if (!info || info.isPreview || info.cellId == null) return;
    if (typeof noteVizSpec === 'function') noteVizSpec({ ...d, cellId: info.cellId });
    return;
  }
  if (d.type === 'widget') {
    const cellId = info && !info.isPreview ? info.cellId : null;
    if (cellId == null) return;
    if (typeof d.name !== 'string' || !d.name.length || d.name.length > 256) return;
    if (typeof d.value !== 'string') return;
    if (d.sel !== undefined) _activeTextInput = { cellId: String(cellId), sel: d.sel };
    _lastWidgetPostAt = Date.now();
    const key = cellId + ':' + d.name;
    _widgetPending.set(key, { cellId, name: d.name, value: d.value });
    if (d.sel !== undefined) {
      // Text inputs debounce slightly so rapid typing coalesces cleanly.
      clearTimeout(_widgetDebounceTimers.get(key));
      _widgetDebounceTimers.delete(key);
      scheduleWidgetFlush(key, 180);
    } else {
      scheduleWidgetFlush(key, 50);
    }
  }
});

// A grid that adopted the notebook palette paints its own surface, so the card
// behind it would show as a ring. Matched by window, since a sandboxed frame
// gives no other handle on which output spoke.
function markThemedOutput(source) {
  const info = lookupFrameWindow(source);
  if (info && info.iframe && info.iframe.parentElement) {
    info.iframe.parentElement.classList.add('themed');
  }
}

function toggleOutputFullscreen(source, expanded) {
  const info = lookupFrameWindow(source);
  const out = info && info.iframe && info.iframe.closest('.cell-output');
  if (!out) return;
  out.classList.toggle('output-fullscreen', expanded);
}

document.addEventListener('keydown', (e) => {
  if (e.key !== 'Escape') return;
  const open = document.querySelector('.cell-output.output-fullscreen');
  if (open) open.classList.remove('output-fullscreen');
});

// A chart that drew after its frame was sized asks for the room it needs.
function resizeOutputFrame(source, height) {
  if (typeof height !== 'number') return;
  const info = lookupFrameWindow(source);
  if (info && info.iframe) {
    const next = Math.max(40, Math.ceil(height) + 4) + 'px';
    if (info.iframe.style.height !== next) info.iframe.style.height = next;
  }
}

// A table's expression box asks the kernel to re-shape its frame; the reply
// goes back to the frame that asked, matched by the id it chose.
function relayFrameQuery(source, d, replyOrigin) {
  fetch('/api/frame/query', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({
      fqSlot: d.slot,
      fqExpr: d.expr,
      fqQuery: d.query || null,
      fqCols: d.cols || null,
      fqTypes: d.types || null,
    }),
  })
    .then(async (r) => (r.ok ? r.json() : { fqOutputs: [], fqError: await r.text() }))
    .catch((err) => ({ fqOutputs: [], fqError: String(err) }))
    .then((res) => {
      try {
        source.postMessage(
          { type: 'frameResult', id: d.id, outputs: res.fqOutputs, error: res.fqError },
          replyOrigin || window.location.origin
        );
      } catch (_e) {
        /* the output was re-rendered meanwhile */
      }
    });
}

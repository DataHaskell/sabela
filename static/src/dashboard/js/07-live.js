// ── SSE (live mode only) ─────────────────────────────────────────
function connectSSE() {
  const evtSource = new EventSource('/api/events');
  evtSource.onmessage = (e) => {
    let ev;
    try {
      ev = JSON.parse(e.data);
    } catch {
      return;
    }
    switch (ev.type) {
      case 'cellUpdating':
        if (!isDashWidgetTickActive()) showStatus('Running...', true);
        break;
      case 'cellResult':
        updateDashboardCell(ev.cellId, ev.outputs || [], ev.error);
        break;
      case 'widget':
        document
          .querySelectorAll(`[data-cell-id="${ev.cellId}"] iframe`)
          .forEach((f) => {
            try {
              f.contentWindow.postMessage(
                { type: 'widgetUpdate', name: ev.name, value: ev.value },
                '*'
              );
            } catch (_e) {
              /* iframe not ready */
            }
          });
        break;
      case 'executionDone':
        hideStatus();
        break;
      case 'sessionStatus':
        if (ev.state === 'ready') hideStatus();
        else showStatus(ev.message, true);
        break;
      case 'kernelError':
        showStatus(ev.message, false);
        break;
    }
  };
  evtSource.onerror = () => {
    showStatus('Disconnected', false);
  };
}

// ── Update a cell in the dashboard (in-place reconciliation) ───────
function updateDashboardCell(cellId, outputs, error) {
  if (!notebookData) return;
  const cell = (notebookData.nbCells || []).find((c) => c.cellId === cellId);
  if (!cell) return;

  cell.cellOutputs = outputs;
  cell.cellError = error || null;

  const main = document.getElementById('main-content');
  if (cell.cellType === 'ProseCell') {
    main.querySelectorAll(`[data-cell-id="${cellId}"]`).forEach((el) => el.remove());
    renderCellOutputs(main, cell, nextCellAnchor(main, cell));
    return;
  }

  const anchor = nextCellAnchor(main, cell);
  const existingCards = Array.from(
    main.querySelectorAll(`.dash-widget[data-cell-id="${cellId}"], .dash-output[data-cell-id="${cellId}"]`)
  );
  const merged = mergeHtmlOutputs(outputs || []).filter((o) => o.oiOutput && o.oiOutput.trim());

  for (let i = 0; i < merged.length; i++) {
    const o = merged[i];
    const isWidget = classifyOutput(o) === 'widget';
    const wantClass = isWidget ? 'dash-widget' : 'dash-output';
    let card = existingCards[i];
    if (card && card.className === wantClass && card._mime === o.oiMime && card._rendered === o.oiOutput) {
      continue;
    }
    if (!card) {
      card = document.createElement('div');
      card.className = wantClass;
      card.dataset.cellId = cellId;
      main.insertBefore(card, anchor);
    } else if (card.className !== wantClass || card._mime !== o.oiMime) {
      card.innerHTML = '';
      card.className = wantClass;
    } else if (o.oiMime !== 'text/html') {
      card.innerHTML = '';
    }
    card._mime = o.oiMime;
    card._rendered = o.oiOutput;
    if (isWidget) {
      renderWidgetOutput(card, o, cellId);
    } else {
      renderOutput(card, o.oiOutput, o.oiMime);
    }
  }
  for (let j = merged.length; j < existingCards.length; j++) {
    existingCards[j].remove();
  }

  const errText = error && error.trim() ? error : null;
  let errEl = main.querySelector(`.dash-error[data-cell-id="${cellId}"]`);
  if (errText) {
    if (!errEl) {
      errEl = document.createElement('div');
      errEl.className = 'dash-error';
      errEl.dataset.cellId = cellId;
      main.insertBefore(errEl, anchor);
    }
    if (errEl.textContent !== errText) errEl.textContent = errText;
  } else if (errEl) {
    errEl.remove();
  }
}

function nextCellAnchor(main, cell) {
  const cells = notebookData.nbCells || [];
  const cellIndex = cells.indexOf(cell);
  for (let j = cellIndex + 1; j < cells.length; j++) {
    const nextNode = main.querySelector(`[data-cell-id="${cells[j].cellId}"]`);
    if (nextNode) return nextNode;
  }
  return null;
}

// ── Widget postMessage bridge (live mode) ────────────────────────
const _widgetTimers = new Map();
const _widgetPending = new Map();
const _widgetInFlight = new Set();
let _lastDashWidgetPostAt = 0;

function isDashWidgetTickActive() {
  return Date.now() - _lastDashWidgetPostAt < 1500;
}

function flushDashWidget(key) {
  _widgetTimers.delete(key);
  if (_widgetInFlight.has(key)) return;
  const next = _widgetPending.get(key);
  if (!next) return;
  _widgetPending.delete(key);
  _widgetInFlight.add(key);
  _lastDashWidgetPostAt = Date.now();
  fetch('/api/widget', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ wuCellId: next.cellId, wuName: next.name, wuValue: next.value }),
  })
    .catch(() => {})
    .finally(() => {
      _widgetInFlight.delete(key);
      if (_widgetPending.has(key)) scheduleDashWidget(key, 40);
    });
}

function scheduleDashWidget(key, delayMs) {
  if (_widgetTimers.has(key)) return;
  _widgetTimers.set(key, setTimeout(() => flushDashWidget(key), delayMs));
}

function dashCellIdForFrame(source) {
  const frames = document.querySelectorAll('iframe');
  for (let i = 0; i < frames.length; i++) {
    if (frames[i].contentWindow === source) {
      const host = frames[i].closest('[data-cell-id]');
      if (host) {
        const parsed = Number(host.dataset.cellId);
        if (!Number.isNaN(parsed)) return parsed;
      }
    }
  }
  return null;
}

window.addEventListener('message', (e) => {
  if (isStatic || !isTrustedChildFrame(e)) return;
  const d = e.data;
  if (d && d.type === 'widget') {
    if (typeof d.name !== 'string' || !d.name.length || d.name.length > 256) return;
    if (typeof d.value !== 'string') return;
    const cellId = d.cellId || dashCellIdForFrame(e.source);
    if (cellId == null) return;
    _lastDashWidgetPostAt = Date.now();
    const key = cellId + ':' + d.name;
    _widgetPending.set(key, { cellId, name: d.name, value: d.value });
    scheduleDashWidget(key, d.sel !== undefined ? 180 : 50);
  }
});

// ── Status indicator ─────────────────────────────────────────────
function showStatus(msg, running) {
  const el = document.getElementById('status-indicator');
  el.textContent = msg;
  el.className = 'dash-status visible' + (running ? ' running' : '');
}
function hideStatus() {
  document.getElementById('status-indicator').className = 'dash-status';
}

// ── Export button (live mode) ────────────────────────────────────
function exportDashboard() {
  window.open(
    renderMode === 'notebook' ? '/api/export/notebook' : '/api/export/dashboard',
    '_blank'
  );
}

// ── Title formatting ─────────────────────────────────────────────
function formatTitle(path) {
  if (!path) return 'Dashboard';
  const name = path
    .split('/')
    .pop()
    .replace(/\.[^/.]+$/, '');
  return name.charAt(0).toUpperCase() + name.slice(1);
}

// ── Go ───────────────────────────────────────────────────────────
init();

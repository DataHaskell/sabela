// ── Kernel state: what the kernel is doing, and what is out of date ──
// The transport dot means "the event stream is open" and stays green while the
// kernel is dead. Everything here is about the kernel itself.

let kernelEpoch = null;
let staleCellIds = new Set();
let runMode = 'reactive';
let sseConnected = false;
let lastKernelState = null;
let lastRunFailed = false;
let activeRunningCount = 0;
const cellRunStart = new Map();
const cellTimings = new Map();
const kernelLog = [];

const KERNEL_CHIP_LABELS = {
  cold: 'Start session',
  idle: 'Ready',
  executing: 'Running…',
  building: 'Starting session…',
  failed: 'Execution failed',
};

function setSseConnected(connected) {
  sseConnected = !!connected;
  renderKernelChip(lastKernelState);
}

function setLastRunFailed(failed) {
  lastRunFailed = !!failed;
  renderKernelChip(lastKernelState);
}

function noteCellRunStart(cellId) {
  cellRunStart.set(cellId, performance.now());
  lastRunFailed = false;
  activeRunningCount = document.querySelectorAll('.cell.code.running').length || 1;
  renderKernelChip(lastKernelState);
}

function noteCellRunDone(cellId, hasError) {
  const t0 = cellRunStart.get(cellId);
  if (t0 != null) {
    cellRunStart.delete(cellId);
    const ms = Math.max(1, Math.round(performance.now() - t0));
    cellTimings.set(cellId, ms);
    paintCellTiming(cellId, ms);
  }
  if (hasError) lastRunFailed = true;
  activeRunningCount = document.querySelectorAll('.cell.code.running').length;
  renderKernelChip(lastKernelState);
}

function formatDurationMs(ms) {
  if (ms < 1000) return ms + ' ms';
  return (ms / 1000).toFixed(ms < 10000 ? 1 : 0) + ' s';
}

function paintCellTiming(cellId, ms) {
  const foot = document.querySelector(`.cell[data-id="${cellId}"] .cell-foot`);
  if (!foot) return;
  let el = foot.querySelector('.cell-timing');
  if (!el) {
    el = document.createElement('span');
    el.className = 'cell-timing';
    foot.appendChild(el);
  }
  el.textContent = formatDurationMs(ms);
  el.title = 'Last execution time: ' + formatDurationMs(ms);
}

function renderKernelChip(state) {
  if (state !== undefined) lastKernelState = state;
  const chip = document.getElementById('kernel-chip');
  if (!chip) return;
  const label = document.getElementById('kernel-chip-label');
  const dot = document.getElementById('sse-dot');
  if (!sseConnected) {
    chip.className = 'kernel-chip offline';
    if (dot) dot.classList.remove('connected');
    if (label) label.textContent = 'Offline';
    chip.title = 'Disconnected from server — click to view session log';
    return;
  }
  const rawTag = (lastKernelState && lastKernelState.state) || 'cold';
  const tag = rawTag === 'idle' && lastRunFailed ? 'failed' : rawTag;
  let text = KERNEL_CHIP_LABELS[tag] || tag;
  if (tag === 'executing' && activeRunningCount > 0) {
    const total = document.querySelectorAll('.cell.code').length;
    text = total > 1 ? `Running (${activeRunningCount} of ${total})` : 'Running…';
  }
  chip.className = 'kernel-chip ' + tag;
  if (dot) dot.classList.toggle('connected', tag !== 'cold');
  if (label) label.textContent = text;
  chip.title =
    tag === 'cold'
      ? 'No active session yet — click Run all or any cell to start, or click here for the session log'
      : 'Session: ' + text + ' — click to view session log';
  paintResultFreshness();
}

function paintResultFreshness() {
  const isCold = !lastKernelState || lastKernelState.state === 'cold';
  document.querySelectorAll('.cell.code[data-id]').forEach((el) => {
    const id = parseInt(el.dataset.id, 10);
    const hasOut = !!el.querySelector('.cell-output');
    const isStale = staleCellIds.has(id);
    const showSaved = hasOut && isCold && !isStale;
    const foot = el.querySelector('.cell-foot');
    if (!foot) return;
    let badge = foot.querySelector('.cell-freshness');
    if (isStale || showSaved) {
      if (!badge) {
        badge = document.createElement('span');
        badge.className = 'cell-freshness';
        foot.appendChild(badge);
      }
      badge.className = 'cell-freshness ' + (isStale ? 'is-stale' : 'is-saved');
      badge.textContent = isStale ? 'Needs rerun' : 'Saved result';
      badge.title = isStale
        ? 'An input changed — run this cell or click Run all to update'
        : 'Output loaded from a previous session — start the session to recompute';
    } else if (badge) {
      badge.remove();
    }
  });
}

function applyKernelStatus(status) {
  if (!status) return;
  renderKernelChip(status.state);
  if (typeof reconcileBuildModal === 'function') reconcileBuildModal(status);
  if (status.runMode) applyRunMode(status.runMode);
}

// Level-triggered resync fallback (SSE pushes kernelSnapshot on connect and transitions).
async function refreshKernelState() {
  try {
    const status = await api('GET', 'kernel');
    applyKernelStatus(status);
  } catch (_e) {
    /* leave the chip showing its last known value */
  }
}

function applyRunMode(mode) {
  runMode = mode;
  const btn = document.getElementById('btn-run-mode');
  if (btn) {
    btn.classList.toggle('deferred', mode === 'deferred');
    btn.setAttribute('aria-pressed', mode === 'reactive' ? 'true' : 'false');
    btn.title =
      mode === 'deferred'
        ? 'Manual run: edits mark dependent cells as needing rerun. Click to enable Auto-run.'
        : 'Automatically rerun dependent cells when their inputs change (reactive execution).';
  }
  const lbl = document.getElementById('run-mode-label');
  if (lbl) lbl.textContent = mode === 'deferred' ? 'Manual run' : 'Auto-run';
  const sb = document.getElementById('sb-runmode');
  if (sb) {
    sb.textContent = mode === 'deferred' ? 'manual' : 'auto-run';
    sb.classList.toggle('deferred', mode === 'deferred');
  }
  paintRunAllLabel();
}

// In deferred mode the Run All button doubles as the drain, so its label
// carries the size of the pending set.
function paintRunAllLabel() {
  const label = document.getElementById('run-all-label');
  if (!label) return;
  const n = staleCellIds.size;
  label.textContent = runMode === 'deferred' && n > 0 ? 'Run ' + n + ' stale' : 'Run all';
}

// The restart notice is worth showing only while cells are actually out of
// date: it goes up when a new kernel leaves some stale, and comes down by
// itself as soon as anything runs against that kernel or nothing is stale.
function applyNotebookState(epoch, staleIds) {
  const restarted = kernelEpoch !== null && epoch !== kernelEpoch;
  kernelEpoch = epoch;
  staleCellIds = new Set(staleIds || []);
  paintStaleCells();
  if (staleCellIds.size === 0) hideEpochBanner();
  else if (restarted) showEpochBanner(staleCellIds.size);
}

// Staleness is server-computed: it depends on the dependency graph, which the
// browser does not have.
function paintStaleCells() {
  document.querySelectorAll('.cell.code[data-id]').forEach((el) => {
    const id = parseInt(el.dataset.id, 10);
    el.classList.toggle('stale', staleCellIds.has(id));
  });
  paintResultFreshness();
  paintRunAllLabel();
}

function showEpochBanner(staleCount) {
  let banner = document.getElementById('epoch-banner');
  if (!banner) {
    banner = document.createElement('div');
    banner.id = 'epoch-banner';
    banner.className = 'notebook-banner info';
    banner.innerHTML =
      '<span id="epoch-banner-text"></span>' +
      '<button data-action="restart-run-all">Run all</button>' +
      '<button data-action="hide-epoch-banner">Dismiss</button>';
    bannerStrip().appendChild(banner);
  }
  const cells = staleCount === 1 ? '1 cell' : staleCount + ' cells';
  document.getElementById('epoch-banner-text').textContent =
    (restartReason || 'The kernel restarted') +
    '. Results below are from before it did: Run all to bring them up to date (' +
    cells +
    ').';
  restartReason = null;
  raiseBanner(banner);
}

function hideEpochBanner() {
  const banner = document.getElementById('epoch-banner');
  if (banner) banner.style.display = 'none';
}

// ── Kernel event log ──────────────────────────────────────────────
// Every kernel event is already on the bus; keeping them is what makes this
// class of bug diagnosable after the fact.
function recordKernelEvent(kind, text) {
  kernelLog.push({ at: new Date().toLocaleTimeString(), kind, text });
  if (kernelLog.length > 500) kernelLog.shift();
  const body = document.getElementById('kernel-log-body');
  if (body && document.getElementById('kernel-log').style.display !== 'none') renderKernelLog();
}

function renderKernelLog() {
  const body = document.getElementById('kernel-log-body');
  if (!body) return;
  body.innerHTML = '';
  kernelLog.forEach((e) => {
    const row = document.createElement('div');
    row.className = 'kernel-log-row ' + e.kind;
    row.textContent = `${e.at}  ${e.kind}  ${e.text}`;
    body.appendChild(row);
  });
  body.scrollTop = body.scrollHeight;
}

function toggleKernelLog() {
  const panel = document.getElementById('kernel-log');
  if (!panel) return;
  const open = panel.style.display !== 'none';
  panel.style.display = open ? 'none' : 'flex';
  if (!open) renderKernelLog();
}

const editors = {}; // cellId → CodeMirror instance
const cellErrors = {}; // cellId → [CellError]
const cellWarnings = {}; // cellId → [CellError] (non-fatal diagnostics)
const collapsedCells = new Set(); // cellId → collapsed
const collapsedOutputs = new Set(); // cellId → output collapsed
const codeShown = new Set(); // chart cellIds whose Haskell is unfolded
const cacheStatus = {}; // cellId → {status, detail} from the persistent cell cache
let chatFocus = null; // {cellId, kind} the next chat message is about
const vizSpecs = new Map(); // cellId → {spec, cols, types} of a mounted chart
const vizLastSource = new Map(); // cellId → source the Design panel last wrote
let designer = {
  cellId: null,
  afterId: null,
  spec: null,
  source: null,
  armed: null,
  timer: null,
  blocked: false,
  ownership: null,
  message: '',
  sources: [],
  columns: [],
};
let notebook = null;
let evtSource = null;
let activeTab = 'info';
let didIntroReveal = false; // stagger the cell reveal once, on first paint only
let examples = [];
let unsavedChanges = false;
// Per-cell "locally edited since last render/save" flag. Only cells with
// their id set here have their local CM value preserved across re-renders;
// clean cells let the server-supplied content win, so AI-driven edits to
// cells the user didn't touch show up immediately.
const dirtyCells = new Set();
const AUTOSAVE_INTERVAL_MS = 10000;

// Set the open tab's header breadcrumb (e.g. "examples / ds_1000.md") and
// mirror it into the status bar using safe text nodes only.
function setToolbarTitle(title) {
  const el = document.getElementById('toolbar-title');
  const raw = title || 'Untitled';
  el.textContent = '';
  el.title = raw;
  const parts = raw.split('/').filter(Boolean);
  if (parts.length > 1) {
    const dir = document.createElement('span');
    dir.className = 'crumb-dir';
    dir.textContent = parts.slice(0, -1).join(' / ') + ' / ';
    const file = document.createElement('span');
    file.className = 'crumb-file';
    file.textContent = parts[parts.length - 1];
    el.append(dir, file);
  } else {
    el.textContent = raw;
  }
  const sb = document.getElementById('sb-file-name');
  if (sb) sb.textContent = raw;
}

// Keep ?open=<path> in the URL and the browser tab title in sync with the
// open notebook so links and reloads target the same kernel/file.
function syncNotebookUrl(path, push) {
  const clean = path && path !== 'Untitled' ? path : '';
  document.title = clean ? clean + ' — Sabela' : 'Sabela';
  try {
    const url = new URL(location.href);
    const current = url.searchParams.get('open') || '';
    if (current === clean) return;
    if (clean) url.searchParams.set('open', clean);
    else url.searchParams.delete('open');
    const next = url.pathname + url.search + url.hash;
    if (push) history.pushState({ open: clean }, '', next);
    else history.replaceState({ open: clean }, '', next);
  } catch (_e) {}
}

// Status bar readouts: the focused editor's caret and the notebook's size.
function updateCursorStatus(cm) {
  const el = document.getElementById('sb-pos');
  if (!el || !cm) return;
  const c = cm.getCursor();
  el.textContent = `line ${c.line + 1} : col ${c.ch + 1}`;
  const cellEl = cm.getWrapperElement().closest('.cell');
  const total = notebook ? notebook.nbCells.length : 0;
  if (cellEl && cellEl.dataset.num && total) setCellCountStatus(total, Number(cellEl.dataset.num));
}
function setCellCountStatus(n, current) {
  const el = document.getElementById('sb-cells');
  if (!el) return;
  if (current) el.textContent = `Cell ${current} of ${n}`;
  else el.textContent = n === 1 ? '1 cell' : `${n} cells`;
}
let restartReason = null; // why the next kernel restart happens, when the page caused it
let reuseForm = null; // the saved-chart form's state while it is open in the Visualize panel
let joinForm = null; // the join form's state while it is open in the Visualize panel

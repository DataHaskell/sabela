// ── Design panel: the header, and what keeps the flow legible ────
// The panel's title and its "new chart" way out, the notes that say what the
// panel just did to the notebook, and the checks that stop a chart carrying
// one table's columns onto another.

function renderDesignHeader() {
  const h = document.createElement('div');
  h.className = 'design-head';
  const title = document.createElement('span');
  title.className = 'design-title';
  const cell =
    designer.cellId == null
      ? null
      : notebook && notebook.nbCells.find((c) => c.cellId === designer.cellId);
  title.textContent = designer.cellId == null ? 'New chart' : cell ? vizTitleOf(cell) : 'Chart';
  h.appendChild(title);
  if (designer.cellId != null) {
    const fresh = newChartButton();
    const edit = designButton('Code', () => jumpToCode(designer.cellId));
    edit.title = 'Show the Haskell behind this chart';
    const ask = designButton('Ask AI', () => askAiAbout(designer.cellId));
    h.append(fresh, edit, ask);
  }
  return h;
}

function designButton(label, onClick, cls) {
  const b = document.createElement('button');
  b.className = 'design-btn' + (cls ? ' ' + cls : '');
  b.textContent = label;
  b.onclick = onClick;
  return b;
}

// Shown above the list of tables when the panel is editing a chart: picking
// one changes this chart, which is not what "another chart" means.
function renderRepointHint() {
  const box = document.createElement('div');
  box.className = 'design-hint repoint-hint';
  box.textContent =
    'Picking a table here changes what this chart draws. To keep it and chart something else, ';
  const fresh = document.createElement('a');
  fresh.href = '#';
  fresh.textContent = 'start a new chart';
  fresh.onclick = (e) => {
    e.preventDefault();
    goNewChart();
  };
  box.append(fresh, '.');
  return box;
}

// Every column a spec draws, across its shelves.
function specFields(spec) {
  const out = [];
  for (const key of ['x', 'y', 'color', 'size', 'shape', 'opacity', 'theta', 'row', 'column'])
    if (spec[key] && spec[key].field) out.push(spec[key].field);
  for (const t of Array.isArray(spec.tooltip) ? spec.tooltip : []) if (t.field) out.push(t.field);
  return out.filter((f) => f !== '*');
}

// Does this table have every column the chart draws? Unknown columns (an
// empty list) pass: there is nothing to check against yet.
function specFitsColumns(spec, columns) {
  if (!columns || !columns.length) return true;
  const names = new Set(columns.map((c) => c.name));
  return specFields(spec).every((f) => names.has(f));
}

/* The source's cell may still be running when it is chosen. Wait reactively
for SSE cellResult / executionDone / ready events, with a bounded fallback
timer in case an SSE event raced with the initial fetchBindingColumns call. */
function designerAwaitColumns(src) {
  if (designer.awaiting && designer.awaiting.timer) clearTimeout(designer.awaiting.timer);
  const wait = { src, inFlight: false, tries: 0, timer: null };
  designer.awaiting = wait;
  const scheduleRetry = () => {
    if (designer.awaiting !== wait || designer.source !== src || wait.tries >= 30) return;
    wait.timer = setTimeout(() => {
      wait.timer = null;
      wait.tries++;
      designerCheckAwaitingColumns().then(() => {
        if (designer.awaiting === wait) scheduleRetry();
      });
    }, 1200);
  };
  scheduleRetry();
}

async function designerCheckAwaitingColumns() {
  const wait = designer.awaiting;
  if (!wait || wait.inFlight || designer.source !== wait.src) return;
  if (designer.columns && designer.columns.length) {
    if (wait.timer) clearTimeout(wait.timer);
    designer.awaiting = null;
    return;
  }
  wait.inFlight = true;
  const cols = await fetchBindingColumns(wait.src.ref);
  wait.inFlight = false;
  if (designer.awaiting !== wait || designer.source !== wait.src) return;
  if (!cols.length) return;
  if (wait.timer) clearTimeout(wait.timer);
  designer.awaiting = null;
  designer.columns = cols;
  wait.src.columns = cols;
  if (!specFields(designer.spec || {}).length || !specFitsColumns(designer.spec, cols)) {
    designer.spec = defaultSpecFor(wait.src, designer.markAsked);
    designer.auto = new Set(SHELF_KEYS);
  }
  fitScatterAxes(designer.spec);
  renderDesigner();
  scheduleApply(0);
}

function designerOnKernelProgress() {
  if (designer.awaiting) designerCheckAwaitingColumns();
  if (reuseForm && reuseForm.pending && typeof reuseLoadColumns === 'function') reuseLoadColumns();
}

function flowLink(text, cellId) {
  const a = document.createElement('a');
  a.href = '#';
  a.textContent = text;
  a.onclick = (e) => {
    e.preventDefault();
    jumpToCode(cellId);
  };
  return a;
}

// What the panel did to the notebook on the user's behalf, and what it is
// waiting on when the chart controls are not up yet.
function renderFlowNotes() {
  const waiting = designer.source && !designer.columns.length && !designer.pickingSource;
  if (!designer.note && !waiting) return null;
  const box = document.createElement('div');
  box.className = 'design-flow';
  if (designer.note) {
    const n = document.createElement('div');
    n.className = 'design-hint';
    n.append(designer.note.text + ' — ', flowLink('show cell', designer.note.cellId), '.');
    if (designer.note.action)
      n.append(' ', designButton(designer.note.action[0], designer.note.action[1]));
    box.appendChild(n);
  }
  if (waiting) {
    const w = document.createElement('div');
    w.className = 'design-hint flow-wait';
    w.textContent =
      'Reading the columns of ' +
      designer.source.label +
      '… The chart controls appear once its cell has run. If that cell shows an error, fix it and choose the table again.';
    box.appendChild(w);
  }
  return box;
}

// The list also carries the frame's row count, and, when `keys` are given,
// how many different combinations of those columns it holds.
async function fetchBindingColumns(ref, keys) {
  if (!/^[a-z_][\w']*$/.test(ref || '')) return [];
  const q = (keys || []).map((k) => '&key=' + encodeURIComponent(k)).join('');
  try {
    const r = await api('GET', 'viz/columns?binding=' + encodeURIComponent(ref) + q);
    if (r.vcError || !r.vcCols.length) return [];
    const cols = vizColumns(r.vcCols, r.vcTypes, null, r.vcDistinct ? r : null);
    cols.rows = r.vcRows;
    cols.sampled = r.vcSampled;
    cols.keyDistinct = r.vcKeyDistinct;
    return cols;
  } catch (_e) {
    return [];
  }
}

function lastCellId() {
  const cells = (notebook && notebook.nbCells) || [];
  return cells.length ? cells[cells.length - 1].cellId : -1;
}

function cellNumberOf(cellId) {
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  return el && el.dataset.num ? el.dataset.num : String(cellId);
}

// A result landed for the bound cell: columns if none were known yet, and a
// fresh verdict. The chart's own rows only carry the columns it uses, so a
// fuller list, once learned, is kept.
function designerOnCellResult(cellId) {
  if (designer.cellId !== cellId) return;
  const known = vizSpecs.get(cellId);
  if (known && !designer.columns.length) designer.columns = vizColumns(known.cols, known.types);
  renderDesigner();
  if (designer.source && designer.source.ref)
    fetchBindingColumns(designer.source.ref).then((full) => {
      if (!full.length || designer.cellId !== cellId) return;
      designer.columns = full;
      designer.source.columns = full;
      renderDesigner();
    });
}

// The kernel knows every column of a frame binding, typed or not.

// The one way to a new chart, wherever the panel is.
function newChartButton() {
  const b = designButton('＋ New chart', () => goNewChart());
  b.title = 'Keep what is here and start another chart: of this table or any other';
  return b;
}

/* Leave what the panel is on and show the list of tables and chart
components to start a chart from. The chart just left is remembered, so that
choosing its table again offers the same rows. */
async function goNewChart() {
  const src = designer.source;
  const from =
    src && parseChartData(src.ref) && (src.filters || []).length
      ? { ref: src.ref, filters: src.filters.map((f) => Object.assign({}, f)) }
      : null;
  const after =
    reuseForm && reuseForm.cellId != null
      ? reuseForm.cellId
      : designer.cellId != null
        ? designer.cellId
        : lastCellId();
  reuseForm = null;
  joinForm = null;
  await openDesigner(null, { afterId: after, mark: 'bar' });
  designer.cameFrom = from;
  renderDesigner();
}

// A table picked for a new chart: with the rows of the chart just left, if
// it is that chart's table.
function withCameFromRows(src) {
  const from = designer.cameFrom;
  designer.cameFrom = null;
  if (!from || src.kind !== 'binding' || src.ref !== from.ref || (src.filters || []).length)
    return src;
  designer.note = {
    text:
      'Same rows as the chart you came from (' + from.filters.map(filterSummary).join('; ') + ')',
    cellId: designer.afterId,
    action: ['Use all rows', () => setFilters([], 'Removed the filters')],
  };
  return Object.assign({}, src, { filters: from.filters });
}

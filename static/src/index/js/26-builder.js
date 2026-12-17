// ── The Design panel ─────────────────────────────────────────────
// Builds a chart spec from a data source and shelves, asks the server for
// the canonical Haskell, and writes it to the cell; the reactive run is the
// preview. The cell stays the source of truth: a hand edit shows a notice,
// and the panel offers a fresh cell instead of overwriting the user's work.

const DESIGN_APPLY_DELAY = 400;

// Open for an existing cell, or (cellId null) for a chart to be inserted
// after `opts.afterId` once a source is chosen.
async function openDesigner(cellId, opts) {
  opts = opts || {};
  if (typeof dispatchPanel === 'function') {
    dispatchPanel(
      { type: 'OpenDesign', cellId, afterId: opts.afterId == null ? lastCellId() : opts.afterId },
      { skipCommands: true }
    );
  } else {
    reuseForm = null;
  }
  if (cellId != null && (await openReuseForCell(cellId))) return;
  clearTimeout(designer.timer);
  designer = {
    cellId: cellId == null ? null : cellId,
    afterId: opts.afterId == null ? lastCellId() : opts.afterId,
    spec: null,
    source: null,
    armed: null,
    timer: null,
    blocked: false,
    ownership: null,
    message: '',
    sources: [],
    columns: [],
    pickingSource: false,
    note: null,
    auto: new Set(),
    markAsked: null,
    // Opened to make or edit a chart, as opposed to the tab just being shown.
    asked: true,
  };
  document.querySelectorAll('.cell.designing').forEach((c) => c.classList.remove('designing'));
  if (cellId != null) {
    const el = document.querySelector(`.cell[data-id="${cellId}"]`);
    if (el) el.classList.add('designing');
    const known = vizSpecs.get(cellId) || specFromOutputDom(cellId);
    if (known) {
      designer.spec = JSON.parse(JSON.stringify(known.spec || {}));
      designer.columns = vizColumns(known.cols, known.types);
      const expr = chartDataExprOf(cellId);
      const data = parseChartData(expr);
      if (data)
        designer.source = {
          kind: 'binding',
          ref: data.base,
          label: data.base,
          columns: designer.columns,
          filters: data.filters,
        };
      else if (expr)
        designer.source = { kind: 'binding', ref: expr, label: expr, columns: designer.columns };
    }
    if (opts.mark && designer.spec) designer.spec.mark = opts.mark;
  }
  // A chart started from "New chart" has no type asked for, so the table
  // decides (a line over time, bars otherwise).
  designer.markAsked = cellId == null && !opts.explicitMark ? null : opts.mark || null;
  if (!designer.spec && opts.mark) designer.spec = { mark: opts.mark };
  const panel = document.getElementById('right-panel');
  if (panel.classList.contains('collapsed')) panel.classList.remove('collapsed');
  switchTab('design');
  renderDesigner();
  await designerRefreshSources();
  if (designer.source && designer.source.ref) {
    const full = await fetchBindingColumns(designer.source.ref);
    if (full.length) {
      designer.columns = full;
      designer.source.columns = full;
      renderDesigner();
    }
  }
  if (cellId != null) {
    const opened = notebook && notebook.nbCells.find((c) => c.cellId === cellId);
    if (opened) vizLastSource.set(cellId, opened.cellSource);
    designerCheckOwnership();
  }
}

function closeDesigner() {
  clearTimeout(designer.timer);
  document.querySelectorAll('.cell.designing').forEach((c) => c.classList.remove('designing'));
  if (typeof dispatchPanel === 'function') dispatchPanel({ type: 'CloseDesign' });
  designer.cellId = null;
  designer.spec = null;
  designer.source = null;
  designer.columns = [];
  designer.typeChange = null;
  designer.note = null;
  renderDesigner();
}

// Redraws the whole panel from `designer`; cheap, and keeps state in one
// place. Sections read top to bottom as a Metabase question: pick the data,
// pick the visualization, fill the axes; the Haskell waits behind a
// disclosure for whoever wants it.
function renderDesigner() {
  const root = designerPanel();
  if (!root) return;
  const panel = document.getElementById('panel-design');
  const top = panel ? panel.scrollTop : 0;
  root.innerHTML = '';
  // Redrawing must not move what the person is looking at.
  requestAnimationFrame(() => {
    if (panel) panel.scrollTop = top;
  });
  updateDesignPreview();
  if (reuseForm) {
    root.appendChild(renderReuseForm());
    return;
  }
  if (designer.cellId == null && !designer.spec && !designer.sources.length) {
    root.innerHTML =
      '<div class="design-empty">Chart your data without writing code. Add a dataset below, ' +
      'or run a cell that shows a table, and it appears here.</div>';
    root.appendChild(renderAddData());
    return;
  }
  root.appendChild(renderDesignHeader());
  root.appendChild(renderTypeHint());
  if (designer.ownership === 'edited') root.appendChild(renderOwnershipNotice());
  root.appendChild(designSection(dataSectionLabel(), renderSourcePicker()));
  const flow = renderFlowNotes() || renderRunHint();
  if (flow) root.appendChild(flow);
  const saved = joinForm ? null : renderSavedCharts();
  if (saved) root.appendChild(designSection('Chart components', saved));
  if (joinForm) root.appendChild(designSection('Join two tables', renderJoinForm()));
  if (designer.source && designer.columns.length && !designer.pickingSource && !joinForm) {
    root.appendChild(designSection('Visualization', renderMarkPicker()));
    const advice = renderChartAdvice();
    if (advice) root.appendChild(advice);
    const grid = document.createElement('div');
    grid.className = 'design-grid';
    grid.appendChild(renderColumnList());
    grid.appendChild(renderShelves());
    root.appendChild(designSection('Axes', grid));
    if (parseChartData(designer.source.ref))
      root.appendChild(designSection('Filter', renderFilterSection()));
    root.appendChild(designSection('Settings', renderOptions()));
  }
  root.appendChild(renderHaskellPane());
}

// Says how much of the notebook's data the panel can see, so the tab reads
// as the place your datasets are, not an empty canvas.
function dataSectionLabel() {
  const n = designer.sources.filter((s) => s.kind === 'binding' && !s.disabled).length;
  if (!n) return 'Your data';
  return 'Your data · ' + n + (n === 1 ? ' table' : ' tables') + ' in this notebook';
}

function designSection(label, body) {
  const sec = document.createElement('section');
  sec.className = 'design-section';
  const h = document.createElement('div');
  h.className = 'design-label';
  h.textContent = label;
  sec.append(h, body);
  return sec;
}

async function designerRefreshSources() {
  designer.sources = await listVizSources();
  await refreshChartComponents();
  if (designer.source && !designer.columns.length) {
    const match = designer.sources.find((s) => s.ref === designer.source.ref && s.columns.length);
    if (match) designer.columns = match.columns;
  }
  renderDesigner();
}

// Choosing a source: a file is loaded into a typed binding first, and an
// untyped frame is frozen to a schema the compiler derives, so the chart cell
// always reads a typed frame and reruns like any other cell.
async function designerSetSource(src, keepNote) {
  if (!src || src.disabled) return;
  // A note about what an earlier step added belongs to that step's chart.
  if (!keepNote) designer.note = null;
  src = withCameFromRows(src);
  designer.typeNote = '';
  if (designer.afterId == null) designer.afterId = lastCellId();
  if (src.kind === 'file') {
    const name = suggestBindingName(src.ref);
    // The chart waits for the loaded table's own columns: a preview of the
    // file's first rows says too little about what repeats in the rest.
    const columns = [];
    const loaded = await insertLoadCell(src.ref, { after: designer.afterId, name });
    await api('POST', 'run/' + loaded.cellId).catch(() => {});
    designer.afterId = loaded.cellId;
    designer.note = {
      text: 'Added a cell that loads ' + src.ref + ' as ' + name,
      cellId: loaded.cellId,
    };
    src = { kind: 'binding', ref: loaded.name, label: loaded.name, columns };
    // Asked only to load: the table is listed, and charting it is a choice.
    if (!designer.asked && designer.cellId == null) {
      designer.note.text = 'Loaded ' + loaded.name + '. Pick it above to chart it.';
      designer.source = null;
      setTimeout(() => refreshPanel(), 2500);
      return renderDesigner();
    }
  } else if (src.untyped) {
    const frozen = await insertFreezeCell(
      src.ref,
      src.cellId != null ? src.cellId : designer.afterId
    );
    if (!frozen.reused) {
      await api('POST', 'run/' + frozen.cellId).catch(() => {});
      designer.note = {
        text: 'Added a cell that gives ' + src.ref + ' typed columns, as ' + frozen.name,
        cellId: frozen.cellId,
      };
    }
    designer.afterId = frozen.cellId;
    src = { kind: 'binding', ref: frozen.name, label: frozen.name, columns: src.columns };
  }
  designer.source = src;
  designer.columns = src.columns || [];
  designer.pickingSource = false;
  if (!designer.columns.length && src.ref) {
    designer.columns = await fetchBindingColumns(src.ref);
    src.columns = designer.columns;
  }
  if (!designer.spec || !designer.spec.x || !specFitsColumns(designer.spec, designer.columns)) {
    designer.spec = defaultSpecFor(src, designer.markAsked);
    designer.auto = new Set(SHELF_KEYS);
  }
  renderDesigner();
  if (designer.columns.length) scheduleApply(0);
  else designerAwaitColumns(src);
}

function scheduleApply(delay) {
  clearTimeout(designer.timer);
  designer.timer = setTimeout(applySpec, delay == null ? DESIGN_APPLY_DELAY : delay);
}

// Spec → canonical source → the cell. In reactive mode the write runs the
// cell, which is the preview; deferred mode stores it and offers Apply.
async function applySpec() {
  if (!designer.spec || !designer.source || designer.blocked) return;
  let res;
  try {
    res = await api('POST', 'viz/source', {
      vsrSpec: designer.spec,
      vsrData: printChartData(designer.source),
      vsrCellId: designer.cellId == null ? undefined : designer.cellId,
    });
  } catch (e) {
    setStatus('chart: ' + e.message, 'error');
    return;
  }
  const src = res.vsSource;
  if (designer.cellId == null) {
    const id = await addCell(designer.afterId, 'CodeCell', 'Haskell', src);
    designer.cellId = id;
    vizLastSource.set(id, src);
    designer.ownership = 'canonical';
    const el = document.querySelector(`.cell[data-id="${id}"]`);
    if (el) el.classList.add('designing');
    if (el) el.scrollIntoView({ block: 'center', behavior: 'smooth' });
    api('POST', 'run/' + id).catch(() => {});
  } else {
    const target = notebook && notebook.nbCells.find((c) => c.cellId === designer.cellId);
    const now = editors[designer.cellId]
      ? editors[designer.cellId].getValue()
      : target && target.cellSource;
    // The cell is the panel's to rewrite only while it still says what the
    // panel last wrote there; a component call never is.
    const mine = designer.ownership === 'canonical' && vizLastSource.get(designer.cellId) === now;
    if (isComponentCall(now) || (res.vsOwnership === 'edited' && !mine)) {
      designer.ownership = 'edited';
      designer.message = res.vsMessage;
      designer.blocked = true;
      renderDesigner();
      return;
    }
    vizLastSource.set(designer.cellId, src);
    const cm = editors[designer.cellId];
    if (cm && cm.getValue() !== src) cm.setValue(src);
    const cell = notebook && notebook.nbCells.find((c) => c.cellId === designer.cellId);
    if (cell) cell.cellSource = src;
    const head = document.querySelector(`.cell[data-id="${designer.cellId}"] .viz-title`);
    if (head && cell) head.textContent = vizTitleOf(cell);
    if (runMode === 'deferred')
      await api('PUT', `cell/${designer.cellId}/source`, { ucSource: src });
    else await api('PUT', `cell/${designer.cellId}`, { ucSource: src });
  }
  renderHaskellPaneInPlace(src);
}

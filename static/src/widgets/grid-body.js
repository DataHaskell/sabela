// ── Grid body: rows, selection, pager, and entry point ───────────
// `var`, not `const`: reused output iframes re-evaluate this script.
var SABELA_GRID_PAGE_SIZES = [10, 25, 50, 100];

function sabelaGridRow(state, n, position) {
  const raw = state.raw.rows[n];
  const tr = document.createElement('tr');
  if (state.selected.has(n)) tr.classList.add('sg-sel');
  if (state.addedRows && state.addedRows.has(n)) tr.classList.add('sg-added');
  const idx = document.createElement('td');
  idx.className = 'sg-idx';
  const wrap = document.createElement('span');
  wrap.className = 'sg-idx-wrap';
  const inspect = document.createElement('button');
  inspect.type = 'button'; inspect.className = 'sg-inspect'; inspect.textContent = '⤢';
  inspect.title = state.editable ? 'Edit row in drawer' : 'Inspect row';
  inspect.onclick = (e) => { e.stopPropagation(); sabelaGridOpenDrawer(state, n, null); };
  wrap.append(inspect, document.createTextNode(String(position)));
  idx.appendChild(wrap);
  tr.appendChild(idx);
  state.cols.forEach((col) => {
    const td = document.createElement('td');
    td.dataset.row = String(n);
    td.dataset.col = String(col.index);
    const text = sabelaGridFormat(raw[col.index], col, 999);
    if (text === '') {
      td.className = 'sg-blank';
      td.textContent = '—';
    } else {
      td.textContent = text;
      if (col.numeric) td.className = 'sg-num';
    }
    if (col.width > 0) td.style.width = td.style.maxWidth = col.width + 'px';
    if (state.editable) td.classList.add('sg-editable');
    if (state.dirtyCells && state.dirtyCells.has(n + ':' + col.index)) td.classList.add('sg-dirty');
    td.title = String(raw[col.index] ?? '');
    td.ondblclick = (e) => {
      e.stopPropagation();
      if (state.editable) sabelaGridStartCellEdit(state, n, col.index, td);
      else sabelaGridOpenDrawer(state, n, col.index);
    };
    tr.appendChild(td);
  });
  tr.onclick = (e) => sabelaGridPick(state, n, e);
  return tr;
}

// A click selects a row; ctrl or shift add to the selection, the way a
// spreadsheet does. Clicking the selected row again clears it.
function sabelaGridPick(state, n, e) {
  if (e.shiftKey && state.current >= 0) {
    const from = state.order.indexOf(state.current);
    const to = state.order.indexOf(n);
    if (from >= 0 && to >= 0) {
      const [lo, hi] = from < to ? [from, to] : [to, from];
      for (let i = lo; i <= hi; i++) state.selected.add(state.order[i]);
    }
  } else if (e.ctrlKey || e.metaKey) {
    if (!state.selected.delete(n)) state.selected.add(n);
  } else if (state.selected.size === 1 && state.selected.has(n)) {
    state.selected.clear();
  } else {
    state.selected.clear();
    state.selected.add(n);
  }
  state.current = n;
  state.repaint();
  sabelaGridCommitUi(state);
}

function sabelaGridPages(state) {
  return Math.max(1, Math.ceil(state.order.length / state.pageSize));
}

function sabelaGridBody(state, tbody) {
  const total = state.order.length;
  state.page = Math.min(state.page, sabelaGridPages(state) - 1);
  const first = state.page * state.pageSize;
  const last = Math.min(total, first + state.pageSize);
  tbody.textContent = '';
  if (!total) {
    const tr = document.createElement('tr');
    tr.className = 'sg-empty';
    const td = document.createElement('td');
    td.colSpan = state.cols.length + 1;
    td.textContent = state.query ? 'No matching rows' : 'No rows';
    tr.appendChild(td);
    tbody.appendChild(tr);
    return;
  }
  const frag = document.createDocumentFragment();
  for (let i = first; i < last; i++) {
    frag.appendChild(sabelaGridRow(state, state.order[i], state.order[i] + 1));
  }
  tbody.appendChild(frag);
}

function sabelaGridToolbar(state, refresh, searchRef) {
  const wrap = document.createElement('div');
  const nav = document.createElement('div');
  nav.className = 'sg-bar';
  if (typeof sabelaGridViewTabs === 'function') nav.appendChild(sabelaGridViewTabs(state, refresh));
  const right = document.createElement('span');
  right.className = 'sg-bar-right';
  right.appendChild(sabelaGridShape(state));
  if (typeof sabelaGridExpandBtn === 'function') right.appendChild(sabelaGridExpandBtn(state));
  nav.appendChild(right);
  const util = document.createElement('div');
  util.className = 'sg-util-bar';
  state.utilBar = util;
  if (state.slot && sabelaGridLive()) {
    sabelaGridQueryBar(state, util, refresh, searchRef);
  } else {
    const search = document.createElement('input');
    search.className = 'sg-search';
    search.type = 'search';
    search.placeholder = 'Filter rows…';
    let t = 0;
    search.oninput = () => {
      state.query = search.value; state.page = 0; clearTimeout(t);
      t = setTimeout(() => { refresh(); sabelaGridCommitUi(state); }, 120);
    };
    if (searchRef) searchRef.el = search;
    util.appendChild(search);
  }
  if (typeof sabelaGridWrapBtn === 'function') util.appendChild(sabelaGridWrapBtn(state));
  wrap.append(nav, util);
  return wrap;
}

function sabelaGrid(container, again, gridIndex) {
  const raw = again
    ? again.raw
    : sabelaGridNormalize(
        JSON.parse(container.querySelector('script.sabela-grid-data').textContent)
      );
  const theme = sabelaGridTheme();
  sabelaGridStyle(theme);
  sabelaGridEditStyle(theme);
  if (typeof sabelaGridExploreStyle === 'function') sabelaGridExploreStyle(theme);
  const cols = sabelaGridColumns(raw);
  const slot = again ? again.slot || '' : container.dataset.frameSlot || '';
  const awModel = again && again.awModel ? again.awModel : null;
  const editWidget = again ? again.editWidget || '' : container.dataset.editWidget || '';
  const editable = !!(awModel || editWidget || (again && again.editable));
  const initialOps = awModel
    ? again.editOps || []
    : editWidget
      ? sabelaGridParseOps(container.dataset.editOps)
      : [];
  const state = {
    raw,
    baseRows: raw.rows.map((r) => r.slice()),
    baseTotal: raw.total ?? raw.rows.length,
    cols,
    theme,
    container,
    slot,
    editable,
    awModel,
    editWidget,
    ops: initialOps,
    redoStack: [],
    dirtyCells: new Set(),
    addedRows: new Set(),
    drawerRow: null,
    drawerCol: null,
    widgetId: editWidget || slot || container.id || 'grid:' + (gridIndex || 0),
    queryFn: again ? again.queryFn : container.dataset.frameQuery || '',
    original: again ? again.original : raw,
    expr: again ? again.expr || '' : '',
    note: again ? again.note || null : null,
    sort: null,
    query: '',
    page: 0,
    pageSize: SABELA_GRID_PAGE_SIZES[0],
    current: -1,
    selected: new Set(),
    order: raw.rows.map((_, n) => n),
  };
  if (state.ops.length) sabelaGridSyncFromOps(state);
  container.className = 'sg';
  container.textContent = '';
  if (state.editable) container.tabIndex = 0;
  const scrollWrap = document.createElement('div');
  scrollWrap.className = 'sg-scroll-wrap';
  const scroll = document.createElement('div');
  scroll.className = 'sg-scroll';
  const table = document.createElement('table');
  const tbody = document.createElement('tbody');
  scroll.appendChild(table);
  scrollWrap.appendChild(scroll);
  const syncShadows =
    typeof sabelaGridBindScrollShadows === 'function' && sabelaGridBindScrollShadows(scrollWrap, scroll);
  const editBarHost = document.createElement('div');
  const drawerHost = document.createElement('div');
  state.codeBarHost = document.createElement('div');
  state.summaryHost = document.createElement('div');
  const paintChrome = () => {
    const foot = container.querySelector('.sg-foot');
    if (foot) container.replaceChild(sabelaGridFooter(state), foot);
    if (state.editable) {
      editBarHost.textContent = '';
      editBarHost.appendChild(sabelaGridEditToolbar(state));
    }
    const shape = container.querySelector('.sg-shape');
    if (shape) shape.replaceWith(sabelaGridShape(state));
    if (typeof sabelaGridSyncExplore === 'function') sabelaGridSyncExplore(state, scrollWrap);
  };
  const refresh = () => {
    state.order = sabelaGridOrder(state.raw, cols, state.sort, state.query);
    const isTable = !state.viewMode || state.viewMode === 'table';
    if (isTable) {
      table.textContent = '';
      table.appendChild(sabelaGridHeader(state, refresh));
      table.appendChild(tbody);
      sabelaGridBody(state, tbody);
    }
    paintChrome();
    if (syncShadows && isTable) requestAnimationFrame(syncShadows);
  };
  state.refresh = refresh;
  state.repaint = () => {
    sabelaGridBody(state, tbody);
    paintChrome();
    if (syncShadows) requestAnimationFrame(syncShadows);
  };
  state.renderDrawer = () => sabelaGridRenderDrawer(state, drawerHost);
  const searchRef = { el: null };
  container.appendChild(sabelaGridToolbar(state, refresh, searchRef));
  container.appendChild(state.codeBarHost);
  if (state.editable) container.appendChild(editBarHost);
  container.appendChild(scrollWrap);
  container.appendChild(state.summaryHost);
  container.appendChild(sabelaGridFooter(state));
  container.appendChild(drawerHost);
  sabelaGridBindEditKeys(state);
  refresh();
  if (!again) sabelaGridBindHydrate(state, refresh, searchRef);
  return state;
}

function sabelaGridMountAnyWidget(el, model) {
  const buildRaw = () =>
    sabelaGridNormalize({
      cols: model.get('cols') || [],
      types: model.get('types') || [],
      rows: model.get('rows') || [],
      total: model.get('total') ?? 0,
    });
  const state = sabelaGrid(el, {
    raw: buildRaw(),
    editable: true,
    awModel: model,
    editOps: sabelaGridParseOps(model.get('ops') || []),
  });
  const onOps = (nextOps) => {
    const parsed = sabelaGridParseOps(nextOps || []);
    if (JSON.stringify(parsed) === JSON.stringify(state.ops)) return;
    state.ops = parsed;
    sabelaGridSyncFromOps(state);
    if (state.refresh) state.refresh();
    if (state.renderDrawer) state.renderDrawer();
  };
  const onRows = () => {
    const next = buildRaw();
    state.baseRows = next.rows.map((r) => r.slice());
    state.baseTotal = next.total ?? next.rows.length;
    sabelaGridSyncFromOps(state);
    if (state.refresh) state.refresh();
    if (state.renderDrawer) state.renderDrawer();
  };
  model.on('change:ops', onOps);
  model.on('change:rows', onRows);
  return () => {
    model.off('change:ops', onOps);
    model.off('change:rows', onRows);
  };
}

function sabelaGridMountAll() {
  let mounted = 0;
  document.querySelectorAll('div.sabela-grid:not([data-mounted])').forEach((el, idx) => {
    el.setAttribute('data-mounted', '1');
    sabelaGrid(el, null, idx);
    mounted++;
  });
  const themed = getComputedStyle(document.documentElement)
    .getPropertyValue('--sabela-surface')
    .trim();
  if (mounted && themed && parent !== window) {
    try {
      parent.postMessage({ type: 'sabelaGrid', themed: true }, sabelaGridTargetOrigin());
    } catch (_e) {}
  }
}

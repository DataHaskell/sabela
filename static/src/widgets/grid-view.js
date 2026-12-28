// ── Grid chrome: theme, stylesheet, header ───────────────────────
// The parts of the table view drawn once per render. The rows, the pager and
// the entry point live in grid-body.js.

// Relative luminance of a CSS colour written as a hex triple or an rgb() list,
// which is what a custom property and a computed background come back as.
function sabelaGridLum(color) {
  const hex = /^#([0-9a-f]{3}|[0-9a-f]{6})$/i.exec((color || '').trim());
  let m;
  if (hex) {
    const h = hex[1].length === 3 ? [...hex[1]].map((c) => c + c) : hex[1].match(/../g);
    m = h.map((c) => parseInt(c, 16));
  } else {
    m = (color || '').match(/\d+/g) || [255, 255, 255];
  }
  return (0.299 * +m[0] + 0.587 * +m[1] + 0.114 * +m[2]) / 255;
}

// The notebook hands the output iframe its palette as custom properties (see
// notebookPaletteVars); a page that supplies none — a table opened on its own —
// still gets a palette, derived from whether its background is dark or light.
function sabelaGridTheme() {
  const cs = getComputedStyle(document.body);
  const root = getComputedStyle(document.documentElement);
  const v = (n) => (root.getPropertyValue(n) || '').trim();
  const surface = v('--sabela-surface');
  const dark = sabelaGridLum(surface || cs.backgroundColor || 'rgb(255,255,255)') < 0.5;
  const scale = v('--sabela-accent-rgb') || (dark ? '108,176,236' : '80,158,227');
  return {
    dark,
    themed: !!surface,
    bg: surface || (dark ? '#22282d' : '#f4f7f9'),
    raised: v('--sabela-raised') || (dark ? '#2e353b' : '#ffffff'),
    fg: v('--sabela-fg') || cs.color || (dark ? '#b9c1c9' : '#696e7b'),
    fgBright: v('--sabela-fg-bright') || (dark ? '#e8ecef' : '#4c5773'),
    dim: v('--sabela-dim') || (dark ? '#7d8891' : '#949aab'),
    border: v('--sabela-border') || (dark ? '#3b444c' : '#eeecec'),
    inputBorder: v('--sabela-input-border') || (dark ? '#48525b' : '#dde2e7'),
    rule: v('--sabela-border') || (dark ? '#3b444c' : '#eeecec'),
    hover: `rgba(${scale},${dark ? 0.12 : 0.08})`,
    selected: `rgba(${scale},${dark ? 0.22 : 0.15})`,
    accent: v('--sabela-accent') || `rgb(${scale})`,
    accentDim: v('--sabela-accent-dim') || (dark ? '#2f4357' : '#eef6fc'),
    danger: v('--sabela-danger') || (dark ? '#ef8c8c' : '#ed6e6e'),
    shadow: v('--sabela-shadow') || (dark ? '0 1px 3px rgba(0,0,0,0.3)' : '0 1px 3px rgba(76,87,115,0.09)'),
    scale,
  };
}

// Metabase-styled data table: white card container, hairline rules, bold Lato
// headers with quiet type subtitles, and rounded tactile controls.
function sabelaGridStyle(t) {
  if (document.getElementById('sabela-grid-style')) return;
  const s = document.createElement('style');
  s.id = 'sabela-grid-style';
  s.textContent = `
${t.themed ? `body{background:${t.raised};color:${t.fgBright}}` : ''}
.sg{font-family:'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif;font-size:13px;
  line-height:1.45;color:${t.fgBright};max-width:100%}
.sg-bar{display:flex;align-items:center;justify-content:space-between;gap:8px;padding:0 0 6px;flex-wrap:wrap}
.sg-util-bar{display:flex;align-items:center;justify-content:space-between;gap:8px;padding:0 0 8px;flex-wrap:wrap}
.sg-bar-right{display:inline-flex;align-items:center;gap:8px;margin-left:auto;flex-shrink:0}
.sg-search{background:${t.raised};border:1px solid ${t.inputBorder};border-radius:5px;
  color:${t.fgBright};font:inherit;font-size:12.5px;padding:4px 9px;width:240px;max-width:100%;
  box-sizing:border-box;transition:border-color .15s,box-shadow .15s}
.sg-search::placeholder{color:${t.dim}}
.sg-search:focus{outline:none;border-color:${t.accent};box-shadow:0 0 0 2px rgba(${t.scale},.16)}
.sg-expr{width:300px;max-width:100%;font-family:'Nordwand Mono','JetBrains Mono',ui-monospace,SFMono-Regular,monospace;font-size:12px}
.sg-tools{display:inline-flex;align-items:center;gap:5px;flex-shrink:0}
.sg-tool-btn{background:transparent;border:1px solid ${t.inputBorder};border-radius:5px;color:${t.dim};
  font:inherit;font-size:11.5px;font-weight:700;padding:3px 8px;cursor:pointer;line-height:1.3;white-space:nowrap}
.sg-tool-btn:hover,.sg-tool-btn.active{border-color:${t.accent};color:${t.accent}}
.sg-tool-btn.active{background:rgba(${t.scale},${t.dark ? 0.16 : 0.1})}
.sg-status{flex:1;min-width:0;color:${t.dim};font-size:12px;white-space:nowrap;overflow:hidden;
  text-overflow:ellipsis}
.sg-status.err{color:${t.danger}}
.sg-shape{color:${t.dim};font-size:12px;white-space:nowrap;font-weight:600}
.sg-scroll-wrap{position:relative;border-top:1px solid ${t.border};border-bottom:1px solid ${t.border};background:transparent}
.sg-scroll-wrap::before,.sg-scroll-wrap::after{content:'';position:absolute;top:0;bottom:0;width:20px;
  pointer-events:none;opacity:0;transition:opacity .15s;z-index:2}
.sg-scroll-wrap::before{left:0;background:linear-gradient(to right,${t.raised},transparent)}
.sg-scroll-wrap::after{right:0;background:linear-gradient(to left,${t.raised},transparent)}
.sg-scroll-wrap.can-left::before,.sg-scroll-wrap.can-right::after{opacity:1}
.sg-scroll{overflow-x:auto;-webkit-overflow-scrolling:touch}
.sg table{border-collapse:collapse;width:100%}
.sg th,.sg td{padding:7px 10px;text-align:left;white-space:nowrap;max-width:320px;overflow:hidden;
  text-overflow:ellipsis;border-bottom:1px solid ${t.border};vertical-align:middle}
.sg.sg-wrap td{white-space:pre-wrap;word-break:break-word;vertical-align:top}
.sg tbody tr:last-child td{border-bottom:none}
.sg thead th{position:relative;background:${t.bg};border-bottom:1px solid ${t.rule};font-weight:700;
  color:${t.fgBright};vertical-align:bottom;cursor:pointer;user-select:none}
.sg-col-resizer{position:absolute;top:0;right:0;bottom:0;width:7px;cursor:col-resize;touch-action:none}
.sg-col-resizer:hover::after{content:'';position:absolute;top:4px;bottom:4px;right:2px;width:2px;
  background:${t.accent}}
.sg.sg-fullscreen{position:fixed;inset:12px;z-index:9999;background:${t.raised};padding:12px;
  border:1px solid ${t.border};border-radius:6px;overflow:auto;box-shadow:0 8px 32px rgba(0,0,0,.45)}
@media (max-width:520px){.sg-search,.sg-expr{width:100%;flex:1 1 160px}}
.sg thead th:hover{color:${t.accent}}
.sg-name{display:inline-block;vertical-align:bottom;max-width:100%;overflow:hidden;
  text-overflow:ellipsis}
.sg-type{display:block;color:${t.dim};font-size:10.5px;font-weight:400;line-height:1.3}
.sg-sort{display:inline-block;margin-left:6px;color:${t.accent};font-size:10px;
  vertical-align:bottom;min-width:8px}
.sg-sort.off{color:${t.dim};visibility:hidden}
.sg thead th:hover .sg-sort.off{visibility:visible}
.sg th.sg-idx,.sg td.sg-idx{color:${t.dim};text-align:right;width:1%;
  font-variant-numeric:tabular-nums}
.sg thead th.sg-idx{cursor:default;color:${t.dim}}
.sg th.sg-num,.sg td.sg-num{text-align:right;font-variant-numeric:tabular-nums}
.sg td.sg-blank{color:${t.dim}}
.sg tbody tr:hover td{background:${t.hover}}
.sg tbody tr.sg-sel td{background:${t.selected}}
.sg-empty td{color:${t.dim};text-align:center;padding:20px 12px}
.sg-foot{display:flex;align-items:center;justify-content:space-between;gap:10px;
  padding-top:10px;color:${t.dim};font-size:12px;flex-wrap:wrap}
.sg-count{display:flex;align-items:center;gap:14px}
.sg-size{background:${t.raised};border:1px solid ${t.inputBorder};border-radius:6px;
  color:${t.fgBright};font:inherit;font-size:12px;padding:3px 8px;cursor:pointer}
.sg-pager{display:flex;align-items:center;gap:3px}
.sg-page{background:transparent;border:1px solid transparent;border-radius:6px;color:${t.fg};
  font:inherit;font-size:12px;font-weight:700;min-width:26px;height:26px;padding:0 7px;
  cursor:pointer;box-sizing:border-box}
.sg-page:hover:not(:disabled){border-color:${t.inputBorder};color:${t.accent};background:${t.accentDim}}
.sg-page[aria-current=page]{background:${t.accent};color:#ffffff;border-color:${t.accent}}
.sg-page:disabled{color:${t.dim};cursor:default;border-color:transparent;opacity:.5}
.sg-gap{color:${t.dim};padding:0 4px}
`;
  document.head.appendChild(s);
}

// The type under a column name: the Haskell type the notebook sent, or the
// nearest Haskell name for what the grid inferred from the values.
var SABELA_GRID_TYPE = { num: 'Double', int: 'Int', str: 'Text', bool: 'Bool' };

function sabelaGridTypeLabel(col) {
  return col.type || SABELA_GRID_TYPE[col.kind] || '';
}

function sabelaGridHeader(state, refresh) {
  const thead = document.createElement('thead');
  const tr = document.createElement('tr');
  const corner = document.createElement('th');
  corner.className = 'sg-idx';
  tr.appendChild(corner);
  state.cols.forEach((col) => tr.appendChild(sabelaGridHeadCell(state, col, refresh)));
  thead.appendChild(tr);
  return thead;
}

// A column header: its name, the sort caret (shown dim on hover until the
// column is sorted), and its type on a second line. A click cycles the sort
// through ascending, descending and off.
function sabelaGridHeadCell(state, col, refresh) {
  const th = document.createElement('th');
  if (col.numeric) th.className = 'sg-num';
  if (col.width > 0) {
    th.style.width = col.width + 'px';
    th.style.minWidth = col.width + 'px';
    th.style.maxWidth = col.width + 'px';
  }
  th.title = sabelaGridSummary(col);
  const name = document.createElement('span');
  name.className = 'sg-name';
  name.textContent = col.name;
  th.appendChild(name);
  const on = state.sort && state.sort.col === col.index;
  const caret = document.createElement('span');
  caret.className = on ? 'sg-sort' : 'sg-sort off';
  caret.textContent = on && state.sort.desc ? '▼' : '▲';
  th.appendChild(caret);
  const type = document.createElement('span');
  type.className = 'sg-type';
  type.textContent = sabelaGridTypeLabel(col);
  th.appendChild(type);
  th.onclick = () => {
    state.sort =
      on && !state.sort.desc
        ? { col: col.index, desc: true }
        : on
          ? null
          : { col: col.index, desc: false };
    state.page = 0;
    refresh();
    sabelaGridCommitUi(state);
  };
  if (typeof sabelaGridAttachColResize === 'function') {
    sabelaGridAttachColResize(state, th, col, refresh);
  }
  return th;
}

function sabelaGridTargetOrigin() {
  return window.location && window.location.origin && window.location.origin !== 'null'
    ? window.location.origin
    : '*';
}

// Two-tier stateless widget bridge: commit durable grid presentation state
// (sort, query, page, pageSize, selection) to the host and re-hydrate on mount.
function sabelaGridCommitUi(state) {
  if (parent === window || !state.widgetId) return;
  try {
    parent.postMessage(
      {
        type: 'widgetUiCommit',
        widgetId: state.widgetId,
        kind: 'grid',
        state: {
          sort: state.sort,
          query: state.query,
          page: state.page,
          pageSize: state.pageSize,
          selected: Array.from(state.selected),
          drawerRow: state.drawerRow == null ? null : state.drawerRow,
          wrap: !!state.wrap,
        },
      },
      sabelaGridTargetOrigin()
    );
  } catch (_e) {}
}

function sabelaGridApplyUi(state, ui, refresh, searchRef) {
  if (!ui || typeof ui !== 'object') return;
  if (ui.sort === null || (ui.sort && typeof ui.sort.col === 'number')) {
    state.sort = ui.sort && ui.sort.col < state.cols.length ? ui.sort : null;
  }
  if (typeof ui.query === 'string') {
    state.query = ui.query;
    if (searchRef && searchRef.el) searchRef.el.value = ui.query;
  }
  if (typeof ui.pageSize === 'number' && SABELA_GRID_PAGE_SIZES.includes(ui.pageSize)) {
    state.pageSize = ui.pageSize;
  }
  if (typeof ui.page === 'number' && ui.page >= 0) state.page = ui.page;
  if (Array.isArray(ui.selected)) {
    state.selected = new Set(
      ui.selected.filter((i) => typeof i === 'number' && i >= 0 && i < state.raw.rows.length)
    );
  }
  if (typeof ui.drawerRow === 'number' && ui.drawerRow >= 0 && ui.drawerRow < state.raw.rows.length) {
    state.drawerRow = ui.drawerRow;
  }
  if (typeof ui.wrap === 'boolean') {
    state.wrap = ui.wrap;
    if (state.container) state.container.classList.toggle('sg-wrap', state.wrap);
  }
  refresh();
  if (state.renderDrawer) state.renderDrawer();
}

function sabelaGridBindHydrate(state, refresh, searchRef) {
  if (state.container && state.container.dataset && state.container.dataset.uiState) {
    try {
      sabelaGridApplyUi(state, JSON.parse(state.container.dataset.uiState), refresh, searchRef);
    } catch (_e) {}
  }
  if (parent === window || !state.widgetId) return;
  if (!window._sabelaGridHydrators) {
    window._sabelaGridHydrators = {};
    window.addEventListener('message', (e) => {
      if (e.source !== parent) return;
      const d = e.data;
      if (!d || d.type !== 'widgetHydrate' || d.kind !== 'grid') return;
      const fn = window._sabelaGridHydrators[d.widgetId];
      if (fn) fn(d.state);
    });
  }
  window._sabelaGridHydrators[state.widgetId] = (ui) =>
    sabelaGridApplyUi(state, ui, refresh, searchRef);
  try {
    parent.postMessage(
      { type: 'widgetReady', widgetId: state.widgetId, kind: 'grid' },
      sabelaGridTargetOrigin()
    );
  } catch (_e) {}
}

// What a column header says about itself on hover.
function sabelaGridSummary(col) {
  const st = col.stats;
  const miss = st.missing ? ', ' + st.missing + ' missing' : '';
  if (col.numeric && st.n) {
    const f = (v) => sabelaGridFormat(String(v), col, 999);
    return `${col.name}: min ${f(st.min)}, mean ${f(st.mean)}, max ${f(st.max)}${miss}`;
  }
  return `${col.name}: ${st.unique || 0} unique${miss}`;
}

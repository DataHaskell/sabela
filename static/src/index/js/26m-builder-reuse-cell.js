// ── Visualize panel: reading a chart component's call back ──────
// A cell that calls a chart component reopens the form it was written from,
// and a notebook that has not run yet says so.

/* Is this cell a call to a saved chart? If so, which one, and with what.
The call is read back by the same shape reuseSource writes: one argument
per part, in order. */
function reuseCallIn(source) {
  const str = '"((?:[^"\\\\]|\\\\.)*)"';
  for (const c of chartComponents()) {
    if (!new RegExp('^import\\s+' + c.ciModule.replace(/\./g, '\\.') + '\\s*$', 'm').test(source))
      continue;
    const params = chartParams(c);
    const pattern = params
      .map((p) =>
        p.kind === 'column'
          ? '\\(DT\\.col @' + str + '\\)'
          : p.kind === 'text'
            ? str
            : "([a-z_][\\w']*|\\(.*\\))"
      )
      .join('\\s+');
    const m = new RegExp('^' + c.ciExports[0] + '\\s+' + pattern + '\\s*$', 'm').exec(source);
    if (!m) continue;
    const values = {};
    let table = null;
    let filters = null;
    params.forEach((p, i) => {
      const v = m[i + 1].replace(/\\(["\\])/g, '$1');
      if (p.kind === 'table') {
        const data = parseChartData(m[i + 1]);
        table = data ? data.base : v;
        filters = data ? data.filters : null;
      } else values[p.name] = v;
    });
    return { component: c, values, table, filters };
  }
  return null;
}

// Open the form on a cell that calls a saved chart; false when it is not one.
async function openReuseForCell(cellId) {
  const cell = notebook && notebook.nbCells.find((c) => c.cellId === cellId);
  if (!cell || !/^import\s+Components\./m.test(cell.cellSource || '')) return false;
  await refreshChartComponents();
  const call = reuseCallIn(cell.cellSource || '');
  if (!call) return false;
  await openReuseForm(call.component, {
    values: call.values,
    table: call.table,
    filters: call.filters,
    cellId,
  });
  return true;
}

// Nothing has run yet, so the panel knows no tables: say so, and offer to.
function renderRunHint() {
  const cells = (notebook && notebook.nbCells) || [];
  const hasCode = cells.some((c) => c.cellType === 'CodeCell' && (c.cellSource || '').trim());
  const hasTables = designer.sources.some((s) => s.kind === 'binding');
  if (!hasCode || hasTables) return null;
  const box = document.createElement('div');
  box.className = 'design-hint flow-wait';
  box.textContent =
    "This notebook's tables appear here once it has run. Nothing has run in this session yet. ";
  const run = designButton('Run the notebook', () => runAll(), 'primary');
  box.appendChild(run);
  return box;
}

// A cell that draws a chart component, whichever one and with whatever.
function isComponentCall(source) {
  return /^import\s+Components\./m.test(source || '');
}

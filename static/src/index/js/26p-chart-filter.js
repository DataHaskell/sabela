// ── Visualize panel: which rows a chart draws ────────────────────
// A chart's data is a table and, optionally, filters on it, written as
// plain dataframe code:
//   (gdp |> DT.filterBy (`notElem` ["World"]) (DT.col @"Country Name"))
// A filter is {column, mode:'in'|'notIn'|'range', values:[…], min, max}.
// printChartData writes the expression and parseChartData reads it back, so
// a chart reopens with its filters; anything else is left as hand-written.

function printFilter(f) {
  const col = '(DT.col @' + hsString(f.column) + ')';
  if (f.mode === 'range') {
    const conds = [];
    if (f.min !== '' && f.min != null) conds.push('v >= ' + f.min);
    if (f.max !== '' && f.max != null) conds.push('v <= ' + f.max);
    return 'DT.filterBy (\\v -> ' + conds.join(' && ') + ') ' + col;
  }
  const fn = f.mode === 'in' ? 'elem' : 'notElem';
  return 'DT.filterBy (`' + fn + '` [' + f.values.map(hsString).join(', ') + ']) ' + col;
}

function printChartData(source) {
  const filters = (source.filters || []).filter(filterIsSet);
  if (!filters.length) return source.ref;
  return '(' + [source.ref].concat(filters.map(printFilter)).join(' |> ') + ')';
}

function filterIsSet(f) {
  if (f.mode === 'range') return (f.min !== '' && f.min != null) || (f.max !== '' && f.max != null);
  return (f.values || []).length > 0;
}

const FILTER_COL = ' \\(DT\\.col @"((?:[^"\\\\]|\\\\.)*)"\\)$';

function parseFilter(step) {
  const list = new RegExp('^DT\\.filterBy \\(`(elem|notElem)` \\[(.*)\\]\\)' + FILTER_COL).exec(
    step
  );
  if (list) {
    try {
      const values = JSON.parse('[' + list[2] + ']');
      return {
        column: JSON.parse('"' + list[3] + '"'),
        mode: list[1] === 'elem' ? 'in' : 'notIn',
        values,
      };
    } catch (_e) {
      return null;
    }
  }
  const range = new RegExp('^DT\\.filterBy \\(\\\\v -> (.+)\\)' + FILTER_COL).exec(step);
  if (!range) return null;
  const f = { column: JSON.parse('"' + range[2] + '"'), mode: 'range', min: '', max: '' };
  for (const cond of range[1].split(' && ')) {
    const m = /^v (>=|<=) (-?[\d.eE+-]+)$/.exec(cond.trim());
    if (!m) return null;
    if (m[1] === '>=') f.min = m[2];
    else f.max = m[2];
  }
  return f;
}

// {base, filters} for a table name or the form printChartData writes; null
// for any other expression.
function parseChartData(expr) {
  const e = String(expr || '').trim();
  if (/^[a-z_][\w']*$/.test(e)) return { base: e, filters: [] };
  if (!(e.startsWith('(') && e.endsWith(')'))) return null;
  const steps = e.slice(1, -1).split(' |> ');
  if (!/^[a-z_][\w']*$/.test(steps[0])) return null;
  const filters = steps.slice(1).map(parseFilter);
  return filters.every(Boolean) ? { base: steps[0], filters } : null;
}

// What follows `C.chart`: a parenthesised expression whole, or a name.
function chartOperandIn(source) {
  const at = /\bC\.chart\s+/.exec(source || '');
  if (!at) return null;
  const rest = source.slice(at.index + at[0].length);
  if (rest[0] !== '(') return (/^[^\s|]+/.exec(rest) || [''])[0] || null;
  let depth = 0;
  let inStr = false;
  for (let i = 0; i < rest.length; i++) {
    const c = rest[i];
    if (inStr) {
      if (c === '\\') i++;
      else if (c === '"') inStr = false;
    } else if (c === '"') inStr = true;
    else if (c === '(') depth++;
    else if (c === ')' && --depth === 0) return rest.slice(0, i + 1);
  }
  return null;
}

function filterSummary(f) {
  if (f.mode === 'range') {
    const lo = f.min !== '' && f.min != null ? 'from ' + f.min : '';
    const hi = f.max !== '' && f.max != null ? 'up to ' + f.max : '';
    return f.column + ': ' + [lo, hi].filter(Boolean).join(' ');
  }
  const shown =
    f.values.slice(0, 3).join(', ') +
    (f.values.length > 3 ? ' and ' + (f.values.length - 3) + ' more' : '');
  return f.column + (f.mode === 'in' ? ': only ' : ': all except ') + shown;
}

function setFilters(filters, label) {
  designer.source.filters = filters;
  designer.filterEdit = null;
  designer.actionLabel = label;
  renderDesigner();
  scheduleApply(0);
}

function renderFilterSection() {
  const box = document.createElement('div');
  box.className = 'filter-box';
  const filters = designer.source.filters || [];
  filters.forEach((f, i) => {
    const row = document.createElement('div');
    row.className = 'filter-row';
    const text = document.createElement('span');
    text.textContent = filterSummary(f);
    text.title = printFilter(f);
    row.append(
      text,
      designButton('Edit', () => openFilterEditor(f.column, i)),
      designButton('Remove', () =>
        setFilters(
          filters.filter((_x, j) => j !== i),
          'Removed the filter on ' + f.column
        )
      )
    );
    box.appendChild(row);
  });
  if (designer.filterEdit) box.appendChild(renderFilterEditor());
  else {
    const add = designButton(filters.length ? '＋ Another filter' : '＋ Filter rows', () =>
      openFilterEditor(null, null)
    );
    add.title = 'Draw only some rows: keep or leave out chosen values, or a range of numbers';
    box.appendChild(add);
  }
  return box;
}

// Columns a filter can be written for: plain text and numbers.
function filterableColumns() {
  return designer.columns.filter((c) => !/^Maybe\b/.test(String(c.raw || '').trim()));
}

async function openFilterEditor(column, index, mode) {
  // A column has one filter: asking to filter it again edits the one it has.
  if (index == null && column) {
    const at = (designer.source.filters || []).findIndex((f) => f.column === column);
    if (at >= 0) index = at;
  }
  const existing = index == null ? null : designer.source.filters[index];
  designer.filterEdit = {
    index,
    column,
    mode: existing ? existing.mode : null,
    values: new Set(existing && existing.values ? existing.values : []),
    min: existing ? existing.min : '',
    max: existing ? existing.max : '',
    options: null,
    search: '',
    // What a new filter on text starts as: leaving out, unless asked to pick.
    wantMode: mode || 'notIn',
    sitting: Date.now(),
  };
  renderDesigner();
  // The editor sits low in the panel; bring it to where the click was.
  setTimeout(() => {
    const ed = document.querySelector('.filter-editor');
    if (ed) ed.scrollIntoView({ block: 'nearest', behavior: 'smooth' });
  }, 80);
  if (column) await loadFilterValues();
}

// The column's values, largest total of the chart's measure first, so rows
// that are totals of others stand at the top.
async function loadFilterValues() {
  const e = designer.filterEdit;
  const col = designer.columns.find((c) => c.name === e.column);
  if (!col) return;
  if (isNumericColumn(col)) {
    e.mode = 'range';
    return renderDesigner();
  }
  if (!e.mode || e.mode === 'range') e.mode = e.wantMode || 'notIn';
  const y = designer.spec.mark === 'arc' ? designer.spec.theta : designer.spec.y;
  const by = y && y.field !== '*' ? y.field : '';
  try {
    const r = await api(
      'GET',
      'viz/values?binding=' +
        encodeURIComponent(designer.source.ref) +
        '&column=' +
        encodeURIComponent(e.column) +
        '&by=' +
        encodeURIComponent(by)
    );
    if (designer.filterEdit !== e) return;
    e.options = (r.vvValues || []).map(([v, n, total]) => ({
      value: String(v).replace(/^"(.*)"$/, '$1'),
      n,
      total,
    }));
    e.distinct = r.vvDistinct;
    e.by = by;
  } catch (_e) {
    e.options = [];
  }
  renderDesigner();
}

function compactNumber(n) {
  const a = Math.abs(n);
  if (a >= 1e12) return (n / 1e12).toFixed(1) + 'T';
  if (a >= 1e9) return (n / 1e9).toFixed(1) + 'B';
  if (a >= 1e6) return (n / 1e6).toFixed(1) + 'M';
  if (a >= 1e3) return (n / 1e3).toFixed(1) + 'k';
  return String(Math.round(n * 100) / 100);
}

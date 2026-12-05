// ── Chart components: the rows a component is drawn from ─────────
// A component takes a table; which rows of it to draw is said at the call.
// When a component saved from a filtered chart is drawn from another table,
// the filter is carried where it fits, so the same kind of rows are left
// out there too, and shown, so it can be removed.

/* The filters of the chart a component was saved from, as they apply to
another table. Only what was left out is carried: where the table's values
are mostly countries that becomes the values that are not countries (which
is what such a filter was for), otherwise the left-out values the table has.
A filter that narrowed the chart (only these values, only this range) was a
choice about that chart: it is offered, not applied. A filter on a column
the table lacks cannot apply, and is reported.
Returns {filters, derived, offered, absent}. */
function carryFilters(original, columns, valuesOf) {
  const out = { filters: [], derived: [], offered: [], absent: [] };
  for (const f of original || []) {
    const col = (columns || []).find((c) => c.name === f.column);
    if (!col) {
      out.absent.push(f.column);
      continue;
    }
    if (f.mode !== 'notIn') {
      const fits = f.mode === 'range' ? isNumericColumn(col) : true;
      if (fits) out.offered.push(Object.assign({}, f));
      continue;
    }
    const present = valuesOf(f.column) || [];
    const totals = likelyTotals(present);
    const byRule = totals.why === 'not countries';
    const values = byRule ? totals.values : f.values.filter((v) => present.includes(v));
    if (!values.length) continue;
    out.filters.push({ column: f.column, mode: 'notIn', values });
    if (byRule) out.derived.push(f.column);
  }
  return out;
}

// The filters on the table a component was saved from.
function componentSavedFilters(f) {
  const tbl = (f.params.find((p) => p.kind === 'table') || {}).value;
  const data = parseChartData(tbl);
  return data ? data.filters : [];
}

// Work out the filters for the table now chosen, once per table, unless the
// person has already changed them or they came from the cell being edited.
async function reuseCarryFilters(f) {
  if (f.filtersFor === f.table) return;
  f.filtersFor = f.table;
  const saved = componentSavedFilters(f);
  const from = (parseChartData((f.params.find((p) => p.kind === 'table') || {}).value) || {}).base;
  f.carry = { derived: [], offered: [], absent: [] };
  if (!saved.length || from === f.table) {
    f.filters = from === f.table ? saved.map((x) => Object.assign({}, x)) : [];
    return;
  }
  const values = {};
  for (const s of saved.filter((x) => x.mode !== 'range')) {
    if (!(f.cols[f.table] || []).some((c) => c.name === s.column)) continue;
    try {
      const r = await api(
        'GET',
        'viz/values?binding=' +
          encodeURIComponent(f.table) +
          '&column=' +
          encodeURIComponent(s.column)
      );
      values[s.column] = (r.vvValues || []).map(([v]) => String(v).replace(/^"(.*)"$/, '$1'));
    } catch (_e) {
      values[s.column] = [];
    }
  }
  f.carry = carryFilters(saved, f.cols[f.table] || [], (c) => values[c]);
  f.filters = f.carry.filters;
}

// The rows this drawing leaves out and why, what of the saved chart's
// filters was not applied, and the way to draw every row.
function renderReuseFilters(f) {
  const filters = f.filters || [];
  const carry = f.carry || { derived: [], offered: [], absent: [] };
  if (!filters.length && !carry.offered.length && !carry.absent.length) return null;
  const box = document.createElement('div');
  box.className = 'filter-box';
  const say = (text) => {
    const n = document.createElement('div');
    n.className = 'design-hint';
    n.textContent = text;
    box.appendChild(n);
  };
  filters.forEach((flt, i) => {
    say(
      carry.derived.includes(flt.column)
        ? 'Left out, worked out for ' +
            f.table +
            ': the ' +
            flt.values.length +
            ' ' +
            flt.column +
            ' values that are not countries.'
        : 'Rows of ' + f.table + ' this chart draws:'
    );
    const row = document.createElement('div');
    row.className = 'filter-row';
    const text = document.createElement('span');
    text.textContent = filterSummary(flt);
    row.append(
      text,
      designButton('Remove', () => {
        f.filters = filters.filter((_x, j) => j !== i);
        renderDesigner();
      })
    );
    box.appendChild(row);
  });
  if (carry.offered.length)
    say('Not carried from the saved chart, since they were choices about that chart:');
  carry.offered.forEach((flt, i) => {
    const row = document.createElement('div');
    row.className = 'filter-row';
    const text = document.createElement('span');
    text.textContent = filterSummary(flt);
    row.append(
      text,
      designButton('Apply', () => {
        f.filters = filters.concat([flt]);
        carry.offered.splice(i, 1);
        renderDesigner();
      })
    );
    box.appendChild(row);
  });
  if (carry.absent.length)
    say(
      "The saved chart's filter on " +
        carry.absent.join(', ') +
        ' does not apply: ' +
        f.table +
        ' has no such column.' +
        (filters.length ? '' : ' All rows are drawn.')
    );
  if (filters.length)
    box.appendChild(
      designButton('Use all rows', () => {
        f.filters = [];
        renderDesigner();
      })
    );
  return box;
}

// A part that colours by more values than can be told apart.
function reuseColorWarning(f) {
  const p = f.params.find((x) => x.kind === 'column' && /^color/.test(x.name));
  const col = p && (f.cols[f.table] || []).find((c) => c.name === f.values[p.name]);
  if (!col || fewEnoughToColor(col) || isNumericColumn(col)) return null;
  const n = document.createElement('div');
  n.className = 'design-hint chart-advice';
  n.textContent =
    col.name +
    ' has ' +
    col.distinct +
    ' values: that many colours cannot be told apart. Choose another column for Color.';
  return n;
}

// The call the form writes: the component, its parts, and its table.
function reuseSource(f) {
  const fn = f.component.ciExports[0];
  const args = f.params.map((p) => {
    if (p.kind === 'column') return '(DT.col @' + hsString(f.values[p.name] || '') + ')';
    if (p.kind === 'text') return hsString(f.values[p.name] || '');
    return printChartData({ ref: f.table, filters: f.filters || [] });
  });
  return (
    'import qualified DataFrame.Typed as DT\nimport ' +
    f.component.ciModule +
    '\n\n' +
    [fn].concat(args).join(' ')
  );
}

// Write the call into its cell (a new one at the end, or the one being
// edited) and run it.
async function runReuse() {
  const f = reuseForm;
  if (!f) return;
  const src = reuseSource(f);
  let id = f.cellId;
  if (id == null) {
    id = await addCell(lastCellId(), 'CodeCell', 'Haskell', src);
    await api('POST', 'run/' + id).catch(() => {});
  } else {
    if (editors[id]) editors[id].setValue(src);
    await api('PUT', `cell/${id}`, { ucSource: src });
  }
  // The form stays on the cell it drew, so the panel and the chart agree and
  // the next change updates this chart in place.
  f.cellId = id;
  f.drawn = true;
  renderDesigner();
  const el = document.querySelector(`.cell[data-id="${id}"]`);
  if (el) el.scrollIntoView({ block: 'center', behavior: 'smooth' });
  setStatus('drew ' + componentShortName(f.component) + ' from ' + f.table, 'ok');
}

// The different values of one column in a chart cell's drawing, or null
// when the cell has no chart or the chart does not draw that column.
function distinctInOutput(html, field) {
  const m = html && /class="sabela-viz-spec">([\s\S]*?)<\/script>/.exec(html);
  if (!m) return null;
  try {
    const rows = JSON.parse(m[1]).vegaLite.data.values || [];
    if (!rows.length || !(field in rows[0])) return null;
    return new Set(rows.map((r) => r[field])).size;
  } catch (_e) {
    return null;
  }
}

// The first `n` of the options (largest first) that are not totals.
function topKept(options, totals, n) {
  const skip = new Set(totals);
  return options
    .filter((o) => !skip.has(o.value))
    .slice(0, n)
    .map((o) => o.value);
}

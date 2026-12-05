// ── Visualize panel: the filter editor ───────────────────────────
// Choose a column, then the values to keep or leave out (text) or a range
// (numbers). Every choice is written to the chart as it is made, like the
// rest of the builder, so nothing here can be lost by clicking away. The
// second half of 26p.

function filterFromEdit(e) {
  if (e.mode === 'range') return { column: e.column, mode: 'range', min: e.min, max: e.max };
  return { column: e.column, mode: e.mode || 'notIn', values: [...e.values] };
}

/* A choice was made: put it in the chart's filters and write the chart. The
filter takes its place in the list the first time it says anything, and
leaves it when it says nothing again. Changes to one column's filter close
together are one step in the history. */
function filterEditChanged() {
  const e = designer.filterEdit;
  if (!e || !e.column) return;
  const f = filterFromEdit(e);
  const filters = (designer.source.filters || []).slice();
  if (filterIsSet(f)) {
    if (e.index == null) e.index = filters.push(f) - 1;
    else filters[e.index] = f;
  } else if (e.index != null) {
    filters.splice(e.index, 1);
    e.index = null;
  }
  designer.source.filters = filters;
  designer.actionLabel = 'Filtered rows by ' + e.column;
  // One sitting at this filter is one step in the history, however long.
  designer.actionKey = 'sitting:filter:' + designer.cellId + ':' + e.column + ':' + e.sitting;
  refreshFilterEffect(e);
  scheduleApply();
}

function closeFilterEditor() {
  designer.filterEdit = null;
  renderDesigner();
}

function renderFilterEditor() {
  const e = designer.filterEdit;
  const box = document.createElement('div');
  box.className = 'filter-editor join-form';
  const cols = filterableColumns().map((c) => [c.name, c.name]);
  // A filter being made can try any column; one that already filters is
  // that column's, and another column is another filter.
  if (e.column && filterIsSet(filterFromEdit(e))) {
    const fixed = document.createElement('div');
    fixed.className = 'filter-column';
    fixed.textContent = e.column;
    box.appendChild(joinRow('Column', fixed));
  } else
    box.appendChild(
      joinRow(
        'Column',
        joinSelect([['', 'Choose a column…']].concat(cols), e.column || '', (v) =>
          changeFilterColumn(e, v || null)
        )
      )
    );
  if (e.column && e.mode === 'range') box.appendChild(renderRangeInputs(e));
  else if (e.column) box.appendChild(renderValueChoices(e));
  const actions = document.createElement('div');
  actions.className = 'design-notice-actions';
  const done = designButton('Close', closeFilterEditor, 'primary');
  done.title = 'Close the filter. Your choices are already in the chart.';
  actions.appendChild(done);
  box.appendChild(actions);
  return box;
}

function renderRangeInputs(e) {
  const wrap = document.createElement('div');
  wrap.className = 'filter-range';
  const input = (key, placeholder) => {
    const i = document.createElement('input');
    i.type = 'number';
    i.placeholder = placeholder;
    i.value = e[key] == null ? '' : e[key];
    i.onchange = () => {
      e[key] = i.value;
      filterEditChanged();
    };
    return i;
  };
  wrap.append(
    joinRow('From (at least)', input('min', 'no lower limit')),
    joinRow('To (at most)', input('max', 'no upper limit'))
  );
  return wrap;
}

// What the ticks do, said under the list: how many, and the largest value
// on each side, which is where a wrong tick would show.
function filterEffectText(e) {
  const n = e.values.size;
  const total = e.distinct || (e.options || []).length;
  if (!n) return 'Nothing ticked yet: every row is drawn.';
  const ticked = (e.options || []).find((o) => e.values.has(o.value));
  const other = (e.options || []).find((o) => !e.values.has(o.value));
  const out = e.mode === 'in' ? other : ticked;
  const kept = e.mode === 'in' ? ticked : other;
  return (
    (e.mode === 'in' ? n : total - n) +
    ' of ' +
    total +
    ' drawn.' +
    (kept ? ' Largest drawn: ' + kept.value + '.' : '') +
    (out ? ' Largest left out: ' + out.value + '.' : '')
  );
}

function refreshFilterEffect(e) {
  const effect = document.getElementById('filter-effect');
  if (effect) effect.textContent = filterEffectText(e);
}

function renderValueChoices(e) {
  const wrap = document.createElement('div');
  wrap.className = 'filter-values';
  wrap.appendChild(
    joinRow(
      'Rows to draw',
      joinSelect(
        [
          ['notIn', 'All except the ticked'],
          ['in', 'Only the ticked'],
        ],
        e.mode,
        (v) => {
          e.mode = v;
          filterEditChanged();
        }
      )
    )
  );
  if (!e.options) {
    const wait = document.createElement('div');
    wait.className = 'design-hint';
    wait.textContent = 'Reading the values of ' + e.column + '…';
    wrap.appendChild(wait);
    return wrap;
  }
  const list = document.createElement('div');
  list.className = 'filter-list';
  const draw = () => drawFilterList(e, list);
  const search = document.createElement('input');
  search.type = 'text';
  search.placeholder = 'Search ' + (e.distinct || e.options.length) + ' values';
  search.value = e.search;
  search.oninput = () => {
    e.search = search.value;
    draw();
  };
  draw();
  const effect = document.createElement('div');
  effect.className = 'design-hint filter-effect';
  effect.id = 'filter-effect';
  effect.textContent = filterEffectText(e);
  const hint = document.createElement('div');
  hint.className = 'design-hint';
  hint.textContent = e.by
    ? 'Ticked values first, then the largest total of ' + e.by + '.'
    : 'Ticked values first, then the most rows.';
  wrap.append(renderFilterBulk(e, draw), search, hint, list, effect);
  return wrap;
}

// The list, with what is ticked gathered at the top under its own heading,
// so a suggestion's ticks are in front of the reader, not scattered below.
function drawFilterList(e, list) {
  const top = list.scrollTop;
  list.innerHTML = '';
  const q = e.search.toLowerCase();
  const shown = e.options.filter((x) => !q || x.value.toLowerCase().includes(q));
  const ticked = shown.filter((o) => e.values.has(o.value));
  const rest = shown.filter((o) => !e.values.has(o.value));
  const heading = (text) => {
    const h = document.createElement('div');
    h.className = 'filter-heading';
    h.textContent = text;
    list.appendChild(h);
  };
  if (ticked.length) heading((e.mode === 'in' ? 'Drawn' : 'Left out') + ' (' + e.values.size + ')');
  ticked.slice(0, 300).forEach((o) => list.appendChild(filterOptionRow(e, o, list)));
  if (ticked.length && rest.length) heading(e.mode === 'in' ? 'Not drawn' : 'Drawn');
  rest.slice(0, 200).forEach((o) => list.appendChild(filterOptionRow(e, o, list)));
  list.scrollTop = top;
}

function filterOptionRow(e, o, list) {
  const row = document.createElement('label');
  row.className = 'filter-option';
  const cb = document.createElement('input');
  cb.type = 'checkbox';
  cb.checked = e.values.has(o.value);
  cb.onchange = () => {
    if (cb.checked) e.values.add(o.value);
    else e.values.delete(o.value);
    drawFilterList(e, list);
    filterEditChanged();
  };
  const name = document.createElement('span');
  name.className = 'filter-option-name';
  name.textContent = o.value;
  const meta = document.createElement('span');
  meta.className = 'filter-option-meta';
  meta.textContent =
    o.n + (o.n === 1 ? ' row' : ' rows') + (e.by ? ' · ' + compactNumber(o.total) : '');
  row.append(cb, name, meta);
  return row;
}

// Ticking many at once: what the values themselves say are totals, the top
// few, everything the search shows, or none.
function renderFilterBulk(e, redraw) {
  const row = document.createElement('div');
  row.className = 'filter-bulk';
  const shown = () => {
    const q = e.search.toLowerCase();
    return e.options.filter((x) => !q || x.value.toLowerCase().includes(q));
  };
  const tick = (values) => {
    for (const v of values) e.values.add(v);
    redraw();
    filterEditChanged();
  };
  const sug = likelyTotals(e.options.map((o) => o.value));
  if (sug.values.length) {
    const countries = sug.why === 'not countries';
    const what = countries ? ' that are not countries' : ' named as totals';
    const used = e.mode !== 'in' && sug.values.every((v) => e.values.has(v));
    const b = designButton(
      used
        ? '✓ The ' + sug.values.length + what + ' are left out'
        : 'Tick the ' + sug.values.length + what,
      () => tick(sug.values)
    );
    b.disabled = used;
    b.title = countries
      ? 'Most values here are countries. This ticks the rest: regions, income groups and other groupings. They are listed at the top once ticked.'
      : 'Ticks the values that are exactly a word for a total. They are listed at the top once ticked.';
    row.appendChild(b);
  }
  // "Top 10" means the ten largest things, not the ten largest rows: totals
  // of other rows are skipped, and the chart draws only the ones chosen.
  for (const n of [5, 10, 25])
    if (e.options.length > n) {
      const b = designButton('Keep top ' + n, () => {
        e.mode = 'in';
        e.values = new Set(topKept(shown(), sug.values, n));
        renderDesigner();
        filterEditChanged();
      });
      b.title = 'Draw only the ' + n + ' largest, leaving out rows that are totals of others';
      row.appendChild(b);
    }
  row.append(
    designButton('All shown', () =>
      tick(
        shown()
          .slice(0, 400)
          .map((o) => o.value)
      )
    ),
    designButton('Clear', () => {
      e.values.clear();
      redraw();
      filterEditChanged();
    })
  );
  return row;
}

/* The filter being edited is moved to another column: it stops filtering
the old one. If that column has a filter already, that one is edited, since
a column has one filter. */
function changeFilterColumn(e, column) {
  const filters = (designer.source.filters || []).slice();
  if (e.index != null) {
    filters.splice(e.index, 1);
    designer.source.filters = filters;
    designer.actionLabel = 'Changed the filter to ' + (column || 'no column');
    scheduleApply();
  }
  const existing = column ? filters.findIndex((f) => f.column === column) : -1;
  if (existing >= 0) return openFilterEditor(column, existing);
  e.column = column;
  e.values = new Set();
  e.options = null;
  e.mode = null;
  e.index = null;
  e.min = '';
  e.max = '';
  if (column) loadFilterValues();
  else renderDesigner();
}

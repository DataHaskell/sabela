// ── Visualize panel: saved charts ────────────────────────────────
// A chart saved as a component is a function of a table, its columns and
// its title. This is the form that calls one: pick the table, say which of
// its columns play each part, and the cell written is that one call. The
// same form reopens on such a cell, so a saved chart stays editable here.

function chartComponents() {
  return (componentsList || []).filter((c) => c.ciKind === 'chart' && (c.ciParams || []).length);
}

async function refreshChartComponents() {
  try {
    componentsList = await api('GET', 'components');
  } catch (_e) {
    /* offline; keep what is known */
  }
}

// "yCol column:number Assault" → {name:'yCol', kind:'column', need:'number',
// value:'Assault'}. `need` is the kind of value the part must hold; a line
// written before kinds were recorded has none and accepts any column.
function chartParams(c) {
  return (c.ciParams || []).map((p) => {
    const [name, kindTok, ...rest] = p.split(' ');
    const [kind, need, how] = (kindTok || '').split(':');
    return { name, kind, need: need || 'any', how: how || '', value: rest.join(' ') };
  });
}

function componentShortName(c) {
  return c.ciModule.replace(/^Components\./, '');
}

// What each part of a saved chart is called in the form.
function reuseLabel(p) {
  if (p.kind === 'text') return 'Title';
  p = Object.assign({ need: 'any', how: '' }, p);
  const combined = { sum: ' the chart adds up', mean: ' the chart averages' }[p.how] || '';
  const needs =
    ({ number: ', a number', text: ', text', time: ', a date' }[p.need] || '') + combined;
  const part = p.name.replace(/Col\d*$/, '');
  const known = { x: 'X axis', y: 'Y axis', color: 'Color', size: 'Size', theta: 'Size of slice' };
  return (
    (known[part] || part.charAt(0).toUpperCase() + part.slice(1)) + ' (was ' + p.value + needs + ')'
  );
}

// The button that saves the chart being edited, and the list of saved ones.
function renderSavedCharts() {
  const box = document.createElement('div');
  box.className = 'saved-charts';
  if (designer.cellId != null) {
    const save = designButton('Save chart as a component…', () => startExtract(designer.cellId));
    save.title = 'A chart component is this chart as a reusable piece: drawn from any table';
    box.appendChild(save);
  }
  if (typeof componentsOffModule !== 'undefined' && componentsOffModule) {
    const off = document.createElement('div');
    off.className = 'design-hint';
    off.textContent =
      'Components are off: ' +
      componentsOffModule.replace(/^Components\./, '') +
      ' does not build. Fix or remove it (see the notice above the notebook) to use them.';
    box.appendChild(off);
  }
  for (const c of chartComponents()) {
    const b = designButton(componentShortName(c), () => openReuseForm(c));
    b.title = 'Draw the chart component ' + componentShortName(c) + ' from a table you choose';
    box.appendChild(b);
  }
  return box.children.length ? box : null;
}

async function openReuseForm(c, prefill) {
  const panel = document.getElementById('right-panel');
  if (panel.classList.contains('collapsed')) panel.classList.remove('collapsed');
  switchTab('design');
  designer.sources = await listVizSources();
  const tables = joinableSources();
  const params = chartParams(c);
  const chosen = designer.source && tables.find((t) => t.ref === designer.source.ref);
  const nextReuse = {
    component: c,
    params,
    values: Object.assign({}, prefill ? prefill.values : {}),
    table: (prefill && prefill.table) || (chosen ? chosen.ref : tables[0] && tables[0].ref),
    cellId: prefill ? prefill.cellId : null,
    cols: {},
    filters: prefill && prefill.filters ? prefill.filters : [],
    // Filters read from the cell being edited are that cell's own.
    filtersFor: prefill && prefill.filters ? prefill.table : null,
  };
  if (typeof dispatchPanel === 'function') dispatchPanel({ type: 'OpenReuse', reuse: nextReuse });
  else reuseForm = nextReuse;
  renderDesigner();
  await reuseLoadColumns();
}

// Leaving the form goes to the list of tables and components, not back to
// whatever chart the panel happened to be on before.
function closeReuseForm() {
  goNewChart();
}

// The columns of the chosen table a part may hold: only the right kind.
function reuseOptions(f, p) {
  return (f.cols[f.table] || []).filter((c) => p.need === 'any' || columnKind(c) === p.need);
}

/* Fill each column part from the chosen table. The table the chart was
saved from says what each part was (a measure, a category, a label), and the
closest column of the new table is offered: the same name, else the same
role, else the same kind of value. */
async function reuseLoadColumns() {
  const f = reuseForm;
  if (!f || !f.table || f.loading) return;
  f.loading = true;
  try {
    if (!f.cols[f.table]) f.cols[f.table] = await fetchBindingColumns(f.table);
  } finally {
    f.loading = false;
  }
  if (reuseForm !== f) return;
  // The kernel cannot say yet (it is restarting, or the table has not run):
  // mark pending and let SSE cellResult / executionDone retry reactively.
  if (!f.cols[f.table].length) {
    delete f.cols[f.table];
    f.pending = true;
    return renderDesigner();
  }
  f.pending = false;
  await reuseCarryFilters(f);
  const fromExpr = (f.params.find((p) => p.kind === 'table') || {}).value;
  const fromData = parseChartData(fromExpr);
  const from = fromData ? fromData.base : fromExpr;
  if (from && !f.cols[from]) f.cols[from] = await fetchBindingColumns(from);
  if (reuseForm !== f) return;
  const used = new Set();
  const parts = f.params.filter((p) => p.kind === 'column');
  for (const p of f.params)
    if (p.kind === 'text' && f.values[p.name] == null) f.values[p.name] = p.value;
  const has = (p, name) => reuseOptions(f, p).some((c) => c.name === name);
  // A part keeps what was chosen for it, then takes the column of its own
  // name; only then are the remaining parts given the closest free column,
  // so no column is proposed for two parts.
  const settle = (p, name) => {
    f.values[p.name] = name;
    used.add(name);
  };
  const open = [];
  for (const p of parts) {
    if (has(p, f.values[p.name]) && !used.has(f.values[p.name])) settle(p, f.values[p.name]);
    else if (has(p, p.value) && !used.has(p.value)) settle(p, p.value);
    else open.push(p);
  }
  for (const p of open) {
    const was = (f.cols[from] || []).find((c) => c.name === p.value) || { name: p.value };
    const pick = pickLike(was, reuseOptions(f, p), used, p.need);
    if (pick && !used.has(pick.name)) settle(p, pick.name);
    else f.values[p.name] = undefined;
  }
  renderDesigner();
}

// The part still waiting for a column, if any, and why it was not filled in.
function reuseProblem(f) {
  for (const p of f.params) {
    if (p.kind !== 'column' || f.values[p.name]) continue;
    const label = reuseLabel(p).replace(/ \(was .*$/, '');
    return reuseOptions(f, p).length
      ? f.table +
          ' has no column that plainly takes the place of ' +
          p.value +
          '. Choose the column for ' +
          label +
          '.'
      : f.table + ' has no column of the kind ' + label + ' needs. Choose another table.';
  }
  return '';
}

function renderReuseForm() {
  const f = reuseForm;
  const box = document.createElement('div');
  box.className = 'join-form';
  const head = document.createElement('div');
  head.className = 'design-head';
  const title = document.createElement('span');
  title.className = 'design-title';
  title.textContent = 'Chart component: ' + componentShortName(f.component);
  head.append(title, newChartButton());
  box.appendChild(head);
  const tables = joinableSources().map((s) => [s.ref, s.ref]);
  // The table the chart is drawn from is always among the choices.
  if (f.table && !tables.some(([t]) => t === f.table)) tables.unshift([f.table, f.table]);
  if (!tables.length) {
    const none = renderRunHint() || document.createElement('div');
    if (!none.textContent) {
      none.className = 'design-hint';
      none.textContent = 'Load a table first (Data tab), then choose it here.';
    }
    box.append(none, designButton('Cancel', closeReuseForm));
    return box;
  }
  box.appendChild(
    joinRow(
      'Table',
      joinSelect(tables, f.table, (v) => {
        f.table = v;
        f.values = {};
        reuseLoadColumns();
      })
    )
  );
  const loaded = (f.cols[f.table] || []).length > 0;
  if (f.pending) {
    const wait = document.createElement('div');
    wait.className = 'design-hint flow-wait';
    wait.textContent =
      'Checking the columns of ' + f.table + '… The choices below are what the chart uses now.';
    box.appendChild(wait);
  }
  const rows = renderReuseFilters(f);
  for (const p of f.params) {
    if (p.kind === 'column')
      box.appendChild(
        joinRow(
          reuseLabel(p),
          joinSelect(
            (f.values[p.name] ? [] : [['', 'Choose a column…']]).concat(
              loaded
                ? reuseOptions(f, p).map((c) => [c.name, c.name])
                : f.values[p.name]
                  ? [[f.values[p.name], f.values[p.name]]]
                  : []
            ),
            f.values[p.name] || '',
            (v) => {
              f.values[p.name] = v || undefined;
              renderDesigner();
            }
          )
        )
      );
    else if (p.kind === 'text') box.appendChild(joinRow(reuseLabel(p), reuseTextInput(f, p)));
  }
  if (rows) box.appendChild(rows);
  const tooMany = loaded ? reuseColorWarning(f) : null;
  if (tooMany) box.appendChild(tooMany);
  const problem = loaded ? reuseProblem(f) : '';
  if (problem) {
    const err = document.createElement('div');
    err.className = 'modal-error';
    err.textContent = problem;
    box.appendChild(err);
  }
  if (f.drawn) {
    const done = document.createElement('div');
    done.className = 'design-hint';
    done.append('Drawn in the notebook — ', flowLink('show the chart', f.cellId), '.');
    box.appendChild(done);
  }
  const go = designButton(f.cellId == null ? 'Draw chart' : 'Update chart', runReuse, 'primary');
  go.disabled = !loaded || !!problem;
  const actions = document.createElement('div');
  actions.className = 'design-notice-actions';
  actions.append(go, designButton(f.cellId == null ? 'Cancel' : 'Close', closeReuseForm));
  const src = designButton('Open its code', () =>
    showFilePreview(f.component.ciPath.split('/').pop(), f.component.ciPath)
  );
  actions.appendChild(src);
  box.appendChild(actions);
  return box;
}

function reuseTextInput(f, p) {
  const input = document.createElement('input');
  input.type = 'text';
  input.value = f.values[p.name] == null ? p.value : f.values[p.name];
  input.oninput = () => (f.values[p.name] = input.value);
  return input;
}

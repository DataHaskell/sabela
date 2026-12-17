// ── Visualize panel: joining two tables ──────────────────────────
// Two typed tables, the column each is matched on, and which rows to keep
// become one cell of plain dataframe code; the result is then charted like
// any other table. A column both tables share, other than the key, is
// renamed on the right side so neither value is lost.

const JOIN_KINDS = [
  ['innerJoin', 'Only rows found in both tables'],
  ['leftJoin', 'Every row of the first table'],
  ['rightJoin', 'Every row of the second table'],
  ['fullOuterJoin', 'Every row of both tables'],
];

function joinableSources() {
  return designer.sources.filter((s) => s.kind === 'binding' && !s.disabled && !s.untyped);
}

// The way in: listed under the tables, enabled once there are two to join.
function renderJoinEntry() {
  const n = joinableSources().length;
  const b = designButton('Join two tables…', () => openJoinForm());
  b.className += ' data-refresh';
  b.disabled = n < 2;
  b.title =
    n < 2
      ? 'Load a second table first: joining needs two'
      : 'Combine two tables on a column they share, then chart the result';
  return b;
}

async function openJoinForm() {
  const panel = document.getElementById('right-panel');
  if (panel.classList.contains('collapsed')) panel.classList.remove('collapsed');
  switchTab('design');
  designer.sources = await listVizSources();
  const tables = joinableSources();
  if (tables.length < 2) {
    setStatus('joining needs two loaded tables; load them from the Data tab first', 'error');
    renderDesigner();
    return;
  }
  if (typeof dispatchPanel === 'function') {
    dispatchPanel({ type: 'OpenJoin', left: tables[0].ref, right: tables[1].ref, how: 'innerJoin' });
  } else {
    joinForm = { left: tables[0].ref, right: tables[1].ref, how: 'innerJoin', cols: {}, error: '' };
  }
  renderDesigner();
  await joinLoadColumns();
}

function closeJoinForm() {
  if (typeof dispatchPanel === 'function') dispatchPanel({ type: 'CloseJoin' });
  else joinForm = null;
  renderDesigner();
}

// Ask the kernel for both tables' columns and settle on the keys: pairs of
// columns, one from each table, that a row must agree on to be matched.
async function joinLoadColumns() {
  const f = joinForm;
  if (!f) return;
  for (const ref of [f.left, f.right])
    if (!f.cols[ref]) f.cols[ref] = await fetchBindingColumns(ref);
  if (joinForm !== f) return;
  const l = f.cols[f.left] || [];
  const r = f.cols[f.right] || [];
  const has = (cols, n) => cols.some((c) => c.name === n);
  f.keys = (f.keys || []).filter(([a, b]) => has(l, a) && has(r, b));
  if (!f.keys.length) f.keys = joinGuessKeys(l, r);
  if (!f.nameEdited) f.name = joinDefaultName(f.left, f.right);
  renderDesigner();
  await joinMeasure(true);
}

function joinDefaultName(left, right) {
  const taken = new Set(
    (notebook ? notebook.nbCells : []).flatMap((c) => cellBindingNames(c.cellId))
  );
  const both = left + '_' + right;
  const base = both.length > 24 ? 'joined' : both;
  let name = base;
  for (let i = 2; taken.has(name); i++) name = base + i;
  return name;
}

function joinSelect(options, current, onChange) {
  const s = document.createElement('select');
  for (const [value, label] of options) {
    const o = document.createElement('option');
    o.value = value;
    o.textContent = label;
    if (value === current) o.selected = true;
    s.appendChild(o);
  }
  s.onchange = () => onChange(s.value);
  return s;
}

function joinRow(label, control) {
  const row = document.createElement('label');
  row.className = 'design-opt';
  const l = document.createElement('span');
  l.className = 'design-label';
  l.textContent = label;
  row.append(l, control);
  return row;
}

function renderJoinForm() {
  const f = joinForm;
  const box = document.createElement('div');
  box.className = 'join-form';
  const tables = joinableSources().map((s) => [s.ref, s.ref]);
  const retable = (side) => (v) => {
    f[side] = v;
    f.keys = [];
    f.keysEdited = false;
    f.estimate = null;
    joinLoadColumns();
  };
  box.append(
    joinRow('First table', joinSelect(tables, f.left, retable('left'))),
    joinRow('Second table', joinSelect(tables, f.right, retable('right')))
  );
  (f.keys || []).forEach((_k, i) => box.appendChild(renderJoinKey(f, i)));
  const more = designButton('＋ Also match on another column', () => {
    const next = joinUnmatchedShared(f)[0];
    const l = f.cols[f.left] || [];
    const r = f.cols[f.right] || [];
    if (next) f.keys.push([next[0].name, next[1].name]);
    else if (l[0] && r[0]) f.keys.push([l[0].name, r[0].name]);
    f.keysEdited = true;
    renderDesigner();
    joinMeasure(false);
  });
  more.className += ' data-refresh';
  box.appendChild(more);
  box.appendChild(
    joinRow(
      'Keep',
      joinSelect(JOIN_KINDS, f.how, (v) => {
        f.how = v;
      })
    )
  );
  const name = document.createElement('input');
  name.type = 'text';
  name.spellcheck = false;
  name.value = f.name || '';
  name.oninput = () => {
    f.name = name.value.trim();
    f.nameEdited = true;
  };
  box.appendChild(joinRow('Name the result', name));
  const problem = joinProblem(f);
  if (!problem) for (const n of joinNotes(f)) box.appendChild(n);
  const err = document.createElement('div');
  err.className = 'modal-error';
  err.textContent = f.error || problem || '';
  const go = designButton('Join and chart', () => runJoin(), 'primary');
  go.disabled = !!problem;
  const actions = document.createElement('div');
  actions.className = 'design-notice-actions';
  actions.append(go, designButton('Cancel', closeJoinForm));
  box.append(err, actions);
  return box;
}

// One pair of columns the rows must agree on.
function renderJoinKey(f, i) {
  const names = (cols) => cols.map((c) => [c.name, c.name]);
  const left = f.cols[f.left] || [];
  const picked = left.find((c) => c.name === f.keys[i][0]);
  // Only columns holding the same type as the first table's pick can match.
  const right = (f.cols[f.right] || []).filter(
    (c) => !picked || baseType(c) === baseType(picked) || c.name === f.keys[i][1]
  );
  const set = (side) => (v) => {
    f.keys[i][side] = v;
    f.keysEdited = true;
    if (side === 0) {
      const now = left.find((c) => c.name === v);
      const ok = (f.cols[f.right] || []).filter((c) => now && baseType(c) === baseType(now));
      if (!ok.some((c) => c.name === f.keys[i][1]) && ok[0])
        f.keys[i][1] = (ok.find((c) => c.name === v) || ok[0]).name;
    }
    renderDesigner();
    joinMeasure(false);
  };
  const row = document.createElement('div');
  row.className = 'join-key';
  row.append(
    joinRow(
      (i ? 'and ' : 'Match ') + f.left + ' column',
      joinSelect(names(left), f.keys[i][0], set(0))
    ),
    joinRow('with ' + f.right + ' column', joinSelect(names(right), f.keys[i][1], set(1)))
  );
  if (i > 0) {
    const drop = designButton('Remove', () => {
      f.keys.splice(i, 1);
      f.keysEdited = true;
      renderDesigner();
      joinMeasure(false);
    });
    drop.className += ' data-refresh';
    row.appendChild(drop);
  }
  return row;
}

// What the join will do that the form's fields do not say: which columns
// get renamed, and which shared columns are left unmatched.
function joinNotes(f) {
  const hint = (text) => {
    const n = document.createElement('div');
    n.className = 'design-hint';
    n.textContent = text;
    return n;
  };
  const out = [];
  const rightKeys = new Set(f.keys.map(([, b]) => b));
  const renames = joinRenames(f).filter(([from]) => !rightKeys.has(from));
  const leftRenames = joinLeftRenames(f);
  const est = joinEstimateNote(f);
  if (est) out.push(est);
  if (renames.length || leftRenames.length)
    out.push(
      hint(
        'Both tables have ' +
          [...new Set(leftRenames.concat(renames).map(([from]) => from))].join(', ') +
          '. In the result each copy is named after its table: ' +
          leftRenames
            .concat(renames)
            .map(([, to]) => to)
            .join(', ') +
          '.'
      )
    );
  return out;
}

// Why this join cannot be written yet, or '' when it can.
function joinProblem(f) {
  if (f.left === f.right) return 'Pick two different tables.';
  if (!(f.keys || []).length) return 'Reading the columns of both tables…';
  const lefts = f.keys.map(([a]) => a);
  const rights = f.keys.map(([, b]) => b);
  if (new Set(lefts).size < lefts.length || new Set(rights).size < rights.length)
    return 'A column is matched twice. Pick a different column or remove the repeat.';
  for (const [a, b] of f.keys) {
    const l = (f.cols[f.left] || []).find((c) => c.name === a);
    const r = (f.cols[f.right] || []).find((c) => c.name === b);
    if (!l || !r) return 'Reading the columns of both tables…';
    if (l.raw && r.raw && l.raw !== r.raw)
      return (
        a +
        ' and ' +
        b +
        ' hold different kinds of values (' +
        l.raw +
        ' and ' +
        r.raw +
        '), so no rows would match. Pick columns of the same kind.'
      );
  }
  if (!/^[a-z_][\w']*$/.test(f.name || '')) return 'The name must start with a lowercase letter.';
  return '';
}

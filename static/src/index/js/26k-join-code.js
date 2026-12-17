// ── Joining two tables: the code the form writes ─────────────────

/* A column both tables have, other than a key, would otherwise arrive twice
under one name. Each copy takes its table's name as a suffix (Value_gdp,
Value_population), so the result says where every number came from. */
function joinClashes(f) {
  const leftKeys = new Set(f.keys.map(([a]) => a));
  const rightKeys = new Set(f.keys.map(([, b]) => b));
  const rightNames = new Set((f.cols[f.right] || []).map((c) => c.name));
  return (f.cols[f.left] || [])
    .map((c) => c.name)
    .filter((n) => rightNames.has(n) && !leftKeys.has(n) && !rightKeys.has(n));
}

function joinSuffixed(names, table, taken) {
  return names.map((n) => {
    let to = n + '_' + table;
    while (taken.has(to)) to += '_';
    taken.add(to);
    return [n, to];
  });
}

// The renames the first table needs: its copies of the shared columns.
function joinLeftRenames(f) {
  const taken = new Set([...(f.cols[f.left] || []), ...(f.cols[f.right] || [])].map((c) => c.name));
  return joinSuffixed(joinClashes(f), f.left, taken);
}

/* The renames the second table needs, in order: its copies of the shared
columns, any column that would collide with one of the first table's keys,
then each of its keys takes the first table's key name. */
function joinRenames(f) {
  const leftNames = new Set((f.cols[f.left] || []).map((c) => c.name));
  const rightKeys = new Set(f.keys.map(([, b]) => b));
  const taken = new Set([...leftNames, ...(f.cols[f.right] || []).map((c) => c.name)]);
  joinLeftRenames(f).forEach(([, to]) => taken.add(to));
  const clash = (f.cols[f.right] || [])
    .map((c) => c.name)
    .filter((n) => leftNames.has(n) && !rightKeys.has(n));
  const out = joinSuffixed(clash, f.right, taken);
  for (const [a, b] of f.keys) if (a !== b) out.push([b, a]);
  return out;
}

function hsString(s) {
  return '"' + s.replace(/\\/g, '\\\\').replace(/"/g, '\\"') + '"';
}

// A table with its renames written under it, one step a line.
function joinOperand(table, renames, indent) {
  if (!renames.length) return table;
  const steps = renames
    .map(([from, to]) => indent + '    |> DT.rename @' + hsString(from) + ' @' + hsString(to))
    .join('\n');
  return '( ' + table + '\n' + steps + '\n' + indent + ')';
}

/* The join as dataframe code: each table is renamed first, one step a line,
so the cell reads top to bottom as what happens to it. */
function joinSource(f) {
  const left = joinLeftRenames(f);
  const right = joinRenames(f);
  const keys = f.keys.map(([a]) => hsString(a)).join(', ');
  const head = 'import qualified DataFrame.Typed as DT\n';
  const fn = 'DT.' + f.how + " @'[" + keys + ']';
  if (!left.length && !right.length)
    return head + '\n' + f.name + ' <- pure (' + fn + ' ' + f.left + ' ' + f.right + ')';
  const pad = '          ';
  return (
    head +
    'import DataFrame ((|>))\n\n' +
    f.name +
    ' <-\n    pure $\n        ' +
    fn +
    '\n' +
    pad +
    joinOperand(f.left, left, pad) +
    '\n' +
    pad +
    joinOperand(f.right, right, pad)
  );
}

// Write the join cell at the end of the notebook via canonical Haskell codegen,
// run it, and open a new chart on the result just below it.
async function runJoin() {
  const f = joinForm;
  if (!f || joinProblem(f)) return;
  let plan;
  try {
    plan = await api('POST', 'viz/join', {
      left: f.left,
      right: f.right,
      leftCols: f.cols[f.left] || [],
      rightCols: f.cols[f.right] || [],
      keys: f.keys || [],
      how: f.how,
      name: f.name,
    });
  } catch (e) {
    f.error = e.message || String(e);
    renderDesigner();
    return;
  }
  if (plan.problem) {
    f.error = plan.problem;
    renderDesigner();
    return;
  }
  const id = await addCell(lastCellId(), 'CodeCell', 'Haskell', plan.source);
  await api('POST', 'run/' + id).catch(() => {});
  joinForm = null;
  setStatus('joined ' + f.left + ' and ' + f.right + ' as ' + f.name, 'ok');
  await openDesigner(null, { afterId: id, mark: 'bar' });
  designer.note = { text: 'Added a cell that joins the two tables as ' + f.name, cellId: id };
  designer.actionKey = 'join:' + f.name;
  await designerSetSource(
    { kind: 'binding', ref: f.name, label: f.name, columns: [], pair: plan.headlinePair || [] },
    true
  );
}

/* Ask the kernel how the chosen keys pair rows up: how many different key
combinations each table holds. While the keys are still the panel's own
guess and both tables repeat them, the next shared column that is not a
measure is added and the question asked again, so two yearly tables end up
matched on the country and the year without anyone asking. */
async function joinMeasure(mayExtend) {
  const f = joinForm;
  if (!f || !(f.keys || []).length) return;
  const stamp = (f.measuring = JSON.stringify([f.left, f.right, f.keys]));
  const [l, r] = await Promise.all([
    fetchBindingColumns(
      f.left,
      f.keys.map(([a]) => a)
    ),
    fetchBindingColumns(
      f.right,
      f.keys.map(([, b]) => b)
    ),
  ]);
  if (joinForm !== f || f.measuring !== stamp) return;
  const per = (t) => (t.keyDistinct ? t.sampled / t.keyDistinct : 1);
  f.estimate = { perLeft: per(l), perRight: per(r), rowsLeft: l.rows, rowsRight: r.rows };
  // A time column is what usually tells repeated rows apart, so it is tried
  // before any other shared column.
  const more = joinUnmatchedShared(f).filter(([a]) => columnRole(a) !== 'measure');
  const next = more.find(([a]) => columnRole(a) === 'time') || more[0];
  if (mayExtend && !f.keysEdited && next && per(l) > 1.5 && per(r) > 1.5) {
    f.keys.push([next[0].name, next[1].name]);
    renderDesigner();
    return joinMeasure(true);
  }
  renderDesigner();
}

// What the keys do to the size of the result, in words.
function joinEstimateNote(f) {
  const e = f.estimate;
  if (!e || !e.rowsLeft) return null;
  const n = Math.round(e.rowsLeft * e.perRight);
  const many = e.perLeft > 1.5 && e.perRight > 1.5;
  const box = document.createElement('div');
  box.className = many ? 'design-notice' : 'design-hint';
  const keys = f.keys.map(([a]) => a).join(' + ');
  box.textContent = many
    ? 'Each ' +
      keys +
      ' appears about ' +
      Math.round(e.perLeft) +
      ' times in ' +
      f.left +
      ' and ' +
      Math.round(e.perRight) +
      ' times in ' +
      f.right +
      ', and every pairing becomes a row: about ' +
      n.toLocaleString() +
      ' rows from ' +
      e.rowsLeft.toLocaleString() +
      ' and ' +
      e.rowsRight.toLocaleString() +
      '. If rows should pair one to one, also match on the column that tells them apart.'
    : 'The result will have about ' + n.toLocaleString() + ' rows.';
  return box;
}

// Columns named alike on both sides ("state" and "State") holding the same
// kind of value.
function joinSharedPairs(l, r) {
  const norm = (c) => c.name.toLowerCase().replace(/[^a-z0-9]/g, '');
  const pairs = [];
  for (const a of l)
    for (const b of r) if (norm(a) === norm(b) && baseType(a) === baseType(b)) pairs.push([a, b]);
  return pairs;
}

/* The first key to try: a shared column that names things (text, a label or
a category) before a shared time or id; never a measure, which two tables
share by name without sharing its values. With nothing shared, the first
pair of naming columns of the same type. More keys are added by joinMeasure
when this one alone would pair rows many to many. */
function joinGuessKeys(l, r) {
  const rank = { label: 0, category: 1, identifier: 2, time: 3, constant: 8, measure: 9 };
  const pairs = joinSharedPairs(l, r)
    .filter(([a]) => columnRole(a) !== 'measure')
    .sort((p, q) => rank[columnRole(p[0])] - rank[columnRole(q[0])]);
  if (pairs[0]) return [[pairs[0][0].name, pairs[0][1].name]];
  for (const a of l.filter((c) => columnKind(c) === 'text')) {
    const b = r.find((d) => baseType(d) === baseType(a) && columnRole(d) !== 'constant');
    if (b) return [[a.name, b.name]];
  }
  return l[0] && r[0] ? [[l[0].name, r[0].name]] : [];
}

// Shared columns the join does not match on; each is a way the result can
// grow, since rows then pair up whatever these hold.
function joinUnmatchedShared(f) {
  const l = f.cols[f.left] || [];
  const r = f.cols[f.right] || [];
  const keyed = new Set((f.keys || []).map(([a]) => a));
  return joinSharedPairs(l, r).filter(([a]) => !keyed.has(a.name));
}

// The measure each table is about, by the name it has in the joined table.
function joinHeadlinePair(f) {
  const renamed = new Map(joinRenames(f));
  const renamedLeft = new Map(joinLeftRenames(f));
  const keysL = new Set(f.keys.map(([a]) => a));
  const keysR = new Set(f.keys.map(([, b]) => b));
  const head = (cols, keys) =>
    headlineFirst(columnsByRole(cols.filter((c) => !keys.has(c.name))).measure)[0];
  const l = head(f.cols[f.left] || [], keysL);
  const r = head(f.cols[f.right] || [], keysR);
  return l && r ? [renamedLeft.get(l.name) || l.name, renamed.get(r.name) || r.name] : [];
}

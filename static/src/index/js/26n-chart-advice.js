// ── Visualize panel: saying what the chart is doing ──────────────
// Short notes under the chart types and the axes: when the chosen type
// suits the data poorly, when a change of type changed how values are
// combined, and what a sum is adding up.

function adviceColumn(enc) {
  return enc && designer.columns.find((c) => c.name === enc.field);
}

// A note, with the button that does what it suggests when there is one.
function adviceNote(note) {
  const n = document.createElement('div');
  n.className = 'design-hint chart-advice';
  n.textContent = typeof note === 'string' ? note : note.text + ' ';
  if (typeof note !== 'string') {
    n.appendChild(designButton(note.label, note.run));
    for (const [label, run] of note.more || []) n.append(' ', designButton(label, run));
  }
  return n;
}

// Why this chart type is a poor fit for these columns, or '' when it is not.
function markAdvice(spec) {
  const pie = spec.mark === 'arc';
  const x = adviceColumn(pie ? spec.color : spec.x);
  if (!x || x.distinct == null) return '';
  const role = columnRole(x);
  if (pie && x.distinct > 12)
    return (
      'A pie with ' + x.distinct + ' slices is hard to read. Bars compare ' + x.name + ' better.'
    );
  if (spec.mark === 'boxplot' && !repeats(x))
    return (
      'A box plot shows how values spread within each group, and here each ' +
      x.name +
      ' has one row, so every box is a single line. Use a column with a few repeating values, or bars.'
    );
  if ((spec.mark === 'line' || spec.mark === 'area') && role !== 'time' && !isNumericColumn(x))
    return (
      'A line suggests an order from left to right, and ' +
      x.name +
      ' has none. Bars compare its values without implying one.'
    );
  return '';
}

/* What a combined axis is combining. A sum over Year in a table that also
has a country column adds every country together; saying so is what lets a
reader notice when that includes rows that are themselves totals. */
function aggregateAdvice(spec) {
  const y = spec.mark === 'arc' ? spec.theta : spec.y;
  const x = adviceColumn(spec.mark === 'arc' ? spec.color : spec.x);
  if (!y || !y.aggregate || y.aggregate === 'count' || y.field === '*' || !x) return '';
  if (!x.sampled || !x.distinct || !repeats(x)) return '';
  // Counted over the whole table when its size is known, not the sample.
  const per = Math.round((x.rows || x.sampled) / x.distinct);
  const shown = new Set(specFields(spec));
  const split = columnsByRole(designer.columns)
    .category.concat(columnsByRole(designer.columns).label)
    .filter((c) => !shown.has(c.name) && c.distinct > 1)
    .sort((a, b) => b.distinct - a.distinct)[0];
  const verb = { sum: 'adds up', mean: 'averages', median: 'takes the middle of' }[y.aggregate];
  const done = filteredNote(spec);
  if (done) return done;
  const canSplit = split && spec.mark !== 'arc' && !spec.color && fewEnoughToColor(split);
  const text =
    'Each ' +
    x.name +
    ' ' +
    (verb || 'combines (' + y.aggregate + ')') +
    ' about ' +
    per +
    ' rows of ' +
    y.field +
    (split
      ? ', one for each ' +
        split.name +
        '. If some of those rows are already totals of others, the result counts them twice.'
      : '.');
  if (!split) return text;
  const readable = readableSplit(spec) || split;
  const choose = ['Choose which to include…', () => openFilterEditor(readable.name, null)];
  return canSplit
    ? {
        text,
        label: 'Color by ' + split.name,
        run: () => assignShelf('color', split.name, null),
        more: [choose],
      }
    : { text, label: choose[0], run: choose[1] };
}

// Among the columns that tell a chart's rows apart, the one a person can
// read: names rather than codes.
function readableSplit(spec) {
  const shown = new Set(specFields(spec));
  const by = columnsByRole(designer.columns);
  const cands = by.category.concat(by.label).filter((c) => !shown.has(c.name) && c.distinct > 1);
  return bestLabel(cands) || null;
}

// Once rows have been chosen, the warning gives way to what the chart holds.
function filteredNote(spec) {
  const filters = ((designer.source && designer.source.filters) || []).filter(
    (f) => f.mode !== 'range' && filterIsSet(f)
  );
  if (!filters.length) return null;
  const f = filters[0];
  const col = designer.columns.find((c) => c.name === f.column);
  // A count taken over a sample of a larger table is not the table's.
  const whole = col && col.distinct && col.sampled >= col.rows;
  const total = whole ? ' of ' + col.distinct : '';
  const y = spec.mark === 'arc' ? spec.theta : spec.y;
  return {
    text:
      'Adding up ' +
      y.field +
      ' over the ' +
      f.column +
      ' values you chose: ' +
      f.values.length +
      total +
      (f.mode === 'in' ? ' kept.' : ' left out.'),
    label: 'Change',
    run: () => openFilterEditor(f.column, designer.source.filters.indexOf(f)),
  };
}

// The type changed and with it how Y is combined: say what happened.
function typeChangeNote(before, after) {
  const y0 = before.mark === 'arc' ? before.theta : before.y;
  const y1 = after.mark === 'arc' ? after.theta : after.y;
  if (!y0 || !y1 || y0.field !== y1.field || (y0.aggregate || '') === (y1.aggregate || ''))
    return '';
  const label = (DESIGN_MARKS.find(([id]) => id === after.mark) || [])[1] || after.mark;
  if (y0.aggregate && !y1.aggregate)
    return (
      label + ' draws every row, so ' + y1.field + ' is no longer combined (' + y0.aggregate + ').'
    );
  if (!y0.aggregate && y1.aggregate)
    return (
      label +
      ' draws one mark per group, so ' +
      y1.field +
      ' is now combined (' +
      y1.aggregate +
      ').'
    );
  return '';
}

/* Points and lines draw the rows as they are. When each X has many rows,
one for each of something not on the chart, they all land together: say
which column would tell them apart. */
function overlapAdvice(spec) {
  if (!['point', 'line', 'area'].includes(spec.mark) || spec.color) return '';
  const x = adviceColumn(spec.x);
  const y = spec.y;
  if (!x || !y || y.aggregate || !x.distinct || !repeats(x)) return '';
  const shown = new Set(specFields(spec));
  const by = columnsByRole(designer.columns);
  const split = by.category
    .concat(by.label)
    .filter((c) => !shown.has(c.name) && c.distinct > 1)
    .sort((a, b) => b.distinct - a.distinct)[0];
  if (!split) return '';
  const per = Math.round((x.rows || x.sampled) / x.distinct);
  const text =
    'Each ' +
    x.name +
    ' has about ' +
    per +
    ' rows, one for each ' +
    split.name +
    ', all drawn together.';
  const readable = readableSplit(spec) || split;
  const choose = ['Choose which to include…', () => openFilterEditor(readable.name, null)];
  return fewEnoughToColor(split)
    ? {
        text,
        label: 'Color by ' + split.name,
        run: () => assignShelf('color', split.name, null),
        more: [choose],
      }
    : { text, label: choose[0], run: choose[1] };
}

// More colours than this cannot be told apart, and the legend is cut short.
const MAX_COLORS = 20;

function fewEnoughToColor(col) {
  return !col || col.distinct == null || col.distinct <= MAX_COLORS;
}

/* How many different values of a column the chart actually draws, read
from the chart's own data in the cell: after a filter that is what counts,
not what the whole table holds. Null when the chart has not drawn it. */
function drawnDistinct(cellId, field) {
  const cell = notebook && notebook.nbCells.find((c) => c.cellId === cellId);
  return distinctInOutput(cell && ((cell.cellOutputs || [])[0] || {}).oiOutput, field);
}

// A column on Color with too many values to tell apart.
function colorAdvice(spec) {
  const base = adviceColumn(spec.mark === 'arc' ? null : spec.color);
  if (!base || isNumericColumn(base)) return '';
  const drawn = drawnDistinct(designer.cellId, base.name);
  const col = drawn == null ? base : Object.assign({}, base, { distinct: drawn });
  if (fewEnoughToColor(col)) return '';
  return {
    text:
      col.name +
      ' has ' +
      col.distinct +
      ' values: that many colours cannot be told apart. Choose a few of them, or put it on Tooltip.',
    label: 'Choose which to include…',
    run: () => openFilterEditor(col.name, null, 'in'),
    more: [['Move to Tooltip', () => assignShelf('tooltip', col.name, { key: 'color', index: 0 })]],
  };
}

// The type was just changed, in place: say so where the click happened,
// with the way back and the way to have both.
function renderTypeHint() {
  const n = document.createElement('div');
  n.className = 'design-hint type-hint';
  const tc = designer.typeChange;
  if (!tc || designer.cellId == null) return n;
  n.classList.add('chart-advice');
  n.append('Changed ' + tc.from + ' to ' + tc.to + '. ');
  n.append(
    designButton('Undo', () => undoTypeChange(false)),
    ' ',
    designButton('Keep both', () => undoTypeChange(true))
  );
  return n;
}

/* Take the change of type back. The change is written to the cell after a
short pause, so it is written now if it has not been, and then undone as the
step it is. Keeping both puts the old chart back and the new type in a copy
below it. */
async function undoTypeChange(keepBoth) {
  const next = JSON.parse(JSON.stringify(designer.spec));
  const cellId = designer.cellId;
  clearTimeout(designer.timer);
  await applySpec();
  const tc = designer.typeChange;
  if (!tc || !tc.id) {
    designer.typeChange = null;
    return renderDesigner();
  }
  const res = await undoStep({ id: tc.id, keepDesigner: keepBoth });
  if (!res || !keepBoth) return;
  designer.typeChange = null;
  designer.typeNote = 'This is a copy. The chart above it is kept as it was.';
  designer.spec = next;
  designer.cellId = null;
  designer.afterId = cellId;
  designer.ownership = null;
  designer.blocked = false;
  renderDesigner();
  scheduleApply(0);
}

function renderChartAdvice() {
  const spec = designer.spec;
  if (!spec) return null;
  const notes = [
    designer.typeNote,
    markAdvice(spec),
    aggregateAdvice(spec),
    overlapAdvice(spec),
    colorAdvice(spec),
  ].filter(Boolean);
  if (!notes.length) return null;
  const box = document.createElement('div');
  for (const t of notes) box.appendChild(adviceNote(t));
  return box;
}

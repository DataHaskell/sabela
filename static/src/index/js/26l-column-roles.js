// ── What a column is for ─────────────────────────────────────────
// Every default the Visualize panel proposes (a new chart's axes, the axes
// after a change of chart type, a saved chart's parts on another table, a
// join's keys) is chosen here, from what each column holds rather than from
// where it sits in the table. A column is
//   {name, raw, type, distinct, blanks, sampled, rows, samples}
// where raw is its Haskell type and the counts come from the kernel's
// profile of the frame (or from a file's preview rows).

const NUMBER_TYPE =
  /^(Int|Integer|Double|Float|Word|Int8|Int16|Int32|Int64|Word8|Word16|Word32|Word64|Scientific|Natural)$/;
const INTEGER_TYPE =
  /^(Int|Integer|Word|Int8|Int16|Int32|Int64|Word8|Word16|Word32|Word64|Natural)$/;
const YEAR_NAME = /(^|[^a-z])(year|yr)([^a-z]|$)/i;
const ID_NAME = /(^|[^a-z])(id|key|code|index|rank|no|num|number|zip|fips)([^a-z]|$)/i;

function baseType(c) {
  return String((c && c.raw) || '')
    .trim()
    .replace(/^Maybe\s+/, '')
    .replace(/^\((.*)\)$/, '$1');
}

// 'number' | 'time' | 'text': what kind of value the column holds.
function columnKind(c) {
  const t = baseType(c);
  if (NUMBER_TYPE.test(t)) return 'number';
  if (/Day|UTCTime|LocalTime|ZonedTime/.test(t)) return 'time';
  if (!t && c)
    return c.type === 'quantitative' ? 'number' : c.type === 'temporal' ? 'time' : 'text';
  return 'text';
}

function isNumericColumn(c) {
  return columnKind(c) === 'number';
}

function looksLikeYears(c) {
  if (!INTEGER_TYPE.test(baseType(c))) return false;
  const vs = (c.samples || []).map(Number).filter((v) => !isNaN(v));
  const inRange = vs.length > 0 && vs.every((v) => Number.isInteger(v) && v >= 1500 && v <= 2200);
  return YEAR_NAME.test(c.name) ? vs.length === 0 || inRange : inRange && (c.distinct || 0) <= 300;
}

/* The part a column can play:
   constant   one value on every row; never worth an axis
   time       a date, or whole numbers that are years
   category   a few values that repeat: groups to compare
   label      text that is different on every row: names a row
   identifier a number that only tells rows apart (an id, a rank, a code)
   measure    a number to add up, average or plot */
function columnRole(c) {
  const n = c.sampled || 0;
  const d = c.distinct;
  const known = d != null && n > 0;
  if (known && n > 1 && d <= 1) return 'constant';
  const kind = columnKind(c);
  if (kind === 'time') return 'time';
  if (kind === 'number') {
    if (looksLikeYears(c)) return 'time';
    const whole = INTEGER_TYPE.test(baseType(c));
    if (whole && known && d === n && n > 10 && ID_NAME.test(c.name)) return 'identifier';
    if (whole && known && d <= 10 && n >= 5 * d) return 'category';
    return 'measure';
  }
  if (known && n > 1 && d === n) return 'label';
  return 'category';
}

function columnsByRole(cols) {
  const by = { constant: [], time: [], category: [], label: [], identifier: [], measure: [] };
  for (const c of cols || []) by[columnRole(c)].push(c);
  return by;
}

// Does X repeat down the rows? If so each X needs its rows combined.
function repeats(c) {
  return !(c && c.distinct != null && c.sampled > 0 && c.distinct >= c.sampled);
}

// The label that reads best on an axis: names over short codes.
function bestLabel(labels) {
  const len = (c) => {
    const vs = c.samples || [];
    return vs.length ? vs.reduce((a, v) => a + String(v).length, 0) / vs.length : 0;
  };
  return labels.slice().sort((a, b) => len(b) - len(a))[0];
}

// The groups worth comparing: at least two, at most `max`, fewest first.
function groupsUpTo(cats, max) {
  return cats
    .filter((c) => c.distinct == null || (c.distinct >= 2 && c.distinct <= max))
    .sort((a, b) => (a.distinct || 0) - (b.distinct || 0));
}

const enc = (c, extra) => Object.assign({ field: c.name }, extra || {});
const countRows = () => ({ field: '*', aggregate: 'count' });

const HEADLINE_NAME = /total|amount|value|sales|revenue|population|income|price|count|gdp/i;

// The measure a table is about goes first: one named like a total or an
// amount, ahead of its parts. Frames list columns alphabetically, so the
// first number is otherwise whichever name sorts first.
function headlineFirst(measures) {
  const head = measures.filter((c) => HEADLINE_NAME.test(c.name));
  return head.concat(measures.filter((c) => !head.includes(c)));
}

/* The chart a table gets before anyone has chosen anything, as X and Y (a
pie's slices and sizes are fitted from these afterwards). With no mark asked
for: a line over time when the table has a time column, otherwise bars. Y is
a real measure, never an id or a year, and is summed only when X repeats. */
function defaultAxes(source, mark, taken) {
  const by = columnsByRole(source.columns || []);
  const m = mark || (by.time.length ? 'line' : 'bar');
  const measures = headlineFirst(by.measure).filter((c) => !(taken && taken.has(c.name)));
  const label = bestLabel(by.label);
  const spec = { mark: m };
  // A table made by a join is first shown as what the join was for: a
  // measure from each side against the other.
  const pair = (source.pair || []).map((n) => measures.find((c) => c.name === n));
  if (!mark && pair[0] && pair[1]) {
    spec.mark = 'point';
    spec.x = enc(pair[1]);
    spec.y = enc(pair[0]);
    if (label) spec.tooltip = [enc(label)];
    return spec;
  }
  if (m === 'point' && measures.length >= 2) {
    spec.x = enc(measures[0]);
    spec.y = enc(measures[1]);
    if (label) spec.tooltip = [enc(label)];
    return spec;
  }
  if (m === 'boxplot' && measures[0] && groupsUpTo(by.category, 30)[0]) {
    spec.x = enc(groupsUpTo(by.category, 30)[0]);
    spec.y = enc(measures[0]);
    return spec;
  }
  const lineLike = m === 'line' || m === 'area';
  const fewSlices =
    groupsUpTo(by.category, 12)[0] || (label && label.distinct <= 12 ? label : null);
  const xc =
    (m === 'arc' && fewSlices) ||
    by.time[0] ||
    groupsUpTo(by.category, 50)[0] ||
    label ||
    by.category[0] ||
    by.identifier[0] ||
    measures[1];
  const yc = measures.find((c) => c !== xc);
  if (xc) spec.x = enc(xc);
  // Points, ticks and box plots draw the rows themselves; everything else
  // draws one mark per X, so repeated X values are added up.
  const rowMarks = m === 'point' || m === 'tick' || m === 'boxplot';
  const combine = m === 'arc' || (xc && repeats(xc) && !rowMarks);
  spec.y = yc ? enc(yc, combine ? { aggregate: 'sum' } : {}) : countRows();
  const series = lineLike && xc && repeats(xc) ? groupsUpTo(by.category, 12)[0] : null;
  if (series && series !== xc) spec.color = enc(series);
  return spec;
}

function defaultSpecFor(source, mark) {
  const spec = defaultAxes(source, mark);
  fitPieShelves(spec);
  fitScatterAxes(spec);
  return spec;
}

const SHELF_KEYS = ['x', 'y', 'color', 'size', 'column', 'tooltip'];

// A pie shows its category as Color and its value as the angle; everywhere
// else those two are X and Y. This names a shelf by its X/Y meaning.
function axisKey(key, mark) {
  if (mark !== 'arc') return key;
  return key === 'color' ? 'x' : key === 'theta' ? 'y' : key;
}

/* The chart type changed. Parts the panel chose itself (`auto`, by X/Y
meaning) are chosen again for the new type; parts the person placed stay. */
function refitForMark(spec, mark, source, auto) {
  const now = Object.assign({}, spec);
  if (spec.mark === 'arc') {
    if (now.color) now.x = now.color;
    if (now.theta) now.y = now.theta;
    delete now.color;
    delete now.theta;
  }
  // Columns the person placed are not proposed again on another shelf.
  const taken = new Set();
  for (const key of SHELF_KEYS)
    if (now[key] && !auto.has(key)) for (const e of [].concat(now[key])) taken.add(e.field);
  const fresh = defaultAxes(source, mark, taken);
  const next = { mark };
  for (const k of ['title', 'width', 'height', 'layers', 'select']) if (spec[k]) next[k] = spec[k];
  for (const key of SHELF_KEYS) {
    if (now[key] && !auto.has(key)) next[key] = now[key];
    else if (fresh[key]) next[key] = fresh[key];
  }
  fitPieShelves(next);
  fitScatterAxes(next);
  return next;
}

// Which combinations a shelf's column allows: adding up needs numbers.
function aggregatesFor(col) {
  if (!col || isNumericColumn(col)) return ['', 'sum', 'mean', 'median', 'min', 'max', 'count'];
  return ['', 'count'];
}

// When a table has no column of the role a part had, the next best roles to
// look among: a chart drawn over time is drawn over groups, then over names.
const ROLE_AFFINITY = {
  time: ['time', 'category', 'label'],
  category: ['category', 'label', 'time'],
  label: ['label', 'category', 'identifier'],
  measure: ['measure'],
  identifier: ['identifier', 'label', 'category'],
  constant: ['category', 'label'],
};

// The best column of one role: the headline measure, the readable label,
// the smallest set of groups.
function bestOfRole(role, cols) {
  const these = cols.filter((c) => columnRole(c) === role);
  if (role === 'measure') return headlineFirst(these)[0];
  if (role === 'label') return bestLabel(these);
  if (role === 'category') return groupsUpTo(these, 50)[0] || these[0];
  return these[0];
}

/* The column of `cols` that best plays the part `was` played in the table a
chart component came from: the same name, else the closest role, else the
same kind of value. Only columns of an allowed kind are ever offered. */
function pickLike(was, cols, used, need) {
  const ok = cols.filter((c) => !need || need === 'any' || columnKind(c) === need);
  const free = ok.filter((c) => !used.has(c.name));
  const same = was && free.find((c) => c.name === was.name);
  if (same) return same;
  const role = was && was.raw !== undefined ? columnRole(was) : null;
  for (const r of (role && ROLE_AFFINITY[role]) || []) {
    const c = bestOfRole(r, free);
    if (c) return c;
  }
  // A part that held a measure is not given an id or a constant in its
  // place: with no measure left, it is left for the person to choose.
  if (role === 'measure' || need === 'number') {
    return free.find((c) => columnRole(c) === 'measure' || columnRole(c) === 'time') || null;
  }
  const kind = role ? columnKind(was) : null;
  return (
    free.find((c) => kind && columnKind(c) === kind && columnRole(c) !== 'constant') ||
    free.find((c) => columnRole(c) !== 'constant') ||
    free[0] ||
    null
  );
}

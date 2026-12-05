// The Visualize panel's choices, checked without a browser: which columns a
// new chart gets, what a change of chart type keeps, how a join is written,
// how a row filter is printed and read back, and which column of another
// table takes a chart component's part. The column profiles are those of
// real tables (tools/fixtures/visualize-profiles.json), as the kernel
// reports them.
//
//   node tools/visualize-test.mjs
import { readFileSync } from 'node:fs';

const js = (name) =>
  readFileSync(new URL('../static/src/index/js/' + name, import.meta.url), 'utf8');
const profiles = JSON.parse(
  readFileSync(new URL('./fixtures/visualize-profiles.json', import.meta.url), 'utf8')
);

// The panel's files share one global scope in the page; here they share one
// function, with the few page globals they touch stood in for.
const source = [
  '26s-country-names.js',
  '26b-builder-shelves.js',
  '26d-builder-options.js',
  '26l-column-roles.js',
  '26k-join-code.js',
  '26p-chart-filter.js',
  '26u-reuse-filters.js',
  '26r-filter-editor.js',
  '26n-chart-advice.js',
]
  .map(js)
  .join('\n');
const names = [
  'defaultSpecFor',
  'refitForMark',
  'columnRole',
  'pickLike',
  'SHELF_KEYS',
  'joinSource',
  'joinRenames',
  'joinLeftRenames',
  'joinGuessKeys',
  'printChartData',
  'parseChartData',
  'chartOperandIn',
  'aggregatesFor',
  'likelyTotals',
  'isCountry',
  'carryFilters',
  'distinctInOutput',
  'topKept',
];
const typed = (cols) =>
  cols.map((c) => Object.assign({}, c, { type: c.raw === 'Text' ? 'nominal' : 'quantitative' }));
const tables = Object.fromEntries(Object.entries(profiles).map(([k, v]) => [k, typed(v)]));
const panel = new Function(
  'designer',
  'document',
  'notebook',
  `${source}\nreturn {${names.join(',')}};`
)({ columns: [] }, {}, null);

const failures = [];
const eq = (name, got, want) => {
  const a = JSON.stringify(got);
  const b = JSON.stringify(want);
  if (a !== b) failures.push(`${name}\n  expected ${b}\n  got      ${a}`);
};
const shelf = (e) =>
  e
    ? []
        .concat(e)
        .map((x) => (x.aggregate ? x.aggregate + '(' + x.field + ')' : x.field))
        .join('+')
    : null;
const axes = (s) => [s.mark, shelf(s.x), shelf(s.y)];

// ── A new chart's columns ────────────────────────────────────────
const fresh = (t, mark) => panel.defaultSpecFor({ columns: tables[t] }, mark || null);
eq('ag exports: names against the headline measure', axes(fresh('us_ag_exports')), [
  'bar',
  'state',
  'total exports',
]);
eq('states: population, not rank', axes(fresh('usa_states')), ['bar', 'State', 'Population']);
eq('arrests: one row per state is not summed', axes(fresh('arrests')), [
  'bar',
  'rownames',
  'Assault',
]);
eq('gdp: a line over the years, summed', axes(fresh('gdp')), ['line', 'Year', 'sum(Value)']);
eq('population: a line over the years, summed', axes(fresh('population')), [
  'line',
  'Year',
  'sum(Value)',
]);
eq('two text columns: counted', axes(fresh('states')), ['bar', 'State', 'count(*)']);
eq(
  'a constant column is never an axis',
  panel.columnRole(tables.us_ag_exports.find((c) => c.name === 'category')),
  'constant'
);
eq(
  'a year is time, not a measure',
  panel.columnRole(tables.gdp.find((c) => c.name === 'Year')),
  'time'
);
eq(
  'a rank is an identifier',
  panel.columnRole(tables.usa_states.find((c) => c.name === 'Rank')),
  'identifier'
);

// ── Changing the chart type ──────────────────────────────────────
const all = new Set(panel.SHELF_KEYS);
const ag = fresh('us_ag_exports');
const scatter = panel.refitForMark(ag, 'point', { columns: tables.us_ag_exports }, all);
eq(
  'scatter: two measures, the name as tooltip',
  [shelf(scatter.x), shelf(scatter.y), shelf(scatter.tooltip)],
  ['total exports', 'total fruits', 'state']
);
const pie = panel.refitForMark(ag, 'arc', { columns: tables.us_ag_exports }, all);
eq(
  'pie: slices and a summed size',
  [shelf(pie.color), shelf(pie.theta)],
  ['state', 'sum(total exports)']
);
const placed = Object.assign({}, ag, { y: { field: 'beef' } });
const kept = panel.refitForMark(placed, 'point', { columns: tables.us_ag_exports }, new Set(['x']));
eq(
  'a column the person placed stays, and is not proposed twice',
  [shelf(kept.x), shelf(kept.y)],
  ['total exports', 'beef']
);
const gdpScatter = panel.refitForMark(fresh('gdp'), 'point', { columns: tables.gdp }, all);
eq('scatter draws rows: the sum goes', shelf(gdpScatter.y), 'Value');
eq(
  'text cannot be added up',
  panel.aggregatesFor(tables.gdp.find((c) => c.name === 'Country Name')),
  ['', 'count']
);

// ── Joins ────────────────────────────────────────────────────────
const join = (left, right, keys) => ({
  left,
  right,
  how: 'innerJoin',
  name: 'joined',
  keys,
  cols: { [left]: tables[left], [right]: tables[right] },
});
eq(
  'join keys: the same column under another case',
  panel.joinGuessKeys(tables.us_ag_exports, tables.usa_states),
  [['state', 'State']]
);
const yearly = join('gdp', 'population', [
  ['Country Code', 'Country Code'],
  ['Year', 'Year'],
]);
eq(
  'shared columns are named after their table, on both sides',
  [panel.joinLeftRenames(yearly), panel.joinRenames(yearly)],
  [
    [
      ['Country Name', 'Country Name_gdp'],
      ['Value', 'Value_gdp'],
    ],
    [
      ['Country Name', 'Country Name_population'],
      ['Value', 'Value_population'],
    ],
  ]
);
eq(
  'a key under another name is renamed to match',
  panel.joinRenames(join('us_ag_exports', 'usa_states', [['state', 'State']])),
  [['State', 'state']]
);
const code = panel.joinSource(yearly);
eq(
  'the join is written with both keys',
  code.includes(`DT.innerJoin @'["Country Code", "Year"]`),
  true
);
eq('and one rename a line', code.includes('|> DT.rename @"Value" @"Value_population"'), true);

// ── Row filters ──────────────────────────────────────────────────
const filtered = {
  ref: 'gdp',
  filters: [
    { column: 'Country Name', mode: 'notIn', values: ['World', 'Côte d"Ivoire'] },
    { column: 'Year', mode: 'range', min: '2000', max: '' },
  ],
};
const printed = panel.printChartData(filtered);
eq(
  'a filtered table is one parenthesised expression',
  printed,
  '(gdp |> DT.filterBy (`notElem` ["World", "Côte d\\"Ivoire"]) (DT.col @"Country Name") |> DT.filterBy (\\v -> v >= 2000) (DT.col @"Year"))'
);
eq('and reads back as it was written', panel.parseChartData(printed), {
  base: 'gdp',
  filters: filtered.filters,
});
eq('a bare table has no filters', panel.parseChartData('gdp'), { base: 'gdp', filters: [] });
eq('anything else is left as hand-written', panel.parseChartData('(gdp |> DT.take 5)'), null);
eq(
  'the chart operand is taken whole',
  panel.chartOperandIn('C.chart ' + printed + '\n  |> C.mark C.Line'),
  printed
);
eq(
  'or is the name before the first step',
  panel.chartOperandIn('C.chart gdp\n  |> C.mark C.Line'),
  'gdp'
);

// ── Which values are totals of the others ────────────────────────
const gdpNames = JSON.parse(
  readFileSync(new URL('./fixtures/gdp-country-names.json', import.meta.url), 'utf8')
);
const totals = panel.likelyTotals(gdpNames);
eq(
  'gdp: decided by what is not a country',
  [totals.why, totals.values.length],
  ['not countries', 48]
);
eq(
  'the world, the income groups and the regions are among them',
  ['World', 'High income', 'Sub-Saharan Africa', 'Arab World', 'Euro area', 'Small states'].filter(
    (v) => !totals.values.includes(v)
  ),
  []
);
eq(
  'and no country is, whatever words its name holds',
  [
    'South Africa',
    'United Arab Emirates',
    'Egypt, Arab Rep.',
    'Syrian Arab Republic',
    'Korea, Rep.',
    'Gambia, The',
    'Central African Republic',
    'United States',
  ].filter((v) => totals.values.includes(v)),
  []
);
eq(
  'a code is a country by the same list',
  [panel.isCountry('ZAF'), panel.isCountry('WLD')],
  [true, false]
);
eq(
  'names qualified after a comma or in brackets',
  [panel.isCountry('Somalia, Fed. Rep.'), panel.isCountry('Puerto Rico (US)')],
  [true, true]
);
eq(
  'not countries: only a value that is exactly a total',
  panel.likelyTotals(['North', 'South', 'East', 'Total sales', 'Total']).values,
  ['Total']
);
eq(
  'and nothing is guessed where nothing says so',
  panel.likelyTotals(['North Africa', 'Arab Bank', 'World Tour', 'Income']).values,
  []
);

// ── A component's filter on another table ────────────────────────
const leftOut = [{ column: 'Country Name', mode: 'notIn', values: ['World', 'High income'] }];
const popNames = ['World', 'Arab World', 'Kenya', 'France', 'Japan', 'Brazil', 'India'];
const carried = (fs, cols, vals) => panel.carryFilters(fs, cols, vals);
eq(
  'where the values are countries, the filter becomes "not countries" for that table',
  carried(leftOut, tables.population, () => popNames),
  {
    filters: [{ column: 'Country Name', mode: 'notIn', values: ['World', 'Arab World'] }],
    derived: ['Country Name'],
    offered: [],
    absent: [],
  }
);
eq(
  'elsewhere a leave-out keeps the values the table has',
  carried(
    [{ column: 'state', mode: 'notIn', values: ['Texas', 'Atlantis'] }],
    tables.us_ag_exports,
    () => ['Texas', 'Iowa', 'Ohio', 'Utah']
  ).filters,
  [{ column: 'state', mode: 'notIn', values: ['Texas'] }]
);
const narrowed = carried(
  [
    { column: 'Country Name', mode: 'in', values: ['China', 'India'] },
    { column: 'Year', mode: 'range', min: '2000', max: '' },
  ],
  tables.population,
  () => popNames
);
eq('a filter that narrowed the chart is not applied to another table', narrowed.filters, []);
eq(
  'it is offered instead, with a range only for a number column',
  narrowed.offered.map((f) => f.column),
  ['Country Name', 'Year']
);
const lacking = carried(leftOut, tables.usa_states, () => []);
eq('a filter on a column the table lacks is not applied', lacking.filters, []);
eq('and the column is named, so the form can say so', lacking.absent, ['Country Name']);

// ── Counting and ranking what is drawn ───────────────────────────
const drawnHtml = (rows) =>
  '<script type="application/json" class="sabela-viz-spec">' +
  JSON.stringify({ vegaLite: { data: { values: rows } } }) +
  '</script>';
eq(
  'the values a chart colours by are counted from what it draws',
  panel.distinctInOutput(
    drawnHtml([
      { c: 'China', v: 1 },
      { c: 'India', v: 2 },
      { c: 'China', v: 3 },
    ]),
    'c'
  ),
  2
);
eq(
  'a column the chart does not draw has no count',
  panel.distinctInOutput(drawnHtml([{ v: 1 }]), 'c'),
  null
);
eq('nor does a cell with no chart', panel.distinctInOutput('<pre>3</pre>', 'c'), null);
eq(
  'the top N are the largest that are not totals of others',
  panel.topKept(
    ['World', 'High income', 'China', 'India', 'Kenya'].map((value) => ({ value })),
    ['World', 'High income'],
    2
  ),
  ['China', 'India']
);

// ── A chart component on another table ───────────────────────────
const was = (t, n) => tables[t].find((c) => c.name === n);
const pick = (t, from, n, used, need) => {
  const c = panel.pickLike(was(from, n), tables[t], new Set(used), need || 'any');
  return c ? c.name : null;
};
eq(
  'time gives way to names where there is no time',
  pick('usa_states', 'gdp', 'Year', []),
  'State'
);
eq(
  'a measure becomes the headline measure',
  pick('us_ag_exports', 'gdp', 'Value', ['state'], 'number'),
  'total exports'
);
eq(
  'no second measure: left for the person, not given the rank',
  pick('usa_states', 'gdp', 'Value', ['Population'], 'number'),
  null
);
eq(
  'a column already taken is not offered again',
  pick('population', 'gdp', 'Value', ['Value']),
  'Year'
);

if (failures.length) {
  console.error(failures.join('\n\n'));
  console.error(`\n${failures.length} failed`);
  process.exit(1);
}
console.log('visualize: all checks passed');

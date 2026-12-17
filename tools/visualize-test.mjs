// The Visualize panel's choices, checked without a browser using built-in
// node:test (Arrange-Act-Assert) over real dataset profiles.
//
//   node --test tools/visualize-test.mjs
import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const js = (name) =>
  readFileSync(new URL('../static/src/index/js/' + name, import.meta.url), 'utf8');
const profiles = JSON.parse(
  readFileSync(new URL('./fixtures/visualize-profiles.json', import.meta.url), 'utf8')
);
const gdpNames = JSON.parse(
  readFileSync(new URL('./fixtures/gdp-country-names.json', import.meta.url), 'utf8')
);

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

const shelf = (e) =>
  e
    ? []
        .concat(e)
        .map((x) => (x.aggregate ? x.aggregate + '(' + x.field + ')' : x.field))
        .join('+')
    : null;
const axes = (s) => [s.mark, shelf(s.x), shelf(s.y)];
const fresh = (t, mark) => panel.defaultSpecFor({ columns: tables[t] }, mark || null);
const joinSpec = (left, right, keys) => ({
  left,
  right,
  how: 'innerJoin',
  name: 'joined',
  keys,
  cols: { [left]: tables[left], [right]: tables[right] },
});

describe('Visualize: default columns and roles (AAA)', () => {
  it('picks expected default mark and axes across real dataset profiles', () => {
    const namesToCheck = ['us_ag_exports', 'usa_states', 'arrests', 'gdp', 'population', 'states'];

    const got = namesToCheck.map((t) => axes(fresh(t)));

    assert.deepEqual(got, [
      ['bar', 'state', 'total exports'],
      ['bar', 'State', 'Population'],
      ['bar', 'rownames', 'Assault'],
      ['line', 'Year', 'sum(Value)'],
      ['line', 'Year', 'sum(Value)'],
      ['bar', 'State', 'count(*)'],
    ]);
  });

  it('classifies constant, year, and rank columns and restricts text aggregates', () => {
    const catCol = tables.us_ag_exports.find((c) => c.name === 'category');
    const yearCol = tables.gdp.find((c) => c.name === 'Year');
    const rankCol = tables.usa_states.find((c) => c.name === 'Rank');
    const textCol = tables.gdp.find((c) => c.name === 'Country Name');

    const roles = [panel.columnRole(catCol), panel.columnRole(yearCol), panel.columnRole(rankCol)];
    const aggs = panel.aggregatesFor(textCol);

    assert.deepEqual(roles, ['constant', 'time', 'identifier']);
    assert.deepEqual(aggs, ['', 'count']);
  });
});

describe('Visualize: mark refitting (AAA)', () => {
  it('refits bar charts to scatter and pie marks cleanly', () => {
    const all = new Set(panel.SHELF_KEYS);
    const ag = fresh('us_ag_exports');

    const scatter = panel.refitForMark(ag, 'point', { columns: tables.us_ag_exports }, all);
    const pie = panel.refitForMark(ag, 'arc', { columns: tables.us_ag_exports }, all);
    const gdpScatter = panel.refitForMark(fresh('gdp'), 'point', { columns: tables.gdp }, all);

    assert.deepEqual(
      [shelf(scatter.x), shelf(scatter.y), shelf(scatter.tooltip)],
      ['total exports', 'total fruits', 'state']
    );
    assert.deepEqual([shelf(pie.color), shelf(pie.theta)], ['state', 'sum(total exports)']);
    assert.equal(shelf(gdpScatter.y), 'Value');
  });

  it('keeps user-placed shelves without proposing the same column twice', () => {
    const ag = fresh('us_ag_exports');
    const placed = Object.assign({}, ag, { y: { field: 'beef' } });

    const kept = panel.refitForMark(placed, 'point', { columns: tables.us_ag_exports }, new Set(['x']));

    assert.deepEqual([shelf(kept.x), shelf(kept.y)], ['total exports', 'beef']);
  });
});

describe('Visualize: join planning and codegen (AAA)', () => {
  it('guesses cross-case keys and renames mismatched key names', () => {
    const pair = joinSpec('us_ag_exports', 'usa_states', [['state', 'State']]);

    const guessed = panel.joinGuessKeys(tables.us_ag_exports, tables.usa_states);
    const renames = panel.joinRenames(pair);

    assert.deepEqual(guessed, [['state', 'State']]);
    assert.deepEqual(renames, [['State', 'state']]);
  });

  it('suffixes shared non-key columns by table name and prints canonical DT.innerJoin code', () => {
    const yearly = joinSpec('gdp', 'population', [
      ['Country Code', 'Country Code'],
      ['Year', 'Year'],
    ]);

    const leftRenames = panel.joinLeftRenames(yearly);
    const rightRenames = panel.joinRenames(yearly);
    const code = panel.joinSource(yearly);

    assert.deepEqual(leftRenames, [
      ['Country Name', 'Country Name_gdp'],
      ['Value', 'Value_gdp'],
    ]);
    assert.deepEqual(rightRenames, [
      ['Country Name', 'Country Name_population'],
      ['Value', 'Value_population'],
    ]);
    assert.equal(code.includes(`DT.innerJoin @'["Country Code", "Year"]`), true);
    assert.equal(code.includes('|> DT.rename @"Value" @"Value_population"'), true);
  });
});

describe('Visualize: row filters and chart operands (AAA)', () => {
  it('prints and parses filtered table pipelines cleanly while leaving raw expressions alone', () => {
    const filtered = {
      ref: 'gdp',
      filters: [
        { column: 'Country Name', mode: 'notIn', values: ['World', 'Côte d"Ivoire'] },
        { column: 'Year', mode: 'range', min: '2000', max: '' },
      ],
    };

    const printed = panel.printChartData(filtered);
    const parsed = panel.parseChartData(printed);
    const bare = panel.parseChartData('gdp');
    const raw = panel.parseChartData('(gdp |> DT.take 5)');
    const opFiltered = panel.chartOperandIn('C.chart ' + printed + '\n  |> C.mark C.Line');
    const opBare = panel.chartOperandIn('C.chart gdp\n  |> C.mark C.Line');

    assert.equal(
      printed,
      '(gdp |> DT.filterBy (`notElem` ["World", "Côte d\\"Ivoire"]) (DT.col @"Country Name") |> DT.filterBy (\\v -> v >= 2000) (DT.col @"Year"))'
    );
    assert.deepEqual(parsed, { base: 'gdp', filters: filtered.filters });
    assert.deepEqual(bare, { base: 'gdp', filters: [] });
    assert.equal(raw, null);
    assert.equal(opFiltered, printed);
    assert.equal(opBare, 'gdp');
  });
});

describe('Visualize: country totals, filter carry-over, and component mapping (AAA)', () => {
  it('identifies aggregate regions in GDP without misclassifying sovereign countries', () => {
    const regions = ['World', 'High income', 'Sub-Saharan Africa', 'Arab World', 'Euro area', 'Small states'];
    const countries = [
      'South Africa',
      'United Arab Emirates',
      'Egypt, Arab Rep.',
      'Syrian Arab Republic',
      'Korea, Rep.',
      'Gambia, The',
      'Central African Republic',
      'United States',
    ];

    const totals = panel.likelyTotals(gdpNames);

    assert.deepEqual([totals.why, totals.values.length], ['not countries', 48]);
    assert.deepEqual(regions.filter((v) => !totals.values.includes(v)), []);
    assert.deepEqual(countries.filter((v) => totals.values.includes(v)), []);
    assert.deepEqual(
      [
        panel.isCountry('ZAF'),
        panel.isCountry('WLD'),
        panel.isCountry('Somalia, Fed. Rep.'),
        panel.isCountry('Puerto Rico (US)'),
      ],
      [true, false, true, true]
    );
    assert.deepEqual(
      panel.likelyTotals(['North', 'South', 'East', 'Total sales', 'Total']).values,
      ['Total']
    );
    assert.deepEqual(
      panel.likelyTotals(['North Africa', 'Arab Bank', 'World Tour', 'Income']).values,
      []
    );
  });

  it('carries leave-out filters across tables and offers narrowing filters or flags absent columns', () => {
    const leftOut = [{ column: 'Country Name', mode: 'notIn', values: ['World', 'High income'] }];
    const popNames = ['World', 'Arab World', 'Kenya', 'France', 'Japan', 'Brazil', 'India'];

    const onCountries = panel.carryFilters(leftOut, tables.population, () => popNames);
    const onStates = panel.carryFilters(
      [{ column: 'state', mode: 'notIn', values: ['Texas', 'Atlantis'] }],
      tables.us_ag_exports,
      () => ['Texas', 'Iowa', 'Ohio', 'Utah']
    );
    const narrowed = panel.carryFilters(
      [
        { column: 'Country Name', mode: 'in', values: ['China', 'India'] },
        { column: 'Year', mode: 'range', min: '2000', max: '' },
      ],
      tables.population,
      () => popNames
    );
    const lacking = panel.carryFilters(leftOut, tables.usa_states, () => []);

    assert.deepEqual(onCountries, {
      filters: [{ column: 'Country Name', mode: 'notIn', values: ['World', 'Arab World'] }],
      derived: ['Country Name'],
      offered: [],
      absent: [],
    });
    assert.deepEqual(onStates.filters, [{ column: 'state', mode: 'notIn', values: ['Texas'] }]);
    assert.deepEqual(narrowed.filters, []);
    assert.deepEqual(narrowed.offered.map((f) => f.column), ['Country Name', 'Year']);
    assert.deepEqual(lacking.filters, []);
    assert.deepEqual(lacking.absent, ['Country Name']);
  });

  it('counts distinct drawn values, ranks non-total top N, and maps columns via role affinity', () => {
    const drawnHtml = (rows) =>
      '<script type="application/json" class="sabela-viz-spec">' +
      JSON.stringify({ vegaLite: { data: { values: rows } } }) +
      '</script>';
    const was = (t, n) => tables[t].find((c) => c.name === n);
    const pick = (t, from, n, used, need) => {
      const c = panel.pickLike(was(from, n), tables[t], new Set(used), need || 'any');
      return c ? c.name : null;
    };

    const distinctCounts = [
      panel.distinctInOutput(
        drawnHtml([
          { c: 'China', v: 1 },
          { c: 'India', v: 2 },
          { c: 'China', v: 3 },
        ]),
        'c'
      ),
      panel.distinctInOutput(drawnHtml([{ v: 1 }]), 'c'),
      panel.distinctInOutput('<pre>3</pre>', 'c'),
    ];
    const kept = panel.topKept(
      ['World', 'High income', 'China', 'India', 'Kenya'].map((value) => ({ value })),
      ['World', 'High income'],
      2
    );
    const picks = [
      pick('usa_states', 'gdp', 'Year', []),
      pick('us_ag_exports', 'gdp', 'Value', ['state'], 'number'),
      pick('usa_states', 'gdp', 'Value', ['Population'], 'number'),
      pick('population', 'gdp', 'Value', ['Value']),
    ];

    assert.deepEqual(distinctCounts, [2, null, null]);
    assert.deepEqual(kept, ['China', 'India']);
    assert.deepEqual(picks, ['State', 'total exports', null, 'Year']);
  });
});

describe('Visualize: typed load/freeze boilerplate deduplication and API (AAA)', () => {
  function loadDatasetView(nbCells) {
    const added = [];
    const ctx = {
      notebook: { nbCells },
      dataExt: (p) => (p.split('.').pop() || '').toLowerCase(),
      suggestBindingName: (p) => p.replace(/^.*\//, '').replace(/\.[^.]+$/, ''),
      setStatus: () => {},
      restartReason: null,
      addCell: async (_after, _type, _lang, src) => {
        const id = 100 + added.length;
        added.push({ cellId: id, src });
        ctx.notebook.nbCells.push({ cellId: id, cellType: 'CodeCell', cellSource: src });
        return id;
      },
    };
    const src = js('08d-dataset-view.js');
    const fn = new Function(
      'ctx',
      'with (ctx) {\n' +
        src +
        '\nreturn { buildLoadCellSource, buildFreezeCellSource, insertLoadCell, insertFreezeCell, declaresDataframe };\n}'
    );
    return { api: fn(ctx), added };
  }

  it('uses DT.readCsv, DT.readParquet, and DT.freezeOrThrow without internal sub-module imports or duplicate deps', async () => {
    const { api, added } = loadDatasetView([
      {
        cellId: 1,
        cellType: 'CodeCell',
        cellSource:
          '-- cabal: build-depends: dataframe == 3.10.0.0, text\nimport qualified DataFrame.Typed as DT\n',
      },
    ]);

    const loadRes = await api.insertLoadCell('data/housing.csv', { after: 1, name: 'housing' });
    const freeze1 = await api.insertFreezeCell('train', loadRes.cellId);
    const freeze2 = await api.insertFreezeCell('train', freeze1.cellId);

    assert.equal(added.length, 2);
    assert.ok(added[0].src.includes('DT.readCsv @Housing'));
    assert.ok(!added[0].src.includes('DataFrame.Typed.IO.CSV'));
    assert.ok(!added[0].src.includes('import qualified DataFrame.Typed as DT'));
    assert.ok(!added[0].src.includes('-- cabal:'));
    assert.ok(added[1].src.includes('DT.freezeOrThrow @Train train'));
    assert.ok(!added[1].src.includes('DataFrame.Typed.Freeze'));
    assert.ok(!added[1].src.includes('import qualified DataFrame.Typed as DT'));
    assert.equal(freeze2.reused, true);
    assert.equal(freeze2.cellId, freeze1.cellId);
  });
});

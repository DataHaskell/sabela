// Typing, formatting, normalization, and ordering for the table view, checked
// without a browser using built-in node:test (Arrange-Act-Assert).
//
//   node --test tools/grid-model-test.mjs
import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const source = readFileSync(
  new URL('../static/src/widgets/grid-model.js', import.meta.url),
  'utf8'
);
const names = [
  'sabelaGridKind',
  'sabelaGridColumns',
  'sabelaGridFormat',
  'sabelaGridOrder',
  'sabelaGridStats',
  'sabelaGridNormalize',
];
const model = new Function(`${source}\nreturn {${names.join(',')}};`)();

const baseRaw = {
  cols: ['city', 'temp', 'wet', 'n'],
  rows: [
    ['Bulawayo', '27.5', 'True', '3'],
    ['Harare', '24.125', 'False', '-1'],
    ['Gweru', '', 'True', '12'],
  ],
};

describe('sabelaGridColumns (AAA)', () => {
  it('infers text, numeric, boolean, and integer column kinds with missing counts and decimals', () => {
    const raw = baseRaw;

    const cols = model.sabelaGridColumns(raw);

    assert.deepEqual(
      cols.map((c) => c.kind),
      ['str', 'num', 'bool', 'int']
    );
    assert.equal(cols[1].stats.missing, 1);
    assert.equal(cols[0].stats.categorical, false);
    assert.equal(cols[1].decimals, 3);
  });

  it('marks repeating text columns as categorical', () => {
    const raw = { cols: ['k'], rows: [['a'], ['b'], ['a']] };

    const cols = model.sabelaGridColumns(raw);

    assert.equal(cols[0].stats.categorical, true);
  });
});

describe('sabelaGridFormat (AAA)', () => {
  it('formats numbers to column precision, rounds narrow columns, and preserves blanks and integers', () => {
    const cols = model.sabelaGridColumns(baseRaw);

    const formatted = [
      model.sabelaGridFormat('27.5', cols[1], 200),
      model.sabelaGridFormat('27.5', cols[1], 60),
      model.sabelaGridFormat('', cols[1], 200),
      model.sabelaGridFormat('12', cols[3], 200),
    ];

    assert.deepEqual(formatted, ['27.500', '28', '', '12']);
  });
});

describe('sabelaGridOrder (AAA)', () => {
  it('keeps source order when unsorted', () => {
    const cols = model.sabelaGridColumns(baseRaw);

    const order = model.sabelaGridOrder(baseRaw, cols, null, '');

    assert.deepEqual(order, [0, 1, 2]);
  });

  it('sorts numeric columns ascending and descending with missing values always last', () => {
    const cols = model.sabelaGridColumns(baseRaw);

    const asc = model.sabelaGridOrder(baseRaw, cols, { col: 1, desc: false }, '');
    const desc = model.sabelaGridOrder(baseRaw, cols, { col: 1, desc: true }, '');

    assert.deepEqual(asc, [1, 0, 2]);
    assert.deepEqual(desc, [0, 1, 2]);
    assert.equal(asc.at(-1), 2);
    assert.equal(desc.at(-1), 2);
  });

  it('filters by free text, numeric column expressions, and unknown column fallbacks', () => {
    const cols = model.sabelaGridColumns(baseRaw);

    const results = [
      model.sabelaGridOrder(baseRaw, cols, null, 'harare'),
      model.sabelaGridOrder(baseRaw, cols, null, 'temp > 25'),
      model.sabelaGridOrder(baseRaw, cols, null, 'temp < 100'),
      model.sabelaGridOrder(baseRaw, cols, null, 'nope > 1'),
    ];

    assert.deepEqual(results, [[1], [0], [0, 1], []]);
  });
});

describe('sabelaGridNormalize (AAA)', () => {
  it('unwraps Maybe values, quoted strings, escapes, and nested Just payloads', () => {
    const input = {
      cols: ['score', 'label', 'nested'],
      rows: [
        ['Just 27.5', 'Just "Harare"', 'Just (Just 3)'],
        ['Nothing', 'Nothing', 'Just (-4)'],
        ['Just (-1.25)', 'Just "a \\"b\\""', 'null'],
      ],
    };

    const maybes = model.sabelaGridNormalize(input);
    const maybeCols = model.sabelaGridColumns(maybes);
    const sorted = model.sabelaGridOrder(maybes, maybeCols, { col: 0, desc: false }, '');

    assert.equal(maybes.rows[1][0], '');
    assert.equal(maybes.rows[0][0], '27.5');
    assert.equal(maybes.rows[0][1], 'Harare');
    assert.equal(maybes.rows[2][1], 'a "b"');
    assert.equal(maybes.rows[0][2], '3');
    assert.equal(maybes.rows[1][2], '-4');
    assert.equal(maybeCols[0].kind, 'num');
    assert.equal(maybeCols[2].kind, 'int');
    assert.equal(maybeCols[0].stats.missing, 1);
    assert.equal(maybeCols[0].stats.bins.length > 0, true);
    assert.equal(maybeCols[0].type, '');
    assert.deepEqual(sorted, [2, 0, 1]);
  });

  it('preserves explicit sent Haskell types without altering inferred kind', () => {
    const input = {
      cols: ['score', 'name'],
      types: ['Maybe Double', 'Text'],
      rows: [['Just 1.5', 'a']],
    };

    const typed = model.sabelaGridColumns(model.sabelaGridNormalize(input));

    assert.equal(typed[0].type, 'Maybe Double');
    assert.equal(typed[1].type, 'Text');
    assert.equal(typed[0].kind, 'num');
  });
});

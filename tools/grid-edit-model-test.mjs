// Pure edit-log, dirty-tracking, and type-aware cell validation tests for the
// editable table view (Arrange-Act-Assert, no browser required).
//
//   node --test tools/grid-edit-model-test.mjs
import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const source = readFileSync(
  new URL('../static/src/widgets/grid-edit-model.js', import.meta.url),
  'utf8'
);
const names = [
  'sabelaGridParseOps',
  'sabelaGridSerializeOps',
  'sabelaGridPushOp',
  'sabelaGridApplyOps',
  'sabelaGridValidateCell',
  'sabelaGridIsMultiline',
];
const editModel = new Function(`${source}\nreturn {${names.join(',')}};`)();

const sampleRows = [
  ['1', 'let x = 1', 'True'],
  ['2', 'let y = 2', 'False'],
  ['3', 'let z = 3', 'True'],
];

describe('sabelaGridApplyOps (AAA)', () => {
  it('applies set, add, dup, and del ops while shifting dirty and added indices', () => {
    const ops = [
      { op: 'set', row: 2, col: 1, val: 'let z = 99' },
      { op: 'dup', row: 0 },
      { op: 'del', row: 0 },
      { op: 'add', values: ['4', 'main = pure ()', 'True'] },
    ];

    const res = editModel.sabelaGridApplyOps(sampleRows, 3, ops);

    assert.equal(res.rows.length, 4);
    assert.deepEqual(res.rows[2], ['3', 'let z = 99', 'True']);
    assert.deepEqual(res.rows[3], ['4', 'main = pure ()', 'True']);
    assert.equal(res.dirtyCells.has('2:1'), true);
    assert.equal(res.addedRows.has(0), true);
    assert.equal(res.addedRows.has(3), true);
  });

  it('coalesces consecutive set ops on the same cell', () => {
    const ops = [{ op: 'set', row: 0, col: 1, val: 'a' }];

    const next = editModel.sabelaGridPushOp(ops, { op: 'set', row: 0, col: 1, val: 'ab' });

    assert.equal(next.length, 1);
    assert.equal(next[0].val, 'ab');
  });

  it('round-trips serialized ops and ignores malformed payloads', () => {
    const ops = [
      { op: 'set', row: 0, col: 0, val: '10' },
      { op: 'add', values: ['11', 'code', 'False'] },
    ];

    const parsed = editModel.sabelaGridParseOps(editModel.sabelaGridSerializeOps(ops));
    const bad = editModel.sabelaGridParseOps('{not-json');

    assert.deepEqual(parsed, ops);
    assert.deepEqual(bad, []);
  });
});

describe('sabelaGridValidateCell (AAA)', () => {
  it('validates Int, Double, Bool, Maybe, and multiline Text columns accurately', () => {
    const cols = [
      { kind: 'int', type: 'Int' },
      { kind: 'num', type: 'Maybe Double' },
      { kind: 'bool', type: 'Bool' },
      { kind: 'str', type: 'Text' },
    ];

    const results = [
      editModel.sabelaGridValidateCell('42', cols[0]),
      editModel.sabelaGridValidateCell('3.14', cols[0]),
      editModel.sabelaGridValidateCell('', cols[0]),
      editModel.sabelaGridValidateCell('', cols[1]),
      editModel.sabelaGridValidateCell('3.14', cols[1]),
      editModel.sabelaGridValidateCell('true', cols[2]),
      editModel.sabelaGridValidateCell('maybe', cols[2]),
      editModel.sabelaGridValidateCell('f x =\n  x + 1', cols[3]),
    ];

    assert.deepEqual(results[0], { ok: true, value: '42' });
    assert.equal(results[1].ok, false);
    assert.equal(results[2].ok, false);
    assert.deepEqual(results[3], { ok: true, value: '' });
    assert.deepEqual(results[4], { ok: true, value: '3.14' });
    assert.deepEqual(results[5], { ok: true, value: 'True' });
    assert.equal(results[6].ok, false);
    assert.deepEqual(results[7], { ok: true, value: 'f x =\n  x + 1' });
    assert.equal(editModel.sabelaGridIsMultiline('f x =\n  x + 1'), true);
    assert.equal(editModel.sabelaGridIsMultiline('short'), false);
  });
});

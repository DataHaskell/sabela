// Built-in node:test Arrange-Act-Assert steward for O(1) keyed cell reconciliation.
// Proves untouched `.cell` nodes keep `===` reference identity and incur ZERO
// `insertBefore` moves (preventing iframe reloads in real browsers).
//
//   node --test tools/reconcile-cells-test.mjs

import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const src = readFileSync(
  new URL('../static/src/index/js/view/reconcile-cells.js', import.meta.url),
  'utf8'
);
const { reconcileNotebookCells } = new Function(`${src}\nreturn { reconcileNotebookCells };`)();

class FakeNode {
  constructor(classes, dataset) {
    this._classes = new Set(classes);
    this.classList = { contains: (c) => this._classes.has(c) };
    this.dataset = Object.assign({}, dataset);
    this.parentNode = null;
  }
  get nextSibling() {
    if (!this.parentNode) return null;
    const i = this.parentNode.children.indexOf(this);
    return i >= 0 && i + 1 < this.parentNode.children.length
      ? this.parentNode.children[i + 1]
      : null;
  }
  remove() {
    if (!this.parentNode) return;
    const i = this.parentNode.children.indexOf(this);
    if (i >= 0) this.parentNode.children.splice(i, 1);
    this.parentNode = null;
  }
}

class FakeContainer {
  constructor() {
    this.children = [];
    this.movedNodes = [];
  }
  get firstChild() {
    return this.children[0] || null;
  }
  insertBefore(node, ref) {
    const wasAttached = node.parentNode === this;
    if (wasAttached) {
      this.movedNodes.push(node);
      const oldIdx = this.children.indexOf(node);
      if (oldIdx >= 0) this.children.splice(oldIdx, 1);
    }
    node.parentNode = this;
    if (!ref) {
      this.children.push(node);
    } else {
      const idx = this.children.indexOf(ref);
      if (idx < 0) this.children.push(node);
      else this.children.splice(idx, 0, node);
    }
    return node;
  }
}

function makeFixture(initialCells) {
  const container = new FakeContainer();
  const created = [];
  const patched = [];
  const removed = [];
  const hooks = {
    makeAddRow: (after) => new FakeNode(['add-cell-row'], { after: String(after) }),
    createCell: (cell, num) => {
      const cls = ['cell', cell.cellType === 'CodeCell' ? 'code' : 'prose'];
      const el = new FakeNode(cls, { id: String(cell.cellId), num: String(num) });
      created.push(cell.cellId);
      return el;
    },
    patchCell: (el, cell, num) => {
      el.dataset.num = String(num);
      patched.push(cell.cellId);
    },
    onRemoveCell: (id) => removed.push(id),
  };
  reconcileNotebookCells(container, initialCells, hooks);
  container.movedNodes = [];
  created.length = 0;
  patched.length = 0;
  removed.length = 0;
  return { container, hooks, created, patched, removed };
}

const cellOrder = (container) =>
  container.children.filter((c) => c.classList.contains('cell')).map((c) => Number(c.dataset.id));

const cellNode = (container, id) =>
  container.children.find((c) => c.classList.contains('cell') && Number(c.dataset.id) === id);

describe('reconcileNotebookCells (keyed O(1) DOM identity)', () => {
  it('preserves === DOM identity and performs zero moves on untouched cells when appending', () => {
    const initial = [
      { cellId: 1, cellType: 'CodeCell' },
      { cellId: 2, cellType: 'CodeCell' },
    ];
    const { container, hooks, created, patched } = makeFixture(initial);
    const orig1 = cellNode(container, 1);
    const orig2 = cellNode(container, 2);

    reconcileNotebookCells(container, [...initial, { cellId: 3, cellType: 'CodeCell' }], hooks);

    assert.deepEqual(cellOrder(container), [1, 2, 3]);
    assert.strictEqual(cellNode(container, 1), orig1);
    assert.strictEqual(cellNode(container, 2), orig2);
    assert.deepEqual(created, [3]);
    assert.deepEqual(patched, [1, 2]);
    assert.deepEqual(container.movedNodes, []);
  });

  it('inserts a cell at the beginning without moving or reloading existing sibling cells', () => {
    const initial = [
      { cellId: 1, cellType: 'CodeCell' },
      { cellId: 2, cellType: 'CodeCell' },
    ];
    const { container, hooks, created } = makeFixture(initial);
    const orig1 = cellNode(container, 1);
    const orig2 = cellNode(container, 2);

    reconcileNotebookCells(container, [{ cellId: 99, cellType: 'CodeCell' }, ...initial], hooks);

    assert.deepEqual(cellOrder(container), [99, 1, 2]);
    assert.strictEqual(cellNode(container, 1), orig1);
    assert.strictEqual(cellNode(container, 2), orig2);
    assert.deepEqual(created, [99]);
    assert.deepEqual(container.movedNodes, []);
  });

  it('inserts a cell in the middle without moving cells before or after it', () => {
    const initial = [
      { cellId: 1, cellType: 'CodeCell' },
      { cellId: 2, cellType: 'CodeCell' },
    ];
    const { container, hooks } = makeFixture(initial);
    const orig1 = cellNode(container, 1);
    const orig2 = cellNode(container, 2);

    reconcileNotebookCells(
      container,
      [initial[0], { cellId: 50, cellType: 'ProseCell' }, initial[1]],
      hooks
    );

    assert.deepEqual(cellOrder(container), [1, 50, 2]);
    assert.strictEqual(cellNode(container, 1), orig1);
    assert.strictEqual(cellNode(container, 2), orig2);
    assert.deepEqual(container.movedNodes, []);
  });

  it('deletes a middle cell cleanly with zero moves on surviving siblings', () => {
    const initial = [
      { cellId: 1, cellType: 'CodeCell' },
      { cellId: 2, cellType: 'CodeCell' },
      { cellId: 3, cellType: 'CodeCell' },
    ];
    const { container, hooks, removed } = makeFixture(initial);
    const orig1 = cellNode(container, 1);
    const orig3 = cellNode(container, 3);

    reconcileNotebookCells(container, [initial[0], initial[2]], hooks);

    assert.deepEqual(cellOrder(container), [1, 3]);
    assert.strictEqual(cellNode(container, 1), orig1);
    assert.strictEqual(cellNode(container, 3), orig3);
    assert.deepEqual(removed, [2]);
    assert.deepEqual(container.movedNodes, []);
  });

  it('reorders cells via LIS without moving already-in-order sibling cells', () => {
    const initial = [
      { cellId: 1, cellType: 'CodeCell' },
      { cellId: 2, cellType: 'CodeCell' },
      { cellId: 3, cellType: 'CodeCell' },
    ];
    const { container, hooks } = makeFixture(initial);
    const orig1 = cellNode(container, 1);
    const orig2 = cellNode(container, 2);
    const orig3 = cellNode(container, 3);

    reconcileNotebookCells(container, [initial[1], initial[2], initial[0]], hooks);

    assert.deepEqual(cellOrder(container), [2, 3, 1]);
    assert.strictEqual(cellNode(container, 1), orig1);
    assert.strictEqual(cellNode(container, 2), orig2);
    assert.strictEqual(cellNode(container, 3), orig3);
    assert.equal(container.movedNodes.includes(orig2), false);
    assert.equal(container.movedNodes.includes(orig3), false);
    assert.equal(container.movedNodes.includes(orig1), true);
  });

  it('invokes onRemoveCell exactly once when a cell changes type', () => {
    const initial = [
      { cellId: 1, cellType: 'CodeCell' },
      { cellId: 2, cellType: 'CodeCell' },
    ];
    const { container, hooks, created, removed } = makeFixture(initial);
    const orig1 = cellNode(container, 1);
    const orig2 = cellNode(container, 2);

    reconcileNotebookCells(
      container,
      [initial[0], { cellId: 2, cellType: 'ProseCell' }],
      hooks
    );

    assert.deepEqual(cellOrder(container), [1, 2]);
    assert.strictEqual(cellNode(container, 1), orig1);
    assert.notStrictEqual(cellNode(container, 2), orig2);
    assert.equal(cellNode(container, 2).classList.contains('prose'), true);
    assert.deepEqual(created, [2]);
    assert.deepEqual(removed, [2]);
    assert.deepEqual(container.movedNodes, []);
  });
});

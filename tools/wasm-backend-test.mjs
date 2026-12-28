// WASM backend parity tests: API contract shapes, PUT+run deduplication,
// semantic normalization & transitive cell caching, and widget routing.
import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import vm from 'node:vm';

const BACKEND_SRC = readFileSync(resolve('static/sabela-wasm-backend.js'), 'utf8');

function createHarness() {
  const sseEvents = [];
  const loadCalls = [];
  const feedCalls = [];
  const feedIOCalls = [];

  const mockEngine = {
    available: true,
    load: async () => {},
    reset: async () => ({ out: '', err: '' }),
    getMemoryStats: () => null,
    loadModule: async (name, src) => {
      loadCalls.push({ name, src });
      return { out: '', err: '' };
    },
    feed: async (lines) => {
      feedCalls.push(lines);
      return { out: '<!-- MIME:text/plain -->\nok\n', err: '' };
    },
    feedIO: async (expr) => {
      feedIOCalls.push(expr);
      return { out: '<!-- MIME:text/html -->\n<div>rendered</div>\n', err: '' };
    },
  };

  const sandbox = {
    URL,
    URLSearchParams,
    Response,
    Map,
    Set,
    Promise,
    JSON,
    Math,
    Date,
    RegExp,
    Object,
    Array,
    Error,
    Number,
    String,
    Boolean,
    console,
    setTimeout,
    clearTimeout,
    localStorage: { setItem: () => {}, getItem: () => null },
    document: { querySelectorAll: () => [], getElementById: () => null },
    location: { href: 'http://127.0.0.1:8088/_hub/wasm', origin: 'http://127.0.0.1:8088', pathname: '/_hub/wasm', search: '' },
    EventSource: class {},
    fetch: () => Promise.resolve(new Response('{}')),
    open: () => null,
    addEventListener: () => {},
  };
  sandbox.window = sandbox;
  sandbox.globalThis = sandbox;
  sandbox.self = sandbox;

  const ctx = vm.createContext(sandbox);
  // Swap MhsEngine with our deterministic mock after evaluating the backend bundle.
  vm.runInContext(
    BACKEND_SRC.replace('const MhsEngine = (function () {', 'var MhsEngine = (function () {') +
      '\nwindow.__test = { WasmNbState, SwasmWidgets, wasmNormalizeHaskell, wasmScheduleRun, wasmRunCells, wasmHandleWidget, setEngine: (e) => { MhsEngine = e; } };',
    ctx
  );
  sandbox.__test.setEngine(mockEngine);
  sandbox.__test.WasmNbState.sseListeners.add({
    onmessage: (e) => sseEvents.push(JSON.parse(e.data)),
  });

  async function api(method, path, body) {
    const res = await sandbox.window.fetch('/api/' + path, {
      method,
      body: body !== undefined ? JSON.stringify(body) : undefined,
    });
    const text = await res.text();
    return { status: res.status, data: text ? JSON.parse(text) : null };
  }

  return {
    api,
    sseEvents,
    loadCalls,
    feedCalls,
    feedIOCalls,
    test: sandbox.__test,
  };
}

describe('WASM backend API contract parity (AAA)', () => {
  it('returns Notebook on GET /api/notebook, POST /api/save, and DELETE /api/cell/:id, and returns Cell on POST/PUT cell endpoints', async () => {
    const h = createHarness();

    const getNb = await h.api('GET', 'notebook');
    const saved = await h.api('POST', 'save', { srPath: null });
    const created = await h.api('POST', 'cell', {
      icAfter: -1,
      icType: 'CodeCell',
      icLang: 'Haskell',
      icSource: 'x = 1',
    });
    const updatedSrc = await h.api('PUT', `cell/${created.data.cellId}/source`, { ucSource: 'x = 2' });
    const updatedLang = await h.api('PUT', `cell/${created.data.cellId}/lang`, 'Python');
    const afterDel = await h.api('DELETE', `cell/${created.data.cellId}`);

    assert.equal(Array.isArray(getNb.data.nbCells), true);
    assert.equal(Array.isArray(saved.data.nbCells), true);
    assert.equal(saved.data.nbTitle, getNb.data.nbTitle);
    assert.equal(typeof created.data.cellId, 'number');
    assert.equal(created.data.cellSource, 'x = 1');
    assert.equal(updatedSrc.data.cellSource, 'x = 2');
    assert.equal(updatedLang.data.cellLang, 'Python');
    assert.equal(Array.isArray(afterDel.data.nbCells), true);
    assert.equal(afterDel.data.nbCells.some((c) => c.cellId === created.data.cellId), false);
  });

  it('deduplicates PUT /api/cell/:id followed immediately by POST /api/run/:id so a cell only runs once', async () => {
    const h = createHarness();
    const cells = h.test.WasmNbState.notebook.nbCells.filter((c) => c.cellType === 'CodeCell');
    const target = cells[1]; // md (D.toMarkdown' (D.take 5 df))

    await h.api('PUT', `cell/${target.cellId}`, { ucSource: 'md "hello"' });
    await h.api('POST', `run/${target.cellId}`);
    if (h.test.WasmNbState.runPromise) await h.test.WasmNbState.runPromise;

    const resultsForCell = h.sseEvents.filter(
      (e) => e.type === 'cellResult' && e.cellId === target.cellId
    );
    assert.equal(resultsForCell.length, 1);
  });

  it('clears all cell outputs and returns the updated Notebook on POST /api/reset', async () => {
    const h = createHarness();
    const cells = h.test.WasmNbState.notebook.nbCells.filter((c) => c.cellType === 'CodeCell');
    await h.test.wasmRunCells(new Set([cells[1].cellId]));
    assert.ok(cells[1].cellOutputs.length > 0);

    const res = await h.api('POST', 'reset');

    const clearedIds = new Set(
      h.sseEvents.filter((e) => e.type === 'cellResult' && e.outputs.length === 0).map((e) => e.cellId)
    );
    const readyEv = h.sseEvents.filter((e) => e.type === 'sessionStatus' && e.state === 'ready');
    assert.equal(Array.isArray(res.data.nbCells), true);
    assert.equal(
      res.data.nbCells.filter((c) => c.cellType === 'CodeCell').every((c) => c.cellOutputs.length === 0),
      true
    );
    assert.equal(clearedIds.has(cells[1].cellId), true);
    assert.ok(readyEv.length >= 1);
  });
});

describe('WASM semantic normalization & cell caching (AAA)', () => {
  it('normalizes away comments and blank lines while preserving pragmas, cabal headers, and indentation', () => {
    const h = createHarness();
    const norm = h.test.wasmNormalizeHaskell;

    const a = '-- cabal: build-depends: dataframe-mhs\n{-# LANGUAGE BangPatterns #-}\nx = 1 -- trailing\n{- block -}\n\n  + 2   ';
    const b = '-- cabal: build-depends: dataframe-mhs\n{-# LANGUAGE BangPatterns #-}\nx = 1\n  + 2';

    assert.equal(norm(a), norm(b));
  });

  it('skips semantically unchanged cells on re-run and invalidates on POST /api/cache/clear', async () => {
    const h = createHarness();
    const cells = h.test.WasmNbState.notebook.nbCells.filter((c) => c.cellType === 'CodeCell');
    const target = cells[1];

    // First run populates the semantic cache.
    await h.test.wasmRunCells(new Set([target.cellId]));
    const callsAfterFirst = h.feedCalls.length + h.feedIOCalls.length;

    // Comment-only edit should be a cache hit with zero evaluation.
    target.cellSource = target.cellSource + '\n-- just a comment';
    await h.test.wasmRunCells(new Set([target.cellId]));
    const callsAfterComment = h.feedCalls.length + h.feedIOCalls.length;

    // Clearing cache forces re-evaluation.
    await h.api('POST', `cache/clear?cell=${target.cellId}`);
    await h.test.wasmRunCells(new Set([target.cellId]));
    const callsAfterClear = h.feedCalls.length + h.feedIOCalls.length;

    assert.equal(callsAfterComment, callsAfterFirst);
    assert.ok(callsAfterClear > callsAfterComment);
  });
});

describe('WASM widget routing parity (AAA)', () => {
  it('re-runs a cell when its sibling dropdown changes, but skips self-rerender when its scatter lasso changes', async () => {
    const h = createHarness();
    const cells = h.test.WasmNbState.notebook.nbCells.filter((c) => c.cellType === 'CodeCell');
    const scatterCell = cells[2]; // cell 6: dropdown "feature" + scatterSelectWith "iris-petal-lasso"
    const tableCell = cells[3];   // cell 7: widgetRead "iris-petal-lasso"

    // Populate compiledEvalCells for all runnable cells.
    await h.test.wasmRunCells(new Set(cells.map((c) => c.cellId)));
    h.feedIOCalls.length = 0;

    // Changing the "feature" dropdown MUST re-run scatterCell (idx 2).
    await h.test.wasmHandleWidget(scatterCell.cellId, 'feature', 'sepal');
    const ranAfterDropdown = h.feedIOCalls.slice();

    h.feedIOCalls.length = 0;
    // Dragging the "iris-petal-lasso" scatter MUST skip scatterCell (idx 2) and run tableCell (idx 3).
    await h.test.wasmHandleWidget(scatterCell.cellId, 'iris-petal-lasso', '[0,1,2]');
    const ranAfterLasso = h.feedIOCalls.slice();

    assert.equal(ranAfterDropdown.some((e) => e.includes('_sabela_val_2')), true);
    assert.equal(ranAfterLasso.some((e) => e.includes('_sabela_val_2')), false);
    assert.equal(ranAfterLasso.some((e) => e.includes('_sabela_val_3')), true);
    assert.equal(tableCell.cellOutputs.length > 0, true);
  });
});

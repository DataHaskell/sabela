// Built-in node:test Arrange-Act-Assert steward for TEA mobileUpdate.
// Every input state is deeply frozen to guarantee zero in-place mutation.
//
//   node --test tools/mobile-update-test.mjs

import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const readJs = (rel) => readFileSync(new URL('../' + rel, import.meta.url), 'utf8');

const tea = new Function(
  [
    readJs('static/src/index/js/model/mobile-model.js'),
    readJs('static/src/index/js/update/mobile-update.js'),
    'return { initialMobileModel, mobileUpdate };',
  ].join('\n')
)();

function deepFreeze(obj) {
  if (!obj || typeof obj !== 'object') return obj;
  Object.freeze(obj);
  for (const k of Object.keys(obj)) deepFreeze(obj[k]);
  return obj;
}

describe('mobileUpdate (mobile reading/editing TEA transitions)', () => {
  it('defaults public/WASM notebooks to reading mode and local notebooks to editing mode', () => {
    const pub = tea.initialMobileModel(true);
    const local = tea.initialMobileModel(false);

    assert.equal(pub.mode, 'reading');
    assert.equal(local.mode, 'editing');
    assert.equal(pub.softWrap, true);
    assert.equal(pub.focusedCellId, null);
  });

  it('toggles between reading and editing and closes focused editor when returning to reading', () => {
    const opened = deepFreeze(
      tea.mobileUpdate(tea.initialMobileModel(true), { type: 'OpenFocusedEditor', cellId: 4 }).model
    );

    const { model, cmds } = tea.mobileUpdate(opened, { type: 'ToggleMode' });

    assert.equal(model.mode, 'reading');
    assert.equal(model.focusedCellId, null);
    assert.deepEqual(cmds, [
      { type: 'SyncMobileMode', mode: 'reading' },
      { type: 'CloseFocusedEditorDom' },
    ]);
  });

  it('opens and closes the focused cell editor without mutating prior state', () => {
    const initial = deepFreeze(tea.initialMobileModel(true));

    const opened = tea.mobileUpdate(initial, { type: 'OpenFocusedEditor', cellId: 9 });
    const closed = tea.mobileUpdate(deepFreeze(opened.model), { type: 'CloseFocusedEditor' });

    assert.equal(opened.model.mode, 'editing');
    assert.equal(opened.model.focusedCellId, 9);
    assert.equal(closed.model.focusedCellId, null);
    assert.deepEqual(closed.cmds, [{ type: 'CloseFocusedEditorDom', cellId: 9 }]);
  });

  it('toggles softWrap and emits ApplySoftWrap', () => {
    const initial = deepFreeze(tea.initialMobileModel(false));

    const { model, cmds } = tea.mobileUpdate(initial, { type: 'ToggleSoftWrap' });

    assert.equal(model.softWrap, false);
    assert.deepEqual(cmds, [{ type: 'ApplySoftWrap', softWrap: false }]);
  });

  it('keeps insert sheet and WASM kernel sheet mutually exclusive', () => {
    const withInsert = deepFreeze(
      tea.mobileUpdate(tea.initialMobileModel(false), { type: 'OpenInsertSheet', afterId: 2 }).model
    );

    const { model, cmds } = tea.mobileUpdate(withInsert, { type: 'ToggleWasmSheet', open: true });

    assert.equal(model.wasmSheetOpen, true);
    assert.equal(model.insertSheetAfterId, null);
    assert.deepEqual(cmds, [{ type: 'SyncWasmSheet', open: true }]);
  });
});

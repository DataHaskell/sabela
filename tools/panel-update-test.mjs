// Built-in node:test Arrange-Act-Assert steward for TEA panelUpdate and widgetUiUpdate.
// Every input state is deeply frozen to guarantee zero in-place mutation.
//
//   node --test tools/panel-update-test.mjs

import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const readJs = (rel) => readFileSync(new URL('../' + rel, import.meta.url), 'utf8');

const tea = new Function(
  [
    readJs('static/src/index/js/model/panel-model.js'),
    readJs('static/src/index/js/model/widget-ui-model.js'),
    readJs('static/src/index/js/update/panel-update.js'),
    readJs('static/src/index/js/update/widget-ui-update.js'),
    'return { initialPanelModel, panelUpdate, widgetUiEmpty, widgetUiUpdate };',
  ].join('\n')
)();

function deepFreeze(obj) {
  if (!obj || typeof obj !== 'object') return obj;
  Object.freeze(obj);
  for (const k of Object.keys(obj)) deepFreeze(obj[k]);
  return obj;
}

describe('panelUpdate (TEA tagged union)', () => {
  it('enters design mode cleanly and emits RefreshSources without mutating prior state', () => {
    const before = deepFreeze(tea.initialPanelModel());

    const { model, cmds } = tea.panelUpdate(before, {
      type: 'OpenDesign',
      cellId: 7,
      afterId: 6,
      markAsked: 'line',
    });

    assert.equal(model.mode, 'design');
    assert.equal(model.design.cellId, 7);
    assert.equal(model.join, null);
    assert.equal(model.reuse, null);
    assert.deepEqual(cmds, [{ type: 'RefreshSources' }]);
  });

  it('prevents join and reuse modes from ever coexisting', () => {
    const openedJoin = deepFreeze(
      tea.panelUpdate(tea.initialPanelModel(), {
        type: 'OpenJoin',
        left: 'gdp',
        right: 'population',
        how: 'innerJoin',
      }).model
    );

    const { model, cmds } = tea.panelUpdate(openedJoin, {
      type: 'OpenReuse',
      reuse: { table: 'gdp', values: {} },
    });

    assert.equal(model.mode, 'reuse');
    assert.equal(model.join, null);
    assert.equal(model.reuse.table, 'gdp');
    assert.deepEqual(cmds, [{ type: 'LoadReuseColumns', table: 'gdp' }]);
  });

  it('populates columns for matching sourceRef, clears awaiting, and schedules apply', () => {
    const opened = tea.panelUpdate(tea.initialPanelModel(), {
      type: 'OpenDesign',
      cellId: null,
      source: { kind: 'binding', ref: 'gdp', columns: [] },
    }).model;
    const waiting = deepFreeze({
      ...opened,
      design: { ...opened.design, awaiting: { src: opened.design.source, inFlight: false } },
    });

    const { model, cmds } = tea.panelUpdate(waiting, {
      type: 'SetColumns',
      sourceRef: 'gdp',
      columns: [{ name: 'Year', raw: 'Int' }],
    });

    assert.equal(model.design.awaiting, null);
    assert.equal(model.design.columns.length, 1);
    assert.deepEqual(cmds, [{ type: 'ScheduleApply', delay: 0 }]);
  });

  it('ignores SetColumns for a stale sourceRef', () => {
    const opened = deepFreeze(
      tea.panelUpdate(tea.initialPanelModel(), {
        type: 'OpenDesign',
        cellId: null,
        source: { kind: 'binding', ref: 'gdp', columns: [] },
      }).model
    );

    const { model, cmds } = tea.panelUpdate(opened, {
      type: 'SetColumns',
      sourceRef: 'other_table',
      columns: [{ name: 'x', raw: 'Int' }],
    });

    assert.strictEqual(model, opened);
    assert.deepEqual(cmds, []);
  });
});

describe('widgetUiUpdate (stateless two-tier widgets)', () => {
  it('commits grid presentation state and emits HydrateWidget when WidgetReady arrives', () => {
    const empty = deepFreeze(tea.widgetUiEmpty());
    const committed = deepFreeze(
      tea.widgetUiUpdate(empty, {
        type: 'WidgetUiCommit',
        cellId: 3,
        widgetId: 'grid:0',
        kind: 'grid',
        state: { sort: { col: 1, desc: true }, page: 2, pageSize: 25, query: 'abc', selected: [4] },
      }).widgetUi
    );

    const { cmds } = tea.widgetUiUpdate(committed, {
      type: 'WidgetReady',
      cellId: 3,
      widgetId: 'grid:0',
      kind: 'grid',
    });

    assert.deepEqual(cmds, [
      {
        type: 'HydrateWidget',
        cellId: 3,
        widgetId: 'grid:0',
        kind: 'grid',
        state: { sort: { col: 1, desc: true }, page: 2, pageSize: 25, query: 'abc', selected: [4] },
      },
    ]);
  });

  it('drops only the cleared cell state on CellCleared', () => {
    let ui = tea.widgetUiEmpty();
    ui = tea.widgetUiUpdate(ui, {
      type: 'WidgetUiCommit',
      cellId: 1,
      widgetId: 'sc_1_p',
      kind: 'scatter',
      state: { view: { ux: 2, uy: 2, cx: 1, cy: 1 }, selected: [0] },
    }).widgetUi;
    ui = tea.widgetUiUpdate(ui, {
      type: 'WidgetUiCommit',
      cellId: 2,
      widgetId: 'grid:0',
      kind: 'grid',
      state: { page: 3 },
    }).widgetUi;
    const frozen = deepFreeze(ui);

    const { widgetUi } = tea.widgetUiUpdate(frozen, { type: 'CellCleared', cellId: 1 });

    assert.deepEqual(
      tea.widgetUiUpdate(widgetUi, { type: 'WidgetReady', cellId: 1, widgetId: 'sc_1_p' }).cmds,
      []
    );
    assert.equal(
      tea.widgetUiUpdate(widgetUi, { type: 'WidgetReady', cellId: 2, widgetId: 'grid:0' }).cmds[0]
        .state.page,
      3
    );
  });
});

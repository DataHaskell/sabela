// ── TEA Runtime: Central store & command interpreter ─────────────
// Owns the canonical TEA state (`panelModel`, `widgetUi`) and executes the
// pure commands emitted by `panelUpdate` and `widgetUiUpdate`.

const appStore = {
  panel: initialPanelModel(),
  widgetUi: widgetUiEmpty(),
};

function getPanelModel() {
  return appStore.panel;
}

function getWidgetUi() {
  return appStore.widgetUi;
}

// Shallow-clone form snapshots so legacy mutable views (`joinForm`, `reuseForm`)
// cannot mutate canonical `appStore.panel` state in place.
function clonePanelForm(obj) {
  if (!obj || typeof obj !== 'object') return null;
  const out = Object.assign({}, obj);
  if (obj.cols && typeof obj.cols === 'object') out.cols = Object.assign({}, obj.cols);
  if (obj.values && typeof obj.values === 'object') out.values = Object.assign({}, obj.values);
  if (Array.isArray(obj.keys)) out.keys = obj.keys.slice();
  if (Array.isArray(obj.filters)) out.filters = obj.filters.slice();
  return out;
}

// Keep legacy top-level views (`joinForm`, `reuseForm`) coherent with the
// tagged union without aliasing mutable objects into `appStore.panel`.
function syncPanelViews(panel) {
  if (panel.mode === 'join') {
    joinForm = clonePanelForm(panel.join);
    reuseForm = null;
  } else if (panel.mode === 'reuse') {
    reuseForm = clonePanelForm(panel.reuse);
    joinForm = null;
  } else {
    joinForm = null;
    reuseForm = null;
  }
}

function executePanelCmds(cmds, opts) {
  const promises = [];
  if (!Array.isArray(cmds) || (opts && opts.skipCommands)) return promises;
  for (const cmd of cmds) {
    if (!cmd || !cmd.type) continue;
    if (cmd.type === 'CancelApplyTimer') {
      if (typeof designer !== 'undefined' && designer && designer.timer) {
        clearTimeout(designer.timer);
        designer.timer = null;
      }
    } else if (cmd.type === 'RefreshSources') {
      if (typeof designerRefreshSources === 'function') {
        const p = designerRefreshSources();
        if (p && typeof p.then === 'function') promises.push(p);
      }
    } else if (cmd.type === 'ScheduleApply') {
      if (typeof scheduleApply === 'function') scheduleApply(cmd.delay);
    }
  }
  return promises;
}

function dispatchPanel(msg, opts) {
  const res = panelUpdate(appStore.panel, msg);
  appStore.panel = res.model;
  syncPanelViews(res.model);
  const promises = executePanelCmds(res.cmds, opts);
  return Object.assign({}, res, { promises });
}

function dispatchWidgetUi(msg, sourceWindow, targetOrigin) {
  const res = widgetUiUpdate(appStore.widgetUi, msg);
  appStore.widgetUi = res.widgetUi;
  const origin =
    targetOrigin === '*' || targetOrigin === 'null'
      ? '*'
      : targetOrigin ||
        (typeof window !== 'undefined' && window.location && window.location.origin !== 'null'
          ? window.location.origin
          : '*');
  for (const cmd of res.cmds) {
    if (cmd.type === 'HydrateWidget' && sourceWindow) {
      try {
        sourceWindow.postMessage(
          {
            type: 'widgetHydrate',
            widgetId: cmd.widgetId,
            kind: cmd.kind,
            state: cmd.state,
          },
          origin
        );
      } catch (_e) {
        /* iframe detached meanwhile */
      }
    }
  }
  return res;
}

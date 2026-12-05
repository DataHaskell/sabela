// ── History: actions, undo, redo ─────────────────────────────────
// Each thing the user does through the UI is one action: the server records
// whatever changed between its start and its end as one step, on disk under
// the workspace's .sabela/history, and undoing puts back exactly that. Work
// done outside an action (typing in a cell) becomes a step of its own.

let actionDepth = 0;

// Run `fn` as one step. Actions started inside another join it.
async function withAction(label, fn, key) {
  if (actionDepth > 0) return fn();
  actionDepth++;
  try {
    await api('POST', 'history/begin', { hbLabel: label, hbKey: key || null }).catch(() => {});
    return await fn();
  } finally {
    actionDepth--;
    const step = await api('POST', 'history/commit').catch(() => null);
    if (step) onStepRecorded(step);
    refreshUndoButtons();
  }
}

/* A step was recorded. The note offering to undo a change of chart type is
about one step: it takes that step's id when the step is recorded, and is
withdrawn when any other step follows, so its buttons can never act on
something else. */
function onStepRecorded(step) {
  const tc = designer.typeChange;
  if (!tc) return;
  if (!tc.id && step.aiLabel === tc.label) tc.id = step.aiId;
  else if (step.aiId !== tc.id) {
    designer.typeChange = null;
    renderDesigner();
  }
}

// Make a global function run as an action, labelled from its arguments.
function asAction(name, labelOf, keyOf) {
  const original = window[name];
  if (typeof original !== 'function') return;
  window[name] = function (...args) {
    const label = labelOf.apply(this, args);
    if (!label) return original.apply(this, args);
    return withAction(
      label,
      () => original.apply(this, args),
      keyOf ? keyOf.apply(this, args) : ''
    );
  };
}

function chartActionLabel() {
  if (designer.actionLabel) return designer.actionLabel;
  if (!designer.spec || !designer.source || designer.blocked) return '';
  return designer.cellId == null ? 'Added a chart of ' + designer.source.label : 'Changed a chart';
}

// A run of tweaks to one chart is one step; a change of type is its own.
function chartActionKey() {
  const own = designer.actionKey;
  const key =
    own || (designer.actionLabel || designer.cellId == null ? '' : 'chart:' + designer.cellId);
  designer.actionLabel = null;
  designer.actionKey = null;
  return key;
}

asAction('applySpec', chartActionLabel, chartActionKey);
asAction(
  'runJoin',
  () => (joinForm ? 'Joined ' + joinForm.left + ' and ' + joinForm.right : ''),
  () => 'join:' + joinForm.name
);
asAction('runReuse', () =>
  reuseForm ? 'Drew ' + componentShortName(reuseForm.component) + ' from ' + reuseForm.table : ''
);
asAction('loadCheckedDatasets', () => {
  const n = [...dataChecked].filter((p) => !loadedBindingFor(p)).length;
  return n ? 'Loaded ' + n + (n === 1 ? ' dataset' : ' datasets') : '';
});
asAction('addPackageToNotebook', (pkg) => 'Added the ' + pkg + ' package');
asAction('designerSetSource', (src) =>
  src && (src.kind === 'file' || src.untyped) ? 'Loaded ' + src.ref : ''
);
asAction('insertKind', (kind) => (kind === 'chart' || kind === 'join' ? '' : 'Added a ' + kind));

async function refreshUndoButtons() {
  let list = [];
  try {
    list = await api('GET', 'history');
  } catch (_e) {
    return;
  }
  const undo = document.getElementById('btn-undo');
  const redo = document.getElementById('btn-redo');
  const last = list.find((a) => !a.aiUndone);
  const undone = list.filter((a) => a.aiUndone).pop();
  if (undo) {
    undo.disabled = !last;
    undo.title = last ? 'Undo: ' + last.aiLabel + ' (Ctrl+Z)' : 'Nothing to undo';
  }
  if (redo) {
    redo.disabled = !undone;
    redo.title = undone ? 'Redo: ' + undone.aiLabel : 'Nothing to redo';
  }
  return list;
}

/* Undo or redo a step (the latest unless an id is given). If cells it
changed have been edited since, the server says so and nothing is touched
until the user chooses. */
async function undoStep(opts) {
  opts = opts || {};
  const send = (force) =>
    api('POST', 'history/undo', {
      urId: opts.id == null ? null : opts.id,
      urForce: force,
      urRedo: !!opts.redo,
    });
  if (typeof flushDrafts === 'function') await flushDrafts().catch(() => {});
  let res = await send(false);
  if (!res.urOk && res.urLabel && (res.urLater || []).length) {
    // Later steps of the person's own moved the same cell on: the way back
    // to this point is through them, newest first.
    const later = res.urLater;
    const ok = await askConfirm({
      title:
        'Undo "' +
        res.urLabel +
        '" and the ' +
        (later.length === 1 ? 'step' : later.length + ' steps') +
        ' after it on this cell?',
      message:
        'This step cannot be undone alone, because the same cell was changed again afterwards: ' +
        groupLabels(later.map(([, label]) => label)).join('; ') +
        '. All of these are undone together; you can redo them. Other work is kept.',
      confirmLabel: 'Undo all ' + (later.length + 1),
    });
    if (!ok) return null;
    for (const [id] of later.slice().reverse()) {
      const step = await api('POST', 'history/undo', { urId: id, urForce: false, urRedo: false });
      if (!step.urOk) {
        setStatus('Could not undo "' + step.urLabel + '": ' + step.urConflicts.join(' '), 'error');
        render(await api('GET', 'notebook'));
        refreshUndoButtons();
        return null;
      }
    }
    res = await send(false);
  }
  // A step already undone (or already in place) is not a conflict to force.
  const settled = res.urConflicts.some((c) => /^That step is already/.test(c));
  if (!res.urOk && res.urConflicts.length && res.urLabel && !settled) {
    const ok = await askConfirm({
      title: (opts.redo ? 'Redo "' : 'Undo "') + res.urLabel + '"?',
      message:
        res.urConflicts.join(' ') +
        ' Going ahead replaces those later edits with what this step had.',
      confirmLabel: opts.redo ? 'Redo anyway' : 'Undo anyway',
      danger: true,
    });
    if (!ok) return null;
    res = await send(true);
  }
  if (!res.urOk) {
    setStatus(res.urConflicts.join(' ') || 'Nothing to undo', 'error');
    return null;
  }
  render(await api('GET', 'notebook'));
  setStatus(
    (opts.redo ? 'Redid: ' : 'Undid: ') +
      res.urLabel +
      (res.urRestarted ? ' (kernel restarting)' : ''),
    'ok'
  );
  if (!opts.keepDesigner) designerAfterUndo();
  refreshUndoButtons();
  return res;
}

// The panel follows the notebook: its chart may be gone, or back as it was.
function designerAfterUndo() {
  reuseForm = null;
  joinForm = null;
  const id = designer.cellId;
  const still = id != null && notebook.nbCells.some((c) => c.cellId === id);
  if (typeof refreshPanel === 'function') refreshPanel();
  if (id == null) return renderDesigner();
  if (!still) return closeDesigner();
  designer.typeChange = null;
  designer.note = null;
  designer.filterEdit = null;
  // What the cell now says is shown at once; the rest follows its redraw.
  const cell = notebook.nbCells.find((c) => c.cellId === id);
  const mark = cell && /\bC\.mark C\.(\w+)/.exec(cell.cellSource);
  const data = cell && parseChartData(chartOperandIn(cell.cellSource));
  if (mark && designer.spec) designer.spec.mark = mark[1].toLowerCase();
  if (data && designer.source) designer.source.filters = data.filters;
  designer.reopenOnResult = id;
  renderDesigner();
}

function undoLast() {
  return undoStep({});
}

function redoLast() {
  return undoStep({ redo: true });
}

// Labels in order, with a run of the same one written once: "X ×5".
function groupLabels(labels) {
  const out = [];
  for (const l of labels) {
    const last = out[out.length - 1];
    if (last && last.label === l) last.n++;
    else out.push({ label: l, n: 1 });
  }
  return out.map((g) => (g.n > 1 ? g.label + ' ×' + g.n : g.label));
}

function historyTime(seconds) {
  const d = new Date(seconds * 1000);
  return d.toLocaleTimeString([], { hour: '2-digit', minute: '2-digit' });
}

// The steps so far, newest first, each with its own undo.
async function openHistoryMenu(anchor) {
  closeCtxMenu();
  const list = (await refreshUndoButtons()) || [];
  const menu = document.createElement('div');
  menu.className = 'ctx-menu history-menu';
  menu.onclick = (e) => e.stopPropagation();
  if (!list.length) {
    const none = document.createElement('div');
    none.className = 'design-hint';
    none.textContent = 'Nothing yet. Steps appear here as you work.';
    menu.appendChild(none);
  }
  if (list.length) {
    const count = document.createElement('div');
    count.className = 'history-count';
    count.textContent =
      list.length +
      (list.length === 1 ? ' step' : ' steps') +
      ', newest first' +
      (list.length > 8 ? ' (scroll for older)' : '');
    menu.appendChild(count);
  }
  for (const a of list.slice(0, 60)) {
    const row = document.createElement('div');
    row.className = 'history-row' + (a.aiUndone ? ' undone' : '');
    const label = document.createElement('span');
    label.className = 'history-label';
    label.textContent = a.aiLabel;
    const when = document.createElement('span');
    when.className = 'history-when';
    when.textContent = historyTime(a.aiTime);
    const act = designButton(a.aiUndone ? 'Redo' : 'Undo', async () => {
      closeCtxMenu();
      await undoStep({ id: a.aiId, redo: a.aiUndone });
    });
    row.append(label, when, act);
    menu.appendChild(row);
  }
  setTimeout(() => {
    document.body.appendChild(menu);
    const r = anchor.getBoundingClientRect();
    menu.style.left =
      Math.max(8, Math.min(r.left, window.innerWidth - menu.offsetWidth - 8)) + 'px';
    menu.style.top = Math.min(r.bottom + 4, window.innerHeight - menu.offsetHeight - 8) + 'px';
    activeCtxMenu = menu;
  }, 0);
}

// Ctrl/Cmd+Z undoes a step when the keys are not an editor's own.
document.addEventListener('keydown', (e) => {
  if (!(e.ctrlKey || e.metaKey) || e.key.toLowerCase() !== 'z') return;
  const el = document.activeElement;
  const typing =
    (el && (el.tagName === 'INPUT' || el.tagName === 'TEXTAREA' || el.isContentEditable)) ||
    document.querySelector('.CodeMirror-focused');
  if (typing) return;
  e.preventDefault();
  if (e.shiftKey) redoLast();
  else undoLast();
});

setTimeout(refreshUndoButtons, 1500);

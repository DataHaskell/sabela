// ── Grid editor: inline editing, row ops, undo/redo, widget sync ─
// Wires spreadsheet-style cell editing and row mutations into the live grid,
// pushing compact op-log patches back to Haskell via Sabela's widget bridge.

function sabelaGridSendEdit(state) {
  if (!state.editable) return;
  if (state.awModel) {
    state.awModel.set('ops', state.ops);
    state.awModel.save_changes();
    return;
  }
  if (parent === window || !state.editWidget) return;
  try {
    parent.postMessage(
      {
        type: 'widget',
        name: state.editWidget,
        value: sabelaGridSerializeOps(state.ops),
      },
      sabelaGridTargetOrigin()
    );
  } catch (_e) {}
}

function sabelaGridSyncFromOps(state) {
  const applied = sabelaGridApplyOps(state.baseRows, state.cols.length, state.ops);
  state.raw = {
    ...state.raw,
    rows: applied.rows,
    total: Math.max(applied.rows.length, (state.baseTotal ?? state.baseRows.length) + (applied.rows.length - state.baseRows.length)),
  };
  state.dirtyCells = applied.dirtyCells;
  state.addedRows = applied.addedRows;
  for (const r of [...state.selected]) {
    if (r >= state.raw.rows.length) state.selected.delete(r);
  }
}

function sabelaGridMutate(state, op) {
  if (!state.editable) return;
  state.ops = sabelaGridPushOp(state.ops, op);
  state.redoStack = [];
  sabelaGridSyncFromOps(state);
  if (state.refresh) state.refresh();
  if (state.renderDrawer) state.renderDrawer();
  sabelaGridCommitUi(state);
  sabelaGridSendEdit(state);
}

function sabelaGridUndo(state) {
  if (!state.editable || !state.ops.length) return;
  const popped = state.ops[state.ops.length - 1];
  state.ops = state.ops.slice(0, -1);
  state.redoStack.push(popped);
  sabelaGridSyncFromOps(state);
  if (state.refresh) state.refresh();
  if (state.renderDrawer) state.renderDrawer();
  sabelaGridCommitUi(state);
  sabelaGridSendEdit(state);
}

function sabelaGridRedo(state) {
  if (!state.editable || !state.redoStack.length) return;
  const op = state.redoStack.pop();
  state.ops = state.ops.concat([op]);
  sabelaGridSyncFromOps(state);
  if (state.refresh) state.refresh();
  if (state.renderDrawer) state.renderDrawer();
  sabelaGridCommitUi(state);
  sabelaGridSendEdit(state);
}

function sabelaGridResetEdits(state) {
  if (!state.editable || !state.ops.length) return;
  state.ops = [];
  state.redoStack = [];
  sabelaGridSyncFromOps(state);
  if (state.refresh) state.refresh();
  if (state.renderDrawer) state.renderDrawer();
  sabelaGridCommitUi(state);
  sabelaGridSendEdit(state);
}

function sabelaGridDefaultRow(cols) {
  return cols.map((col) => {
    const isMaybe = /^Maybe\s+/.test(col.type || '');
    if (isMaybe) return '';
    if (col.kind === 'int') return '0';
    if (col.kind === 'num') return '0.0';
    if (col.kind === 'bool') return 'False';
    return '';
  });
}

function sabelaGridEditToolbar(state) {
  const bar = document.createElement('div');
  bar.className = 'sg-edit-bar';

  const btn = (label, title, disabled, cls, onClick) => {
    const b = document.createElement('button');
    b.type = 'button';
    b.className = 'sg-btn' + (cls ? ' ' + cls : '');
    b.textContent = label;
    if (title) b.title = title;
    b.disabled = !!disabled;
    b.onclick = onClick;
    bar.appendChild(b);
    return b;
  };

  btn('+ Row', 'Append a new row', false, '', () => {
    sabelaGridMutate(state, { op: 'add', values: sabelaGridDefaultRow(state.cols) });
    const newIdx = state.raw.rows.length - 1;
    state.selected.clear();
    state.selected.add(newIdx);
    state.current = newIdx;
    const pos = state.order.indexOf(newIdx);
    if (pos >= 0) state.page = Math.floor(pos / state.pageSize);
    if (state.repaint) state.repaint();
    sabelaGridOpenDrawer(state, newIdx, 0);
  });

  const sel = [...state.selected].sort((a, b) => a - b);
  btn('Dup', 'Duplicate selected row', sel.length === 0, '', () => {
    const target = sel[sel.length - 1];
    sabelaGridMutate(state, { op: 'dup', row: target });
    state.selected.clear();
    state.selected.add(target + 1);
    state.current = target + 1;
    if (state.repaint) state.repaint();
  });

  btn(
    sel.length > 1 ? `Delete (${sel.length})` : 'Delete',
    'Delete selected row(s)',
    sel.length === 0,
    'sg-btn-danger',
    () => {
      const desc = [...state.selected].sort((a, b) => b - a);
      state.selected.clear();
      for (const r of desc) {
        state.ops = sabelaGridPushOp(state.ops, { op: 'del', row: r });
      }
      state.redoStack = [];
      sabelaGridSyncFromOps(state);
      if (state.refresh) state.refresh();
      if (state.renderDrawer) state.renderDrawer();
      sabelaGridCommitUi(state);
      sabelaGridSendEdit(state);
    }
  );

  btn('Undo', 'Undo last edit (Ctrl/Cmd+Z)', state.ops.length === 0, '', () => sabelaGridUndo(state));
  btn('Redo', 'Redo edit (Ctrl/Cmd+Shift+Z)', state.redoStack.length === 0, '', () =>
    sabelaGridRedo(state)
  );

  const sp = document.createElement('span');
  sp.className = 'sg-spacer';
  bar.appendChild(sp);

  if (state.ops.length > 0) {
    const badge = document.createElement('span');
    badge.className = 'sg-badge';
    badge.textContent = `${state.ops.length} edit${state.ops.length === 1 ? '' : 's'}`;
    bar.appendChild(badge);
    btn('Reset', 'Discard all edits', false, 'sg-btn-danger', () => sabelaGridResetEdits(state));
  }

  return bar;
}

function sabelaGridStartCellEdit(state, rowIdx, colIdx, td) {
  const col = state.cols[colIdx];
  const cur = String(state.raw.rows[rowIdx][colIdx] ?? '');
  const isMaybe = /^Maybe\s+/.test(col.type || '');

  if (col.kind === 'bool' && !isMaybe) {
    sabelaGridMutate(state, {
      op: 'set',
      row: rowIdx,
      col: colIdx,
      val: cur === 'True' ? 'False' : 'True',
    });
    return;
  }

  if (sabelaGridIsMultiline(cur)) {
    sabelaGridOpenDrawer(state, rowIdx, colIdx);
    return;
  }

  const input = document.createElement('input');
  input.type = 'text';
  input.className = 'sg-inline-input';
  input.spellcheck = false;
  input.value = cur;
  td.textContent = '';
  td.appendChild(input);
  input.focus();
  input.select();

  let done = false;
  const finish = (commitChanges, move) => {
    if (done) return;
    done = true;
    if (commitChanges) {
      const check = sabelaGridValidateCell(input.value, col);
      if (!check.ok) {
        done = false;
        input.classList.add('sg-invalid');
        input.title = check.msg;
        input.focus();
        return;
      }
      if (check.value !== cur) {
        sabelaGridMutate(state, { op: 'set', row: rowIdx, col: colIdx, val: check.value });
      } else if (state.repaint) {
        state.repaint();
      }
    } else if (state.repaint) {
      state.repaint();
    }
    if (move) sabelaGridMoveEdit(state, rowIdx, colIdx, move);
  };

  input.onkeydown = (ev) => {
    ev.stopPropagation();
    if (ev.key === 'Escape') {
      ev.preventDefault();
      finish(false, null);
    } else if (ev.key === 'Enter') {
      ev.preventDefault();
      finish(true, { dr: ev.shiftKey ? -1 : 1, dc: 0 });
    } else if (ev.key === 'Tab') {
      ev.preventDefault();
      finish(true, { dr: 0, dc: ev.shiftKey ? -1 : 1 });
    }
  };
  input.onblur = () => finish(true, null);
}

function sabelaGridMoveEdit(state, rowIdx, colIdx, move) {
  let nextCol = colIdx + move.dc;
  let pos = state.order.indexOf(rowIdx) + move.dr;
  if (nextCol >= state.cols.length) {
    nextCol = 0;
    pos += 1;
  } else if (nextCol < 0) {
    nextCol = state.cols.length - 1;
    pos -= 1;
  }
  if (pos < 0 || pos >= state.order.length) return;
  const nextRow = state.order[pos];
  const targetPage = Math.floor(pos / state.pageSize);
  if (targetPage !== state.page) {
    state.page = targetPage;
    if (state.repaint) state.repaint();
  }
  requestAnimationFrame(() => {
    const td = state.container.querySelector(
      `td[data-row="${nextRow}"][data-col="${nextCol}"]`
    );
    if (td) sabelaGridStartCellEdit(state, nextRow, nextCol, td);
  });
}

function sabelaGridBindEditKeys(state) {
  state.container.addEventListener('keydown', (ev) => {
    const tag = ev.target && ev.target.tagName;
    if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT') return;
    if (ev.key === 'Escape' && state.drawerRow != null) {
      sabelaGridCloseDrawer(state);
    } else if ((ev.ctrlKey || ev.metaKey) && ev.key.toLowerCase() === 'z') {
      ev.preventDefault();
      if (ev.shiftKey) sabelaGridRedo(state);
      else sabelaGridUndo(state);
    } else if ((ev.ctrlKey || ev.metaKey) && ev.key.toLowerCase() === 'y') {
      ev.preventDefault();
      sabelaGridRedo(state);
    }
  });
}

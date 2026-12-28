// ── Grid drawer: row & multiline cell inspector / editor ─────────
// Opens below the table for inspecting or editing full rows (especially
// multiline text and Haskell code in JSONL datasets). Works in both read-only
// and editable grids.

function sabelaGridEditStyle(t) {
  if (document.getElementById('sabela-grid-edit-style')) return;
  const s = document.createElement('style');
  s.id = 'sabela-grid-edit-style';
  s.textContent = `
.sg-edit-bar{display:flex;align-items:center;gap:6px;flex-wrap:wrap;padding:0 0 10px}
.sg-btn{background:${t.raised};border:1px solid ${t.inputBorder};border-radius:6px;
  color:${t.fgBright};font:inherit;font-size:12px;font-weight:700;padding:4px 10px;
  cursor:pointer;line-height:1.4;transition:background .15s,border-color .15s,color .15s}
.sg-btn:hover:not(:disabled){border-color:${t.accent};color:${t.accent};background:${t.accentDim}}
.sg-btn:disabled{opacity:.42;cursor:default}
.sg-btn.sg-btn-danger:hover:not(:disabled){border-color:${t.danger};color:${t.danger};background:transparent}
.sg-badge{font-size:11.5px;font-weight:700;color:${t.accent};padding:3px 9px;border-radius:999px;
  background:${t.accentDim}}
.sg-spacer{flex:1}
.sg-idx-wrap{display:inline-flex;align-items:center;gap:4px}
.sg-inspect{background:transparent;border:none;color:${t.dim};cursor:pointer;font-size:11px;
  padding:0 2px;opacity:.5;line-height:1}
.sg tbody tr:hover .sg-inspect,.sg-inspect:focus{opacity:1;color:${t.accent}}
.sg td.sg-editable{cursor:text}
.sg td.sg-dirty{background:rgba(${t.scale},${t.dark ? 0.14 : 0.09});
  box-shadow:inset 2px 0 0 ${t.accent}}
.sg tbody tr.sg-added td:first-child{box-shadow:inset 3px 0 0 ${t.accent}}
.sg-inline-input{width:100%;min-width:60px;box-sizing:border-box;background:${t.raised};
  color:${t.fgBright};border:1px solid ${t.accent};border-radius:4px;font:inherit;
  padding:3px 6px;outline:none;box-shadow:0 0 0 2px rgba(${t.scale},.16)}
.sg-inline-input.sg-invalid{border-color:${t.danger}}
.sg-drawer{margin-top:12px;border:1px solid ${t.border};border-radius:8px;background:${t.raised};
  box-shadow:${t.shadow};padding:12px 14px}
.sg-d-head{display:flex;align-items:center;gap:8px;padding-bottom:10px;
  border-bottom:1px solid ${t.border};margin-bottom:12px;flex-wrap:wrap}
.sg-d-title{font-weight:700;font-size:13px;color:${t.fgBright}}
.sg-d-fields{display:flex;flex-direction:column;gap:12px;max-height:460px;overflow-y:auto}
.sg-d-field{display:flex;flex-direction:column;gap:5px}
.sg-d-label{display:flex;align-items:center;gap:8px;font-size:12px}
.sg-d-name{font-weight:700;color:${t.fgBright}}
.sg-d-type{color:${t.dim};font-size:11px}
.sg-d-pre{margin:0;padding:8px 10px;border:1px solid ${t.border};border-radius:6px;
  background:${t.bg};white-space:pre-wrap;word-break:break-word;
  font-family:'Nordwand Mono','JetBrains Mono',ui-monospace,SFMono-Regular,monospace;
  font-size:12px;max-height:220px;overflow:auto;line-height:1.45}
.sg-d-input,.sg-d-area{width:100%;box-sizing:border-box;background:${t.raised};color:${t.fgBright};
  border:1px solid ${t.inputBorder};border-radius:6px;font-size:12.5px;padding:6px 10px;
  outline:none;line-height:1.45;transition:border-color .15s,box-shadow .15s}
.sg-d-area{font-family:'Nordwand Mono','JetBrains Mono',ui-monospace,SFMono-Regular,monospace;resize:vertical}
.sg-d-input:focus,.sg-d-area:focus{border-color:${t.accent};box-shadow:0 0 0 3px rgba(${t.scale},.16)}
.sg-d-input.sg-invalid,.sg-d-area.sg-invalid{border-color:${t.danger}}
.sg-d-err{color:${t.danger};font-size:11.5px;font-weight:700}
.sg-d-bool{display:inline-flex;align-items:center;gap:8px;font-size:12.5px;cursor:pointer}
`;
  document.head.appendChild(s);
}

function sabelaGridNotifyHeight() {
  if (parent === window) return;
  requestAnimationFrame(() => {
    try {
      const h = document.documentElement.scrollHeight || document.body.scrollHeight;
      parent.postMessage({ type: 'sabelaResize', height: h }, sabelaGridTargetOrigin());
    } catch (_e) {}
  });
}

function sabelaGridOpenDrawer(state, rowIdx, colIdx) {
  state.drawerRow = rowIdx;
  state.drawerCol = colIdx == null ? null : colIdx;
  if (state.renderDrawer) state.renderDrawer();
  sabelaGridCommitUi(state);
}

function sabelaGridCloseDrawer(state) {
  state.drawerRow = null;
  state.drawerCol = null;
  if (state.renderDrawer) state.renderDrawer();
  sabelaGridCommitUi(state);
}

function sabelaGridRenderDrawer(state, host) {
  host.textContent = '';
  const rowIdx = state.drawerRow;
  if (rowIdx == null || rowIdx < 0 || rowIdx >= state.raw.rows.length) {
    sabelaGridNotifyHeight();
    return;
  }
  const posInOrder = state.order.indexOf(rowIdx);
  const drawer = document.createElement('div');
  drawer.className = 'sg-drawer';
  drawer.appendChild(sabelaGridDrawerHead(state, rowIdx, posInOrder));
  const fields = document.createElement('div');
  fields.className = 'sg-d-fields';
  let focusTarget = null;
  state.cols.forEach((col) => {
    const { el, input } = sabelaGridDrawerField(state, rowIdx, col);
    fields.appendChild(el);
    if (state.drawerCol === col.index && input) focusTarget = input;
  });
  drawer.appendChild(fields);
  host.appendChild(drawer);
  if (focusTarget) {
    requestAnimationFrame(() => {
      focusTarget.focus();
      if (focusTarget.scrollIntoView) focusTarget.scrollIntoView({ block: 'nearest' });
    });
  }
  sabelaGridNotifyHeight();
}

function sabelaGridDrawerHead(state, rowIdx, posInOrder) {
  const head = document.createElement('div');
  head.className = 'sg-d-head';
  const title = document.createElement('span');
  title.className = 'sg-d-title';
  title.textContent = `Row ${rowIdx + 1} of ${state.raw.rows.length}`;
  head.appendChild(title);

  const nav = (label, delta, tip) => {
    const b = document.createElement('button');
    b.type = 'button';
    b.className = 'sg-btn';
    b.textContent = label;
    b.title = tip;
    const nextPos = posInOrder >= 0 ? posInOrder + delta : -1;
    b.disabled = nextPos < 0 || nextPos >= state.order.length;
    b.onclick = () => sabelaGridOpenDrawer(state, state.order[nextPos], state.drawerCol);
    head.appendChild(b);
  };
  nav('‹ Prev', -1, 'Previous row');
  nav('Next ›', 1, 'Next row');

  if (state.editable) {
    const dup = document.createElement('button');
    dup.type = 'button';
    dup.className = 'sg-btn';
    dup.textContent = 'Duplicate';
    dup.onclick = () => {
      sabelaGridMutate(state, { op: 'dup', row: rowIdx });
      sabelaGridOpenDrawer(state, rowIdx + 1, state.drawerCol);
    };
    head.appendChild(dup);

    const del = document.createElement('button');
    del.type = 'button';
    del.className = 'sg-btn sg-btn-danger';
    del.textContent = 'Delete';
    del.onclick = () => {
      sabelaGridMutate(state, { op: 'del', row: rowIdx });
      const next = Math.min(rowIdx, state.raw.rows.length - 1);
      if (next >= 0) sabelaGridOpenDrawer(state, next, null);
      else sabelaGridCloseDrawer(state);
    };
    head.appendChild(del);
  }

  const sp = document.createElement('span');
  sp.className = 'sg-spacer';
  head.appendChild(sp);

  const close = document.createElement('button');
  close.type = 'button';
  close.className = 'sg-btn';
  close.textContent = 'Close';
  close.onclick = () => sabelaGridCloseDrawer(state);
  head.appendChild(close);
  return head;
}

function sabelaGridDrawerField(state, rowIdx, col) {
  const val = String(state.raw.rows[rowIdx][col.index] ?? '');
  const wrap = document.createElement('div');
  wrap.className = 'sg-d-field';
  const lbl = document.createElement('div');
  lbl.className = 'sg-d-label';
  const nm = document.createElement('span');
  nm.className = 'sg-d-name';
  nm.textContent = col.name;
  lbl.appendChild(nm);
  const ty = document.createElement('span');
  ty.className = 'sg-d-type';
  ty.textContent = sabelaGridTypeLabel(col);
  lbl.appendChild(ty);
  const sp = document.createElement('span');
  sp.className = 'sg-spacer';
  lbl.appendChild(sp);
  const copy = document.createElement('button');
  copy.type = 'button';
  copy.className = 'sg-btn';
  copy.textContent = 'Copy';
  copy.onclick = () => {
    if (navigator.clipboard) navigator.clipboard.writeText(val).catch(() => {});
    copy.textContent = 'Copied';
    setTimeout(() => {
      copy.textContent = 'Copy';
    }, 900);
  };
  lbl.appendChild(copy);
  wrap.appendChild(lbl);

  if (!state.editable) {
    const pre = document.createElement('pre');
    pre.className = 'sg-d-pre';
    pre.textContent = val === '' ? '—' : val;
    wrap.appendChild(pre);
    return { el: wrap, input: null };
  }
  const input = sabelaGridDrawerEditor(state, rowIdx, col, val, wrap);
  return { el: wrap, input };
}

function sabelaGridDrawerEditor(state, rowIdx, col, val, wrap) {
  const errEl = document.createElement('span');
  errEl.className = 'sg-d-err';
  const commit = (rawNext) => {
    const check = sabelaGridValidateCell(rawNext, col);
    if (!check.ok) {
      errEl.textContent = check.msg;
      return false;
    }
    errEl.textContent = '';
    if (check.value !== String(state.raw.rows[rowIdx][col.index] ?? '')) {
      sabelaGridMutate(state, { op: 'set', row: rowIdx, col: col.index, val: check.value });
    }
    return true;
  };

  const isMaybe = /^Maybe\s+/.test(col.type || '');
  if (col.kind === 'bool' && !isMaybe) {
    const label = document.createElement('label');
    label.className = 'sg-d-bool';
    const cb = document.createElement('input');
    cb.type = 'checkbox';
    cb.checked = val === 'True';
    const txt = document.createElement('span');
    txt.textContent = cb.checked ? 'True' : 'False';
    cb.onchange = () => {
      txt.textContent = cb.checked ? 'True' : 'False';
      commit(cb.checked ? 'True' : 'False');
    };
    label.appendChild(cb);
    label.appendChild(txt);
    wrap.appendChild(label);
    return cb;
  }

  const useArea = col.kind === 'str' || sabelaGridIsMultiline(val);
  const el = document.createElement(useArea ? 'textarea' : 'input');
  el.className = useArea ? 'sg-d-area' : 'sg-d-input';
  el.spellcheck = false;
  el.value = val;
  if (useArea) {
    const lines = val.split('\n').length;
    el.rows = Math.max(3, Math.min(16, lines + 1));
  }
  el.onkeydown = (ev) => {
    if (useArea && ev.key === 'Tab') {
      ev.preventDefault();
      const s = el.selectionStart;
      const e = el.selectionEnd;
      el.value = el.value.slice(0, s) + '  ' + el.value.slice(e);
      el.selectionStart = el.selectionEnd = s + 2;
    } else if ((ev.ctrlKey || ev.metaKey) && ev.key === 'Enter') {
      ev.preventDefault();
      el.classList.toggle('sg-invalid', !commit(el.value));
    } else if (!useArea && ev.key === 'Enter') {
      ev.preventDefault();
      el.classList.toggle('sg-invalid', !commit(el.value));
    }
  };
  el.onblur = () => el.classList.toggle('sg-invalid', !commit(el.value));
  wrap.appendChild(el);
  wrap.appendChild(errEl);
  return el;
}

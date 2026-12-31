// ── Mobile UI: reading/editing states, wrap indent, insertion sheet ──
// Imperative shell around `mobileUpdate` for viewports < 768px (48em).

const MOBILE_MQ = '(max-width: 47.9375em)';
let _mobileState = null;

function isMobileViewport() {
  return window.matchMedia(MOBILE_MQ).matches;
}

function isPublicOrWasmNotebook() {
  return !!(window.__SABELA_WASM_BACKEND__ || window.SABELA_SHARE_SLUG);
}

function getMobileState() {
  if (!_mobileState) _mobileState = initialMobileModel(isPublicOrWasmNotebook());
  return _mobileState;
}

function dispatchMobile(msg) {
  const prev = getMobileState();
  const res = mobileUpdate(prev, msg);
  _mobileState = res.model;
  for (const cmd of res.cmds) runMobileCmd(cmd);
  return _mobileState;
}

function runMobileCmd(cmd) {
  switch (cmd.type) {
    case 'SyncMobileMode':
      syncMobileModeDom();
      break;
    case 'OpenFocusedEditorDom':
      if (typeof openFocusedEditorDom === 'function') openFocusedEditorDom(cmd.cellId);
      break;
    case 'CloseFocusedEditorDom':
      if (typeof closeFocusedEditorDom === 'function') closeFocusedEditorDom(cmd.cellId);
      break;
    case 'ApplySoftWrap':
      syncAllEditorsMobileOpts();
      syncWrapButtonUi();
      break;
    case 'SyncInsertSheet':
      renderMobileInsertSheet(cmd.afterId);
      break;
    case 'SyncWasmSheet':
      syncWasmSheetDom(cmd.open);
      break;
  }
}

function syncMobileModeDom() {
  const st = getMobileState();
  const mobile = isMobileViewport();
  const reading = mobile && st.mode === 'reading';
  const editing = mobile && st.mode === 'editing';
  document.body.classList.toggle('mobile-reading', reading);
  document.body.classList.toggle('mobile-editing', editing);
  const btn = document.getElementById('btn-mobile-edit');
  if (btn) {
    btn.setAttribute('aria-pressed', editing ? 'true' : 'false');
    btn.title = editing ? 'Switch to reading mode' : 'Edit notebook';
    btn.classList.toggle('active', editing);
  }
  syncAllEditorsMobileOpts();
}

// Haskell continuation indent: wrapped visual lines get a hanging indent
// slightly past the line's own indentation so soft wraps never look like
// semantic offside-rule indentation.
function attachHaskellWrapIndent(cm) {
  if (!cm || cm._sabelaWrapHooked) return;
  cm._sabelaWrapHooked = true;
  cm.on('renderLine', (inst, line, elt) => {
    if (!inst.getOption('lineWrapping')) {
      elt.style.textIndent = '';
      elt.style.paddingLeft = '';
      return;
    }
    const baseIndent = CodeMirror.countColumn(line.text, null, inst.getOption('tabSize'));
    const charW = inst.defaultCharWidth() || 8;
    const extraCols = 2;
    const off = (baseIndent + extraCols) * charW;
    elt.style.textIndent = `-${off}px`;
    elt.style.paddingLeft = `${off + 4}px`;
  });
}

function applyMobileEditorOpts(cm, cellId) {
  if (!cm) return;
  attachHaskellWrapIndent(cm);
  const st = getMobileState();
  const mobile = isMobileViewport();
  const isFocused = st.focusedCellId === cellId;
  const reading = mobile && st.mode === 'reading';
  cm.setOption('readOnly', reading ? 'nocursor' : false);
  cm.setOption('lineNumbers', !mobile || isFocused || st.mode === 'editing');
  cm.setOption('lineWrapping', mobile ? st.softWrap : true);
  cm.refresh();
}

function syncAllEditorsMobileOpts() {
  if (typeof editors === 'undefined') return;
  for (const [idStr, cm] of Object.entries(editors)) {
    applyMobileEditorOpts(cm, Number(idStr));
  }
}

function syncWrapButtonUi() {
  const st = getMobileState();
  const btn = document.getElementById('mfe-wrap-btn');
  if (btn) btn.setAttribute('aria-pressed', st.softWrap ? 'true' : 'false');
  document.querySelectorAll('.cell-wrap-btn').forEach((b) => {
    b.textContent = st.softWrap ? 'Disable soft wrap' : 'Enable soft wrap';
  });
}

// Inject a compact mobile header bar into a code cell (`[ ▶ Run ] Haskell [ ⋯ ]`)
// and add "Expand editor" / "Soft wrap" entries to its overflow menu.
function enhanceCodeCellForMobile(div, cell) {
  const box = div.querySelector('.cell-box');
  if (!box || box.querySelector('.cell-mobile-head')) return;
  const head = document.createElement('div');
  head.className = 'cell-mobile-head';
  head.innerHTML =
    `<button type="button" class="cell-mobile-run" data-action="run-cell" aria-label="Run cell">` +
    `<svg class="icon-svg small"><use href="#i-play"/></svg><span>Run</span></button>` +
    `<span class="cell-mobile-lang">${escapeHtml(cell.cellLang || 'Haskell')}</span>` +
    `<span class="spacer"></span>` +
    `<button type="button" class="cell-mobile-expand" data-action="open-focused-editor" aria-label="Expand editor" title="Expand editor">` +
    `<svg class="icon-svg small"><use href="#i-expand"/></svg></button>` +
    `<button type="button" class="cell-mobile-more" data-action="open-cell-mobile-more" aria-label="Cell actions">` +
    `<svg class="icon-svg small"><use href="#i-more"/></svg></button>`;
  box.prepend(head);

  const menu = div.querySelector('.cell-more-menu');
  if (menu && !menu.querySelector('.cell-expand-btn')) {
    const extra = document.createElement('div');
    extra.className = 'cell-more-mobile-items';
    extra.innerHTML =
      `<button class="cell-expand-btn" role="menuitem" data-action="open-focused-editor">Expand editor</button>` +
      `<button class="cell-wrap-btn" role="menuitem" data-action="toggle-mobile-wrap">${getMobileState().softWrap ? 'Disable soft wrap' : 'Enable soft wrap'}</button>` +
      `<button role="menuitem" data-action="ask-ai-cell">Ask AI</button>` +
      (cell.cellLang === 'Haskell'
        ? `<button role="menuitem" data-action="start-extract">Convert to component</button>`
        : '') +
      `<div class="cell-more-sep"></div>`;
    menu.prepend(extra);
  }
}

function openCellMobileMore(cellId) {
  const cell = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (!cell) return;
  const wrap = cell.querySelector('.cell-more-wrap');
  const btn = cell.querySelector('.more-btn');
  if (!wrap || !btn) return;
  const wasOpen = wrap.classList.contains('open');
  document.querySelectorAll('.cell-more-wrap.open').forEach((w) => {
    w.classList.remove('open');
    const b = w.querySelector('.more-btn');
    if (b) b.setAttribute('aria-expanded', 'false');
  });
  if (!wasOpen) {
    wrap.classList.add('open');
    btn.setAttribute('aria-expanded', 'true');
  }
}

// ── Mobile insertion bottom sheet ────────────────────────────────
function renderMobileInsertSheet(afterId) {
  const overlay = document.getElementById('mobile-insert-sheet-overlay');
  const list = document.getElementById('mobile-insert-sheet-list');
  if (!overlay || !list) return;
  if (afterId == null) {
    overlay.style.display = 'none';
    return;
  }
  const kinds = typeof INSERT_KINDS !== 'undefined' ? INSERT_KINDS : [];
  let html = '';
  let group = null;
  for (const k of kinds) {
    if (k.group !== group) {
      group = k.group;
      html += `<div class="mobile-sheet-group">${escapeHtml(group)}</div>`;
    }
    html +=
      `<button type="button" class="mobile-sheet-item" data-action="mobile-insert-kind" ` +
      `data-kind="${escapeHtml(k.id)}" data-after="${afterId}">` +
      `<span class="mobile-sheet-label">${escapeHtml(k.label)}</span>` +
      `<span class="mobile-sheet-hint">${escapeHtml(k.hint)}</span></button>`;
  }
  list.innerHTML = html;
  overlay.style.display = 'flex';
}

function syncWasmSheetDom(open) {
  const overlay = document.getElementById('mobile-wasm-sheet-overlay');
  if (overlay) overlay.style.display = open ? 'flex' : 'none';
}

function initMobileUi() {
  _mobileState = initialMobileModel(isPublicOrWasmNotebook());
  syncMobileModeDom();
  syncWrapButtonUi();

  const mq = window.matchMedia(MOBILE_MQ);
  const handleViewportChange = () => {
    if (!mq.matches && getMobileState().focusedCellId != null) {
      dispatchMobile({ type: 'CloseFocusedEditor' });
    }
    syncMobileModeDom();
  };
  if (mq.addEventListener) mq.addEventListener('change', handleViewportChange);
  else if (mq.addListener) mq.addListener(handleViewportChange);

  // Tapping a code cell editor in mobile editing mode opens the focused editor.
  const nb = document.getElementById('notebook');
  if (nb) {
    nb.addEventListener('click', (e) => {
      if (!isMobileViewport() || getMobileState().mode !== 'editing') return;
      const ed = e.target.closest('.cell.code .cell-editor');
      if (!ed) return;
      const cell = ed.closest('.cell[data-id]');
      if (!cell || getMobileState().focusedCellId != null) return;
      dispatchMobile({ type: 'OpenFocusedEditor', cellId: Number(cell.dataset.id) });
    });
  }
}

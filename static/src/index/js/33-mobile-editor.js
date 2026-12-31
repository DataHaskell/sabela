// ── Mobile focused cell editor & Haskell keyboard accessory ──────
// Temporarily lifts a single code cell's CodeMirror into a full-viewport
// overlay with Undo/Redo/Done, Run/Wrap, visualViewport keyboard tracking,
// and a Haskell symbol accessory bar above the software keyboard.

const HASKELL_ACCESSORY_KEYS = [
  { label: '(', insert: '(' },
  { label: ')', insert: ')' },
  { label: '[', insert: '[' },
  { label: ']', insert: ']' },
  { label: '\\', insert: '\\' },
  { label: '->', insert: ' -> ' },
  { label: '<-', insert: ' <- ' },
  { label: '=', insert: ' = ' },
  { label: '::', insert: ' :: ' },
  { label: '=>', insert: ' => ' },
  { label: '$', insert: ' $ ' },
  { label: '>>=', insert: ' >>= ' },
  { label: '|', insert: ' | ' },
  { label: '⇥', action: 'indent' },
  { label: '⇤', action: 'outdent' },
];

let _mfeCellId = null;
let _mfeOrigParent = null;
let _mfeNextSibling = null;
let _mfeEditorNode = null;
let _mfeSavedScrollTop = 0;
let _mfeVpHandler = null;

function renderHaskellKbdBar() {
  const bar = document.getElementById('mfe-kbd-bar');
  if (!bar || bar.childElementCount > 0) return;
  bar.innerHTML = HASKELL_ACCESSORY_KEYS.map((k, idx) =>
    `<button type="button" class="mfe-kbd-key" data-kbd-idx="${idx}" tabindex="-1">${escapeHtml(k.label)}</button>`
  ).join('');
  // Use pointerdown + preventDefault so tapping a symbol never blurs
  // CodeMirror or dismisses the mobile software keyboard.
  bar.addEventListener('pointerdown', (e) => {
    const btn = e.target.closest('.mfe-kbd-key');
    if (!btn) return;
    e.preventDefault();
    const spec = HASKELL_ACCESSORY_KEYS[Number(btn.dataset.kbdIdx)];
    if (!spec || _mfeCellId == null) return;
    const cm = typeof editors !== 'undefined' ? editors[_mfeCellId] : null;
    if (!cm) return;
    if (spec.action === 'indent') {
      cm.execCommand('indentMore');
    } else if (spec.action === 'outdent') {
      cm.execCommand('indentLess');
    } else if (spec.insert) {
      cm.replaceSelection(spec.insert);
    }
    cm.focus();
  });
}

function syncFocusedEditorViewport() {
  const overlay = document.getElementById('mobile-focused-editor');
  if (!overlay || overlay.style.display === 'none') return;
  const vv = window.visualViewport;
  if (vv) {
    overlay.style.height = `${Math.round(vv.height)}px`;
    overlay.style.top = `${Math.round(vv.offsetTop)}px`;
  } else {
    overlay.style.height = '100dvh';
    overlay.style.top = '0px';
  }
  const cm = _mfeCellId != null && typeof editors !== 'undefined' ? editors[_mfeCellId] : null;
  if (cm) {
    cm.refresh();
    const cur = cm.getCursor();
    cm.scrollIntoView(cur, 48);
  }
}

function openFocusedEditorDom(cellId) {
  if (_mfeCellId === cellId) return;
  if (_mfeCellId != null) closeFocusedEditorDom(_mfeCellId);

  const cellEl = document.querySelector(`.cell[data-id="${cellId}"]`);
  const editorNode = cellEl && cellEl.querySelector('.cell-editor');
  const overlay = document.getElementById('mobile-focused-editor');
  const body = document.getElementById('mfe-body');
  if (!cellEl || !editorNode || !overlay || !body) return;

  const area = document.getElementById('notebook-area');
  _mfeSavedScrollTop = area ? area.scrollTop : 0;
  _mfeCellId = cellId;
  _mfeOrigParent = editorNode.parentNode;
  _mfeNextSibling = editorNode.nextSibling;
  _mfeEditorNode = editorNode;

  const fnEl = document.getElementById('mfe-filename');
  if (fnEl) {
    const title = (typeof notebook !== 'undefined' && notebook && notebook.nbTitle) || 'Sabela';
    fnEl.textContent = title.split('/').pop() || title;
  }
  const langEl = document.getElementById('mfe-lang');
  if (langEl) langEl.textContent = cellEl.classList.contains('python') ? 'Python' : cellEl.classList.contains('lang-r') ? 'R' : 'Haskell';

  renderHaskellKbdBar();
  body.appendChild(editorNode);
  overlay.style.display = 'flex';
  document.body.classList.add('mobile-focused-open');

  const cm = typeof editors !== 'undefined' ? editors[cellId] : null;
  if (cm) {
    applyMobileEditorOpts(cm, cellId);
    syncWrapButtonUi();
  }

  syncFocusedEditorViewport();
  if (window.visualViewport) {
    _mfeVpHandler = () => syncFocusedEditorViewport();
    window.visualViewport.addEventListener('resize', _mfeVpHandler);
    window.visualViewport.addEventListener('scroll', _mfeVpHandler);
  }
  requestAnimationFrame(() => {
    if (cm) {
      cm.refresh();
      cm.focus();
    }
  });
}

function closeFocusedEditorDom() {
  const overlay = document.getElementById('mobile-focused-editor');
  if (_mfeVpHandler && window.visualViewport) {
    window.visualViewport.removeEventListener('resize', _mfeVpHandler);
    window.visualViewport.removeEventListener('scroll', _mfeVpHandler);
    _mfeVpHandler = null;
  }
  const prevId = _mfeCellId;
  if (_mfeEditorNode && _mfeOrigParent) {
    if (_mfeNextSibling && _mfeNextSibling.parentNode === _mfeOrigParent) {
      _mfeOrigParent.insertBefore(_mfeEditorNode, _mfeNextSibling);
    } else {
      _mfeOrigParent.appendChild(_mfeEditorNode);
    }
  }
  _mfeCellId = null;
  _mfeOrigParent = null;
  _mfeNextSibling = null;
  _mfeEditorNode = null;

  if (overlay) {
    overlay.style.display = 'none';
    overlay.style.height = '';
    overlay.style.top = '';
  }
  document.body.classList.remove('mobile-focused-open');

  if (prevId != null && typeof editors !== 'undefined' && editors[prevId]) {
    applyMobileEditorOpts(editors[prevId], prevId);
  }
  const area = document.getElementById('notebook-area');
  if (area) area.scrollTop = _mfeSavedScrollTop;
}

function focusedEditorUndo() {
  const cm = _mfeCellId != null && typeof editors !== 'undefined' ? editors[_mfeCellId] : null;
  if (cm) cm.undo();
}

function focusedEditorRedo() {
  const cm = _mfeCellId != null && typeof editors !== 'undefined' ? editors[_mfeCellId] : null;
  if (cm) cm.redo();
}

function focusedEditorRun() {
  if (_mfeCellId == null) return;
  const cid = _mfeCellId;
  dispatchMobile({ type: 'CloseFocusedEditor' });
  runCell(cid);
}

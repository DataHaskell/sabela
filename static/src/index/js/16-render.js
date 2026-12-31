// ── Render notebook (keyed O(1) reconciliation) ──────────────────
function render(nb) {
  notebook = nb;
  previewOpen = false;
  noteNotebookContent(nb);
  setTimeout(() => typeof refreshDataPane === 'function' && refreshDataPane(), 0);
  setToolbarTitle(nb.nbTitle);
  syncNotebookUrl(nb.nbTitle, false);
  const container = document.getElementById('notebook');

  // Staggered entrance — first render only, so reactive re-renders don't replay it.
  if (!didIntroReveal) {
    didIntroReveal = true;
    container.classList.add('intro');
    setTimeout(() => container.classList.remove('intro'), 1500);
  }

  reconcileNotebookCells(container, nb.nbCells, {
    makeAddRow,
    createCell: (cell, cellNum) =>
      cell.cellType === 'CodeCell'
        ? renderCodeCell({ ...cell, cellLang: cell.cellLang || 'Haskell' }, cellNum)
        : renderProseCell(cell, cellNum),
    patchCell: (el, cell, cellNum) =>
      cell.cellType === 'CodeCell'
        ? patchCodeCell(el, { ...cell, cellLang: cell.cellLang || 'Haskell' }, cellNum)
        : patchProseCell(el, cell, cellNum),
    onRemoveCell: (cellId) => {
      delete editors[cellId];
      if (typeof dispatchWidgetUi === 'function') dispatchWidgetUi({ type: 'CellCleared', cellId });
    },
  });
  setCellCountStatus(nb.nbCells.length);
}

// Matches the `-- compile` / `-- compile: Module.Name` cell directive.
const COMPILE_DIRECTIVE_RE = /^--\s*compile(\s*:.*)?\s*$/;

function isCompiledSource(cell) {
  return (
    cell.cellLang === 'Haskell' &&
    cell.cellSource.split('\n').some((l) => COMPILE_DIRECTIVE_RE.test(l))
  );
}

function patchCodeCell(div, cell, cellNum) {
  const lang = cell.cellLang || 'Haskell';
  const compiled = isCompiledSource(cell);
  div.dataset.num = cellNum;
  const numEl = div.querySelector('.cell-number');
  if (numEl) numEl.textContent = `[${cellNum}]`;
  div.classList.toggle('python', lang === 'Python'); div.classList.toggle('lang-r', lang === 'R');
  div.classList.toggle('dirty', !!cell.cellDirty);
  div.classList.toggle('stale', staleCellIds.has(cell.cellId));
  const hasOutput =
    Array.isArray(cell.cellOutputs) &&
    cell.cellOutputs.some((o) => o.oiOutput && o.oiOutput.trim());
  div.classList.toggle('has-error', !!cell.cellError && !hasOutput);
  div.classList.toggle('compiled', compiled);
  div.classList.toggle('export-hidden', isCellHiddenInExport(cell));
  div.classList.toggle('collapsed', collapsedCells.has(cell.cellId));
  div.classList.toggle('designing', designer.cellId === cell.cellId);

  let cm = editors[cell.cellId];
  if (!cm) {
    const cmWrap = div.querySelector('.CodeMirror');
    if (cmWrap && cmWrap.CodeMirror) {
      cm = cmWrap.CodeMirror;
      editors[cell.cellId] = cm;
    }
  }
  if (!dirtyCells.has(cell.cellId)) {
    if (cm && cm.getValue() !== cell.cellSource) cm.setValue(cell.cellSource);
    const sum = div.querySelector('.cell-summary');
    if (sum) sum.textContent = (cell.cellSource || '').split('\n')[0].trim() || '(empty)';
  }
  const langBtn = div.querySelector('.lang-tag');
  if (langBtn && langBtn.dataset.lang !== lang) {
    langBtn.dataset.lang = lang;
    langBtn.textContent = lang;
    if (cm) cm.setOption('mode', lang === 'Python' ? 'python' : lang === 'R' ? 'r' : 'haskell');
  }
  const foot = div.querySelector('.cell-foot');
  if (foot) {
    const tag = foot.querySelector('.compile-tag');
    if (compiled && !tag) {
      const b = document.createElement('button');
      b.className = 'compile-tag';
      b.dataset.action = 'toggle-cell-compile';
      b.title = 'Compiled to native code (-O2). Click to switch back to interpreted.';
      b.textContent = 'compiled';
      if (langBtn && langBtn.nextSibling) foot.insertBefore(b, langBtn.nextSibling);
      else foot.appendChild(b);
    } else if (!compiled && tag) {
      tag.remove();
    }
  }
  if (!outputsEqual(div._lastOutputs, cell.cellOutputs) || div._lastError !== cell.cellError) {
    updateCellOutput(cell.cellId, cell.cellOutputs || [], cell.cellError || null);
    div._lastOutputs = cell.cellOutputs;
    div._lastError = cell.cellError;
  }
}

function outputsEqual(a, b) {
  if (a === b) return true;
  if (!Array.isArray(a) || !Array.isArray(b) || a.length !== b.length) return false;
  for (let i = 0; i < a.length; i++) {
    if (a[i].oiMime !== b[i].oiMime || a[i].oiOutput !== b[i].oiOutput) return false;
  }
  return true;
}

let _fontsRefreshWired = false;
function scheduleFontsRefresh() {
  if (_fontsRefreshWired || !document.fonts || document.fonts.check("13px 'Nordwand Mono'")) return;
  _fontsRefreshWired = true;
  document.fonts.ready.then(() => {
    for (const cm of Object.values(editors)) {
      if (cm && typeof cm.refresh === 'function') cm.refresh();
    }
  });
}

function renderCodeCell(cell, cellNum) {
  const div = document.createElement('div');
  div.className = 'cell code';
  div.dataset.id = cell.cellId;
  div._lastOutputs = cell.cellOutputs;
  div._lastError = cell.cellError;
  if (cell.cellLang === 'Python') div.classList.add('python'); else if (cell.cellLang === 'R') div.classList.add('lang-r');
  if (cell.cellDirty) div.classList.add('dirty');
  if (staleCellIds.has(cell.cellId)) div.classList.add('stale');
  const hasOutput =
    Array.isArray(cell.cellOutputs) &&
    cell.cellOutputs.some((o) => o.oiOutput && o.oiOutput.trim());
  if (cell.cellError && !hasOutput) div.classList.add('has-error');
  const compiled = isCompiledSource(cell);
  if (compiled) div.classList.add('compiled');
  if (isCellHiddenInExport(cell)) div.classList.add('export-hidden');

  div.dataset.num = cellNum;
  const gutter = document.createElement('div');
  gutter.className = 'cell-gutter';
  gutter.innerHTML =
    `<button class="gutter-run" data-action="run-cell" aria-label="Run cell" title="Run cell (${kbd('shift', 'enter')})"><svg class="icon-svg"><use href="#i-play"/></svg></button>` +
    `<button class="fold-bar in-fold" data-action="toggle-cell-collapse" aria-label="Collapse cell input" title="Collapse input"></button>` +
    `<span class="cell-number" title="Cell id ${cell.cellId}">[${cellNum}]</span>`;
  div.appendChild(gutter);
  if (objectKindOf(cell) === 'chart') {
    div.classList.add('viz');
    if (codeShown.has(cell.cellId)) div.classList.add('show-code');
    div.appendChild(renderVizHead(cell));
  }
  const box = document.createElement('div');
  box.className = 'cell-box';
  div.appendChild(box);
  const foot = document.createElement('div');
  foot.className = 'cell-foot';
  foot.innerHTML =
    `<button class="lang-tag" data-action="show-lang-menu" data-lang="${cell.cellLang}" title="Change cell language">${cell.cellLang}</button>` +
    (compiled
      ? `<button class="compile-tag" data-action="toggle-cell-compile" title="Compiled to native code (-O2). Click to switch back to interpreted.">compiled</button>`
      : '') +
    cacheTagHtml(cell) +
    hideTagHtml(cell);

  const collapsed = collapsedCells.has(cell.cellId);
  if (collapsed) div.classList.add('collapsed');

  const actions = document.createElement('div');
  actions.className = 'cell-actions';
  const moreItems = [
    `<button class="collapse-btn" role="menuitem" data-action="toggle-cell-collapse" aria-expanded="${collapsed ? 'false' : 'true'}">${collapsed ? 'Show code' : 'Hide code'}</button>`,
    `<button class="clear-btn" role="menuitem" data-action="clear-cell-output">Clear output</button>`,
    exportVisBtnHtml(cell),
    cell.cellLang === 'Haskell' && !compiled ? `<button class="compile-mode-btn" role="menuitem" data-action="toggle-cell-compile">Compile natively (-O2)</button>` : '',
    cell.cellLang === 'Haskell' ? `<button class="export-btn" role="menuitem" data-action="export-pipeline">Export pipeline (.hs)</button>` : '',
    `<div class="cell-more-sep"></div><button class="delete-btn" role="menuitem" data-action="delete-cell">Delete cell</button>`,
  ].join('');
  actions.innerHTML =
    `<button class="ask-btn" data-action="ask-ai-cell" aria-label="Ask AI about this cell" title="Ask AI about this cell"><svg class="icon-svg small"><use href="#i-message"/></svg> Ask</button>` +
    (objectKindOf(cell) === 'chart' ? `<button class="design-cell-btn" data-action="open-designer" aria-label="Edit chart" title="Open in the Visualize panel"><svg class="icon-svg small"><use href="#i-edit"/></svg> Edit chart</button>` : '') +
    (cell.cellLang === 'Haskell' ? `<button class="extract-btn" data-action="start-extract" aria-label="Convert to component" title="Extract this cell as a reusable component"><svg class="icon-svg small"><use href="#i-fold"/></svg> Component</button>` : '') +
    `<div class="cell-more-wrap"><button class="more-btn" data-action="toggle-cell-more" aria-label="More cell actions" title="More cell actions" aria-haspopup="true" aria-expanded="false"><svg class="icon-svg small"><use href="#i-more"/></svg></button><div class="cell-more-menu" role="menu">${moreItems}</div></div>`;
  box.appendChild(actions);

  const summary = document.createElement('div');
  summary.className = 'cell-summary';
  summary.textContent = (cell.cellSource || '').split('\n')[0].trim() || '(empty)';
  foot.prepend(summary);

  const editorDiv = document.createElement('div');
  editorDiv.className = 'cell-editor';
  box.appendChild(editorDiv);
  box.appendChild(foot);
  if (typeof enhanceCodeCellForMobile === 'function') enhanceCodeCellForMobile(div, cell);

  const outDiv = renderOutputDiv(cell);
  if (outDiv) {
    div.appendChild(outDiv);
    attachOutputFold(div, cell.cellId);
    attachOutputHandle(div, cell.cellId);
  }
  if (designer.cellId === cell.cellId) div.classList.add('designing');

  requestAnimationFrame(() => {
    if (!div.isConnected) return;
    if (editors[cell.cellId]) delete editors[cell.cellId];
    const cm = CodeMirror(editorDiv, {
      value: cell.cellSource,
      mode: cell.cellLang === 'Python' ? 'python' : cell.cellLang === 'R' ? 'r' : 'haskell',
      theme: cmTheme(),
      lineNumbers: true,
      viewportMargin: 40,
      inputStyle: window.matchMedia('(pointer: coarse)').matches ? 'contenteditable' : 'textarea',
      indentUnit: 2,
      tabSize: 2,
      lineWrapping: true,
      allowDropFileTypes: [],
      gutters: ['CodeMirror-linenumbers', 'warn-gutter', 'error-gutter'],
      extraKeys: {
        'Shift-Enter': () => runCell(cell.cellId),
        'Ctrl-Enter': () => runCell(cell.cellId),
        Tab: (cm) => {
          if (cm.somethingSelected()) {
            cm.indentSelection('add');
          } else {
            const cur = cm.getCursor();
            const lineUpToCursor = cm.getRange({ line: cur.line, ch: 0 }, cur);
            const match = lineUpToCursor.match(
              /[A-Za-z_'][A-Za-z0-9_']*(?:\.[A-Za-z_'][A-Za-z0-9_']*)*\.?$/
            );
            if (match) {
              cm.showHint({
                hint: haskellHint,
                completeSingle: true,
                extraKeys: { Tab: (cm, handle) => handle.pick() },
              });
            } else {
              cm.execCommand('insertSoftTab');
            }
          }
        },
        'Ctrl-Space': (cm) =>
          cm.showHint({
            hint: haskellHint,
            completeSingle: true,
            extraKeys: { Tab: (cm, handle) => handle.pick() },
          }),
        'Ctrl-I': () => lookupWordUnderCursor(),
        'Cmd-I': () => lookupWordUnderCursor(),
        'Ctrl-S': () => saveNotebook(),
        'Cmd-S': () => saveNotebook(),
      },
    });
    cm.on('cursorActivity', updateCursorStatus);
    cm.on('focus', () => {
      document.querySelectorAll('.cell.focused').forEach((c) => c.classList.remove('focused'));
      div.classList.add('focused');
      updateCursorStatus(cm);
      if (typeof designerFollow === 'function') designerFollow(cell.cellId);
    });
    cm.on('change', (_cm, changeObj) => {
      unsavedChanges = true;
      if (changeObj && changeObj.origin !== 'setValue') {
        dirtyCells.add(cell.cellId);
        markCellStale(cell.cellId);
        designerNoteUserEdit(cell.cellId);
        const liveLang = div.classList.contains('python') ? 'Python' : div.classList.contains('lang-r') ? 'R' : 'Haskell';
        syncCellExportVisDom(cell.cellId, hasHideDirective(cm.getValue(), liveLang));
      }
    });
    editors[cell.cellId] = cm;
    if (typeof applyMobileEditorOpts === 'function') applyMobileEditorOpts(cm, cell.cellId);
    cm.on('scroll', () => {
      if (typeof isMobileViewport === 'function' && isMobileViewport() && !cm.getOption('lineWrapping')) return;
      const info = cm.getScrollInfo();
      if (info.top || info.left) cm.scrollTo(0, 0);
    });
    scheduleFontsRefresh();
  });
  return div;
}

function toggleCellCollapse(cellId) {
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (!el) return;
  const btn = el.querySelector('.collapse-btn');
  const next = !collapsedCells.has(cellId);
  if (next) collapsedCells.add(cellId);
  else collapsedCells.delete(cellId);
  el.classList.toggle('collapsed', next);
  if (btn) {
    btn.setAttribute('aria-expanded', next ? 'false' : 'true');
    if (btn.closest('.cell-more-menu')) btn.textContent = next ? 'Show code' : 'Hide code';
    else btn.innerHTML = `<svg class="icon-svg small"><use href="#${next ? 'i-chev-right' : 'i-chev-down'}"/></svg>`;
  }
  if (!next && editors[cellId]) requestAnimationFrame(() => editors[cellId].refresh());
}

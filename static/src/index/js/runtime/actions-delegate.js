// ── TEA Runtime: Delegated DOM action dispatcher ─────────────────
// Single document-level event delegation replacing inline `onclick=`,
// `oninput=`, `onchange=`, and `onkeydown=` attributes in HTML and cell views.

(function initActionDelegation() {
  function cellIdOf(el) {
    if (el.dataset.cellId != null) return Number(el.dataset.cellId);
    const cell = el.closest('.cell[data-id]');
    return cell ? Number(cell.dataset.id) : NaN;
  }

  const CLICK_ACTIONS = {
    'select-side-pane': (el) => selectSidePane(el.dataset.pane),
    'new-file': () => startNewFile(),
    'new-folder': () => startNewFolder(),
    'upload-root': () => startUpload('.'),
    'import-url-root': () => startImportUrl('.'),
    'collapse-dirs': () => collapseAllDirs(),
    'refresh-files': () => refreshFiles(),
    'refresh-data': () => loadDataFiles(),
    'install-component': () => installComponentFromFile(),
    'refresh-components': () => loadComponents(),
    'toggle-sidebar': () => toggleSidebar(),
    'toggle-run-mode': () => toggleRunMode(),
    'open-palette': () => openPalette(),
    'save-notebook': () => saveNotebook(),
    'toggle-dropdown': (el) => toggleDropdown(el),
    'open-theme-picker': () => openThemePicker(),
    'insert-menu-end': (el) => openInsertMenu(el, lastCellId()),
    'add-code-end': () => addCellAtEnd('CodeCell'),
    'add-prose-end': () => addCellAtEnd('ProseCell'),
    'undo-last': () => undoLast(),
    'redo-last': () => redoLast(),
    'open-history-menu': (el) => openHistoryMenu(el),
    'run-all': () => runAll(),
    'restart-kernel': () => restartKernel(),
    'reset-notebook': () => resetNotebook(),
    'interrupt-kernel': () => interruptKernel(),
    'toggle-kernel-log': () => toggleKernelLog(),
    'toggle-panel': (el) => togglePanel(el.dataset.tab),
    'close-panel': () => closePanel(),
    'toggle-bindings': () => toggleBindings(),
    'refresh-bindings': (_el, e) => {
      e.stopPropagation();
      scheduleBindingsRefresh(0);
    },
    'lookup-info': () => lookupInfo(),
    'open-ai-modal': () => openAIModal(),
    'new-chat': () => newChatConversation(),
    'send-chat': () => sendChatMessage(),
    'cancel-chat': () => cancelChat(),
    // Modal actions
    'close-palette': () => closePalette(),
    'close-ai-modal': () => closeAIModal(),
    'submit-ai-modal': () => submitAIModal(),
    'close-shares-modal': () => closeSharesModal(),
    'close-nb-export-modal': () => closeNotebookExportModal(),
    'nb-export-show-all': () => nbExportSetAll(true),
    'nb-export-hide-setup': () => nbExportHideSetup(),
    'nb-export-hide-all': () => nbExportSetAll(false),
    'close-input-modal': () => closeInputModal(null),
    'close-confirm-modal': () => closeConfirmModal(false),
    'close-import-url': () => closeImportUrl(null),
    'close-build-modal': () => closeBuildModal(),
    // Cell & add-row actions
    'run-cell': (el) => runCell(cellIdOf(el)),
    'toggle-cell-collapse': (el) => toggleCellCollapse(cellIdOf(el)),
    'show-lang-menu': (el, e) => showLangMenu(e, cellIdOf(el), el.dataset.lang || 'Haskell'),
    'toggle-cell-compile': (el) => toggleCellCompile(cellIdOf(el)),
    'clear-cell-output': (el) => clearCellOutput(cellIdOf(el)),
    'open-designer': (el) => openDesigner(cellIdOf(el)),
    'ask-ai-cell': (el) => askAiAbout(cellIdOf(el)),
    'start-extract': (el) => startExtract(cellIdOf(el)),
    'export-pipeline': (el) => exportPipeline(cellIdOf(el), 'haskell'),
    'delete-cell': (el) => deleteCell(cellIdOf(el)),
    'edit-prose': (el) => editProse(cellIdOf(el)),
    'open-insert-menu': (el) => openInsertMenu(el, Number(el.dataset.after)),
    'add-cell-code': (el) => addCell(Number(el.dataset.after), 'CodeCell', 'Haskell'),
    'add-cell-prose': (el) => addCell(Number(el.dataset.after), 'ProseCell', 'Haskell'),
    'restart-run-all': () => restartAndRunAll(),
    'hide-epoch-banner': () => hideEpochBanner(),
    'toggle-export-vis': (el) => toggleCellExportVisibility(cellIdOf(el)),
    'clear-cell-cache': (el) => clearCellCache(cellIdOf(el)),
    'accept-edit': (el) => acceptEdit(Number(el.dataset.editId), Number(el.dataset.cellId)),
    'revert-edit': (el) => revertEdit(Number(el.dataset.editId), Number(el.dataset.cellId)),
  };

  document.addEventListener('click', (e) => {
    const backdrop = e.target.closest('[data-backdrop-action]');
    if (backdrop && e.target === backdrop) {
      const fn = CLICK_ACTIONS[backdrop.dataset.backdropAction];
      if (fn) fn(backdrop, e);
      return;
    }
    const target = e.target.closest('[data-action]');
    if (!target) return;
    const fn = CLICK_ACTIONS[target.dataset.action];
    if (fn) fn(target, e);
  });

  document.addEventListener('input', (e) => {
    const act = e.target && e.target.dataset && e.target.dataset.inputAction;
    if (act === 'filter-files') applyFileFilter();
  });

  document.addEventListener('change', (e) => {
    const act = e.target && e.target.dataset && e.target.dataset.changeAction;
    if (act === 'ai-provider-change') onProviderChange();
    else if (act === 'ai-model-change') onModelChange();
  });

  document.addEventListener('keydown', (e) => {
    const act = e.target && e.target.dataset && e.target.dataset.enterAction;
    if (act === 'lookup-info' && e.key === 'Enter') lookupInfo();
  });
})();

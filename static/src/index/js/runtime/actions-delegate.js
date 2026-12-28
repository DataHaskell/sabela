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
    'toggle-show-all-files': () => toggleShowAllFiles(),
    'refresh-data': () => loadDataFiles(),
    'install-component': () => installComponentFromFile(),
    'refresh-components': () => loadComponents(),
    'toggle-sidebar': () => toggleSidebar(),
    'toggle-focus-mode': () => toggleFocusMode(),
    'toggle-wide-notebook': () => toggleWideNotebook(),
    'set-doc-view': (el) => setDocumentView(el.dataset.view),
    'dismiss-view-tip': () => dismissViewTip(),
    'close-mobile-drawers': () => closeMobileDrawers(),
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
    'toggle-cell-more': (el, e) => {
      e.stopPropagation();
      const wrap = el.closest('.cell-more-wrap');
      const wasOpen = wrap && wrap.classList.contains('open');
      document.querySelectorAll('.cell-more-wrap.open').forEach((w) => {
        w.classList.remove('open');
        const b = w.querySelector('.more-btn');
        if (b) b.setAttribute('aria-expanded', 'false');
      });
      if (wrap && !wasOpen) {
        wrap.classList.add('open');
        el.setAttribute('aria-expanded', 'true');
      }
    },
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
    // Mobile UX actions
    'toggle-mobile-edit': () => dispatchMobile({ type: 'ToggleMode' }),
    'toggle-wasm-sheet': () => dispatchMobile({ type: 'ToggleWasmSheet' }),
    'close-wasm-sheet': () => dispatchMobile({ type: 'ToggleWasmSheet', open: false }),
    'open-mobile-insert-sheet': (el) =>
      dispatchMobile({ type: 'OpenInsertSheet', afterId: Number(el.dataset.after) }),
    'close-mobile-insert-sheet': () => dispatchMobile({ type: 'CloseInsertSheet' }),
    'mobile-insert-kind': (el) => {
      const kind = el.dataset.kind;
      const after = Number(el.dataset.after);
      dispatchMobile({ type: 'CloseInsertSheet' });
      insertKind(kind, after);
    },
    'open-focused-editor': (el) =>
      dispatchMobile({ type: 'OpenFocusedEditor', cellId: cellIdOf(el) }),
    'close-focused-editor': () => dispatchMobile({ type: 'CloseFocusedEditor' }),
    'open-cell-mobile-more': (el, e) => {
      e.stopPropagation();
      openCellMobileMore(cellIdOf(el));
    },
    'toggle-mobile-wrap': () => dispatchMobile({ type: 'ToggleSoftWrap' }),
    'mfe-undo': () => focusedEditorUndo(),
    'mfe-redo': () => focusedEditorRedo(),
    'mfe-run': () => focusedEditorRun(),
    'mfe-more': () => {
      if (_mfeCellId != null) {
        const cid = _mfeCellId;
        dispatchMobile({ type: 'CloseFocusedEditor' });
        openCellMobileMore(cid);
      }
    },
  };

  document.addEventListener('click', (e) => {
    if (!e.target.closest('.cell-more-wrap') || e.target.closest('.cell-more-menu button')) {
      document.querySelectorAll('.cell-more-wrap.open').forEach((w) => {
        w.classList.remove('open');
        const b = w.querySelector('.more-btn');
        if (b) b.setAttribute('aria-expanded', 'false');
      });
    }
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

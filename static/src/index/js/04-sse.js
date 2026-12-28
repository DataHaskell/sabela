// ── SSE ──────────────────────────────────────────────────────────
function connectSSE() {
  if (evtSource) evtSource.close();
  evtSource = new EventSource('/api/events');
  evtSource.onopen = () => {
    const dot = document.getElementById('sse-dot');
    if (dot) dot.classList.add('connected');
    if (typeof setSseConnected === 'function') setSseConnected(true);
  };
  evtSource.onerror = () => {
    const dot = document.getElementById('sse-dot');
    if (dot) dot.classList.remove('connected');
    if (typeof setSseConnected === 'function') setSseConnected(false);
  };
  evtSource.onmessage = (e) => {
    try {
      handleSSE(JSON.parse(e.data));
    } catch (err) {
      console.error('SSE parse error:', err);
    }
  };
}

function handleSSE(ev) {
  switch (ev.type) {
    case 'cellUpdating':
      if (!(typeof isWidgetTickActive === 'function' && isWidgetTickActive())) {
        setCellRunning(ev.cellId, true);
        if (typeof noteCellRunStart === 'function') noteCellRunStart(ev.cellId);
      }
      clearPartialOutput(ev.cellId);
      break;
    case 'cellCompiling': {
      hideEpochBanner();
      setCellRunning(ev.cellId, true);
      if (typeof noteCellRunStart === 'function') noteCellRunStart(ev.cellId);
      clearPartialOutput(ev.cellId);
      const cEl = document.querySelector(`.cell[data-id="${ev.cellId}"]`);
      if (cEl) cEl.classList.add('compiling');
      setStatus(`Compiling cell ${ev.cellId}...`, 'compiling');
      break;
    }
    case 'cellCache':
      cacheStatus[ev.cellId] = { status: ev.status, detail: ev.detail };
      updateCacheTag(ev.cellId);
      break;
    case 'cellPartialOutput':
      appendPartialOutput(ev.cellId, ev.line);
      break;
    case 'cellResult':
      hideEpochBanner();
      setCellRunning(ev.cellId, false);
      updateCellOutput(ev.cellId, ev.outputs || [], ev.error);
      if (typeof noteCellRunDone === 'function') noteCellRunDone(ev.cellId, !!ev.error);
      noteQuietRun(ev.cellId, ev.outputs || [], ev.error);
      if (ev.errors && ev.errors.length) applyErrorMarkers(ev.cellId, ev.errors);
      else clearErrorMarkers(ev.cellId);
      if (ev.warnings && ev.warnings.length) applyWarningMarkers(ev.cellId, ev.warnings);
      else clearWarningMarkers(ev.cellId);
      if (!(typeof isWidgetTickActive === 'function' && isWidgetTickActive())) {
        pulseCell(ev.cellId);
      }
      if (typeof designerOnKernelProgress === 'function') designerOnKernelProgress();
      break;
    case 'widget':
      // Kernel→browser widget sync: forward the new value into the cell's
      // output iframe(s) so the control reflects it without a full re-render.
      document
        .querySelectorAll(`.cell[data-id="${ev.cellId}"] .cell-output iframe`)
        .forEach((f) => {
          try {
            const isOpaque =
              f.hasAttribute('sandbox') &&
              !/\ballow-same-origin\b/.test(f.getAttribute('sandbox') || '');
            f.contentWindow.postMessage(
              { type: 'widgetUpdate', name: ev.name, value: ev.value },
              isOpaque ? '*' : window.location.origin
            );
          } catch (_e) {
            /* cross-origin or not ready; ignore */
          }
        });
      break;
    case 'executionDone':
      if (activeTab === 'design' && typeof designerRefreshSources === 'function')
        designerRefreshSources();
      if (typeof designerOnKernelProgress === 'function') designerOnKernelProgress();
      scheduleBindingsRefresh();
      setStatus('Done', '');
      document
        .querySelectorAll('.cell.code.running')
        .forEach((el) => el.classList.remove('running'));
      updateStopButton();
      break;
    case 'sessionStatus': {
      recordKernelEvent('status', ev.message);
      const building = ev.state === 'starting' || ev.state === 'installing';
      setStatus(ev.message, building ? 'compiling' : 'running');
      if (building) {
        openBuildModal('Building…');
      } else if (ev.state === 'ready') {
        hideCrashBanner();
        finishBuildModal('Build succeeded', 'ok');
        bannersAfterRestart();
        setStatus('Done', '');
        scheduleBindingsRefresh();
        if (typeof designerOnKernelProgress === 'function') designerOnKernelProgress();
      } else if (ev.state === 'crashed') {
        if (buildRunning && !buildErrorSticky) cancelBuildModal();
        if (typeof setLastRunFailed === 'function') setLastRunFailed(true);
        setStatus('Session crashed', 'error');
        showCrashBanner();
      } else if (ev.state === 'reset') {
        if (buildRunning && !buildErrorSticky) cancelBuildModal();
      }
      break;
    }
    case 'kernelError':
      showKernelError(ev);
      break;
    case 'componentsOff':
      showComponentsOff(ev.module, ev.message);
      break;
    case 'componentSaveUndone':
      showComponentSaveUndone(ev.module, ev.message);
      break;
    case 'notebookState':
      applyNotebookState(ev.epoch, ev.staleIds);
      break;
    case 'runMode':
      applyRunMode(ev.mode);
      break;
    case 'installLog':
      appendBuildLog(ev.line);
      break;
    // Chat events
    case 'chatTextDelta':
      appendChatTextDelta(ev.text);
      break;
    case 'chatToolCall':
      showChatToolCall(ev.toolCallId, ev.tool, ev.input);
      break;
    case 'chatToolResult':
      showChatToolResult(ev.toolCallId, ev.result);
      break;
    case 'chatEditProposed':
      showChatEditProposal(ev.editId, ev.cellId, ev.oldSource, ev.newSource);
      break;
    case 'chatDone':
      finishChatTurn();
      break;
    case 'chatCancelled':
      finishChatTurn('Cancelled');
      break;
    case 'chatError':
      showChatError(ev.message);
      finishChatTurn();
      break;
    case 'kernelSnapshot':
      applyKernelStatus(ev.status);
      break;
    case 'notebookSpine':
      if (Array.isArray(ev.cells)) {
        notebook = mergeNotebookSpine(notebook, ev.title, ev.cells);
        if (previewOpen) noteNotebookContent(notebook);
        else render(notebook);
        updateChatContext();
      }
      break;
    case 'notebookChanged':
      // Fired when cells are inserted, deleted, reordered, or edited outside
      // the reactive execute path (AI mutations, accepted proposals, etc).
      if (ev.notebook) {
        notebook = ev.notebook;
        // While a file is shown over the notebook it is kept up to date but
        // not drawn, so the file being read is not pulled away.
        if (previewOpen) noteNotebookContent(notebook);
        else render(notebook);
        updateChatContext();
      }
      break;
    case 'chatUsageUpdate':
      recordTurnUsage(ev.turnId, ev.usage);
      break;
  }
}

let sessionUsage = { inputTokens: 0, outputTokens: 0, cacheReadInputTokens: 0, turns: 0 };
let lastTurnUsage = null;

function recordTurnUsage(turnId, usage) {
  if (!usage) return;
  lastTurnUsage = usage;
  sessionUsage.inputTokens += usage.inputTokens || 0;
  sessionUsage.outputTokens += usage.outputTokens || 0;
  sessionUsage.cacheReadInputTokens += usage.cacheReadInputTokens || 0;
  sessionUsage.turns += 1;
  renderUsageBadge();
}

function formatK(n) {
  if (n == null) return '0';
  if (n < 1000) return String(n);
  return (n / 1000).toFixed(n >= 10000 ? 0 : 1) + 'k';
}

function renderUsageBadge() {
  const el = document.getElementById('chat-usage');
  if (!el) return;
  if (sessionUsage.turns === 0) {
    el.textContent = '';
    el.removeAttribute('title');
    return;
  }
  const s = sessionUsage;
  const lu = lastTurnUsage || {};
  const line1 =
    'in ' +
    formatK(s.inputTokens) +
    (s.cacheReadInputTokens > 0 ? ' (' + formatK(s.cacheReadInputTokens) + ' cache)' : '') +
    ' / out ' +
    formatK(s.outputTokens);
  el.textContent = line1;
  el.title = [
    'Session: ' + s.turns + ' turn(s)',
    '  input ' + s.inputTokens + ' (cache-read ' + s.cacheReadInputTokens + ')',
    '  output ' + s.outputTokens,
    'Last turn:',
    '  iterations ' + (lu.iterations || 0) + ', tool calls ' + (lu.toolCalls || 0),
    '  wall ' + (lu.wallTimeMs || 0) + ' ms',
    '  input ' + (lu.inputTokens || 0) + ', output ' + (lu.outputTokens || 0),
    '  cache read ' +
      (lu.cacheReadInputTokens || 0) +
      ', write ' +
      (lu.cacheCreationInputTokens || 0),
  ].join('\n');
  el.classList.add('recent');
  setTimeout(() => el.classList.remove('recent'), 2500);
}

function resetSessionUsage() {
  sessionUsage = { inputTokens: 0, outputTokens: 0, cacheReadInputTokens: 0, turns: 0 };
  lastTurnUsage = null;
  renderUsageBadge();
}

function setCellRunning(cellId, running) {
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (!el) return;
  if (running) {
    el.classList.add('running');
    setStatus(`Running cell ${cellId}...`, 'running');
  } else {
    el.classList.remove('running');
    el.classList.remove('compiling');
  }
  updateStopButton();
}

// Keep stop button in flex flow so toggling it never wraps the toolbar.
function updateStopButton() {
  const btn = document.getElementById('btn-stop');
  if (!btn) return;
  const running = !!document.querySelector('.cell.running');
  btn.classList.toggle('is-hidden', !running);
  btn.setAttribute('aria-hidden', String(!running));
  btn.tabIndex = running ? 0 : -1;
}

// The "respond" ripple: replay it cleanly even if a cell re-fires mid-animation.
function pulseCell(cellId) {
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (!el) return;
  el.classList.remove('responding');
  requestAnimationFrame(() => requestAnimationFrame(() => {
    if (!el.isConnected) return;
    el.classList.add('responding');
    el.addEventListener('animationend', () => el.classList.remove('responding'), { once: true });
  }));
}

// Reconstructs full Notebook from lightweight CellSpine[] preserving live outputs.
function mergeNotebookSpine(prev, title, spines) {
  const prevById = new Map(((prev && prev.nbCells) || []).map((c) => [c.cellId, c]));
  const nbCells = spines.map((s) => {
    const old = prevById.get(s.csId);
    const keepOut = s.csHasOutputs && old;
    return {
      cellId: s.csId,
      cellType: s.csType,
      cellLang: s.csLang,
      cellSource: s.csSource,
      cellDirty: s.csDirty,
      cellOutputs: keepOut ? old.cellOutputs || [] : [],
      cellError: keepOut ? old.cellError || null : null,
    };
  });
  return { nbTitle: title || (prev && prev.nbTitle) || 'Untitled', nbCells };
}

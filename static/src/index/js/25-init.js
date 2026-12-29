// ── Init ─────────────────────────────────────────────────────────

let _loadNotebookSeq = 0;

function resetNotebookView() {
  const container = document.getElementById('notebook');
  if (container && typeof reconcileNotebookCells === 'function') {
    reconcileNotebookCells(container, [], {
      makeAddRow,
      createCell: () => document.createElement('div'),
      patchCell: () => {},
      onRemoveCell: (cid) => {
        delete editors[cid];
        dirtyCells.delete(cid);
        if (typeof clearWidgetTimersForCell === 'function') clearWidgetTimersForCell(cid);
      },
    });
  }
  dirtyCells.clear();
  if (typeof collapsedCells !== 'undefined') collapsedCells.clear();
  if (typeof collapsedOutputs !== 'undefined') collapsedOutputs.clear();
  if (typeof cacheStatus !== 'undefined') {
    for (const k of Object.keys(cacheStatus)) delete cacheStatus[k];
  }
  if (typeof vizSpecs !== 'undefined') vizSpecs.clear();
  if (typeof dispatchWidgetUi === 'function') dispatchWidgetUi({ type: 'NotebookReset' });
}

// Load a notebook by work-dir-relative path, replacing the current one.
async function loadNotebookPath(path, opts) {
  const seq = ++_loadNotebookSeq;
  try {
    setStatus('Opening ' + path + '...', 'running');
    const nb = await api('POST', 'load', { lrPath: path });
    if (seq !== _loadNotebookSeq) return;
    resetNotebookView();
    if (typeof dispatchMobile === 'function') {
      dispatchMobile({ type: 'NotebookLoaded', isPublic: isPublicOrWasmNotebook() });
    }
    noteNotebookLoaded(nb);
    syncNotebookUrl(nb.nbTitle, Boolean(opts && opts.push));
    render(nb);
    setStatus('Opened ' + path, '');
    refreshFiles();
  } catch (e) {
    if (seq === _loadNotebookSeq) setStatus('Open failed: ' + e.message, 'error');
  }
}

// Fork hand-off from the gallery. `?open=<file>` opens a linked or forked
// notebook; the `sabela_fork=<slug>` cookie is the post-sign-in resume.
async function openForkTarget(openPath, currentNb) {
  if (openPath) {
    if (!currentNb || currentNb.nbTitle !== openPath) {
      await loadNotebookPath(openPath);
    }
    return;
  }
  let cookieStr = '';
  try {
    cookieStr = document.cookie || '';
  } catch (_e) {
    return;
  }
  const m = cookieStr.match(/(?:^|;\s*)sabela_fork=([^;]+)/);
  if (!m) return;
  try {
    document.cookie = 'sabela_fork=; Path=/; Max-Age=0; SameSite=Lax';
  } catch (_e) {}
  try {
    const r = await fetch('/_hub/fork/' + encodeURIComponent(decodeURIComponent(m[1])), {
      method: 'POST',
      headers: { Accept: 'application/json' },
    });
    if (!r.ok) return;
    const data = await r.json();
    if (data && data.notebook) await loadNotebookPath(data.notebook);
  } catch (e) {}
}

window.addEventListener('popstate', () => {
  const target = new URLSearchParams(location.search).get('open');
  if (target && (!notebook || notebook.nbTitle !== target)) {
    loadNotebookPath(target);
  }
});

(async () => {
  const initialOpen = new URLSearchParams(location.search).get('open');
  connectSSE();
  refreshFiles();
  loadExamples();
  let currentNb = null;
  try {
    currentNb = await api('GET', 'notebook');
    if (!initialOpen || currentNb.nbTitle === initialOpen) {
      render(currentNb);
    }
  } catch (e) {
    setStatus('Could not connect to server', 'error');
  }
  await openForkTarget(initialOpen, currentNb);
  const isLargeDesktop = window.matchMedia('(min-width: 80em)').matches;
  const isNarrow = window.matchMedia('(max-width: 56.25em)').matches;
  let savedRight = null;
  try {
    savedRight = localStorage.getItem('sabela-right-panel');
  } catch (_e) {}
  if (!isNarrow) {
    if (savedRight && savedRight !== 'closed') togglePanel(savedRight);
    else if (savedRight == null && isLargeDesktop) togglePanel('examples');
  }
})();
installNotebookDropTargets();
installOsFileDrop();
// Wrapped lines keep their height when a side panel opens or closes, since
// CodeMirror only re-measures on a window resize; re-measure on the column's.
if (window.ResizeObserver) {
  let refreshTimer = null;
  new ResizeObserver(() => {
    clearTimeout(refreshTimer);
    refreshTimer = setTimeout(() => {
      for (const id in editors) {
        try {
          editors[id].refresh();
        } catch (_e) {}
      }
    }, 120);
  }).observe(document.getElementById('notebook-area'));
}
try {
  const isMobile = window.matchMedia('(max-width: 47.9375em)').matches;
  if (isMobile || localStorage.getItem('sabela-sidebar') === 'closed') toggleSidebar(false);
} catch (_e) {}
if (typeof initWorkspaceLayout === 'function') initWorkspaceLayout();
if (typeof initMobileUi === 'function') initMobileUi();

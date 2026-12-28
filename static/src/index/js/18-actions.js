// ── Actions ──────────────────────────────────────────────────────
function editorForCell(cellId) {
  const cellEl = document.querySelector(`.cell[data-id="${cellId}"] .CodeMirror`);
  if (cellEl && cellEl.CodeMirror) {
    editors[cellId] = cellEl.CodeMirror;
    return cellEl.CodeMirror;
  }
  const cached = editors[cellId];
  if (cached && (!cached.getWrapperElement || cached.getWrapperElement().isConnected)) {
    return cached;
  }
  return null;
}

async function runCell(cellId) {
  const cm = editorForCell(cellId);
  if (cm) {
    const src = cm.getValue();
    try {
      await api('PUT', `cell/${cellId}`, { ucSource: src });
      if (cm.getValue() === src) dirtyCells.delete(cellId);
    } catch (e) {
      console.error('Failed to update cell source before run:', e);
      setStatus('Cell update failed: ' + e.message, 'error');
      return;
    }
  }
  api('POST', `run/${cellId}`).catch((e) => {
    console.error(e);
    setStatus('Run failed: ' + e.message, 'error');
  });
}

async function toggleRunMode() {
  const next = runMode === 'deferred' ? 'reactive' : 'deferred';
  try {
    const res = await api('PUT', 'mode', { mode: next });
    applyRunMode(res.mode);
    if (next === 'reactive') setStatus('Reactive: draining stale cells...', 'running');
  } catch (e) {
    console.error(e);
  }
}

function collectDirtyDrafts() {
  const drafts = [];
  for (const id of Array.from(dirtyCells)) {
    const cm = editorForCell(id);
    if (cm) drafts.push({ deCellId: id, deSource: cm.getValue() });
  }
  return drafts;
}

function clearSentDrafts(drafts) {
  for (const d of drafts || []) {
    const cm = editorForCell(d.deCellId);
    if (cm && cm.getValue() === d.deSource) dirtyCells.delete(d.deCellId);
  }
}

async function runAll() {
  const drafts = collectDirtyDrafts();
  const body = drafts.length ? { dbDrafts: drafts } : undefined;
  setStatus('Running all cells...', 'running');
  try {
    await api('POST', 'run-all', body);
    clearSentDrafts(drafts);
  } catch (e) {
    console.error(e);
    setStatus('Run all failed: ' + e.message, 'error');
  }
}

// Restart and clear outputs.
async function resetNotebook() {
  if (typeof dispatchWidgetUi === 'function') dispatchWidgetUi({ type: 'NotebookReset' });
  api('POST', 'reset').then(render).catch(console.error);
}

// Flush dirty editor drafts in one batch or for explicit callers.
async function flushDrafts() {
  const drafts = collectDirtyDrafts();
  return drafts.length ? { dbDrafts: drafts } : undefined;
}

async function restartAndRunAll() {
  hideCrashBanner();
  hideEpochBanner();
  setStatus('Restarting and running all...', 'running');
  const drafts = collectDirtyDrafts();
  const body = drafts.length ? { dbDrafts: drafts } : undefined;
  try {
    await api('POST', 'restart-run-all', body);
    clearSentDrafts(drafts);
  } catch (e) {
    console.error(e);
    setStatus('Restart failed: ' + e.message, 'error');
  }
}

async function interruptKernel() {
  setStatus('Interrupting…', 'running');
  await api('POST', 'interrupt').catch(console.error);
}

// Respawn and run nothing, so restarting because a cell hangs does not
// immediately re-run the hanging cell.
async function restartKernel() {
  hideCrashBanner();
  setStatus('Restarting kernel...', 'running');
  await api('POST', 'restart-kernel').catch(console.error);
}

function showCrashBanner() {
  let banner = document.getElementById('crash-banner');
  if (!banner) {
    banner = document.createElement('div');
    banner.id = 'crash-banner';
    banner.className = 'notebook-banner';
    banner.style.cursor = 'pointer';
    banner.textContent = 'Kernel crashed — click to restart';
    banner.onclick = restartKernel;
    document.body.prepend(banner);
  }
  banner.style.display = 'block';
}

function hideCrashBanner() {
  const banner = document.getElementById('crash-banner');
  if (banner) banner.style.display = 'none';
}

// The notebook toolbar's "+ Code" / "+ Markdown": append after the last cell.
function addCellAtEnd(type) {
  const cells = notebook ? notebook.nbCells : [];
  const last = cells.length ? cells[cells.length - 1].cellId : -1;
  return addCell(last, type, 'Haskell');
}

// Returns the new cell's id, so a caller inserting several in a row can
// thread each one after the last.
async function addCell(afterId, type, lang, source) {
  const l = lang || 'Haskell';
  const created = await api('POST', 'cell', {
    icAfter: afterId,
    icType: type,
    icLang: l,
    icSource: source !== undefined ? source : type === 'CodeCell' ? '' : 'New text',
  });
  if (notebook && Array.isArray(notebook.nbCells)) {
    const exists = notebook.nbCells.some((c) => c.cellId === created.cellId);
    if (!exists) {
      const next = notebook.nbCells.slice();
      if (afterId === -1) next.unshift(created);
      else {
        const idx = next.findIndex((c) => c.cellId === afterId);
        if (idx >= 0) next.splice(idx + 1, 0, created);
        else next.push(created);
      }
      render({ ...notebook, nbCells: next });
    }
  }
  return created.cellId;
}

async function clearCellOutput(cellId) {
  if (typeof dispatchWidgetUi === 'function') dispatchWidgetUi({ type: 'CellCleared', cellId });
  api('POST', `clear/${cellId}`).catch(console.error);
}

// ── Persistent cell cache (`-- cache: persist`) ──
const CACHE_DIRECTIVE_RE = /^\s*--\s*cache:\s*persist\b/m;

function cacheTagLabel(cellId) {
  const st = cacheStatus[cellId];
  if (!st) return 'cache';
  if (st.status === 'hit') return 'cached';
  if (st.status === 'stored') return 'cache stored';
  return 'not cached';
}

function cacheTagTitle(cellId) {
  const st = cacheStatus[cellId];
  const what = st
    ? st.detail
    : 'Values this cell binds are stored on disk and restored on replays.';
  return `${what}\nClick to clear this cell's cache entry.`;
}

function cacheTagHtml(cell) {
  if (!CACHE_DIRECTIVE_RE.test(cell.cellSource || '')) return '';
  const st = cacheStatus[cell.cellId];
  const cls = st ? ` cache-${st.status}` : '';
  return `<button class="cache-tag${cls}" data-action="clear-cell-cache" data-cell-id="${cell.cellId}" title="${escapeHtml(cacheTagTitle(cell.cellId)).replace(/"/g, '&quot;')}">${cacheTagLabel(cell.cellId)}</button>`;
}

// Refresh one cell's tag in place: a cellResult re-renders the output, not the foot.
function updateCacheTag(cellId) {
  const tag = document.querySelector(`.cell[data-id="${cellId}"] .cache-tag`);
  if (!tag) return;
  const st = cacheStatus[cellId];
  tag.className = 'cache-tag' + (st ? ` cache-${st.status}` : '');
  tag.textContent = cacheTagLabel(cellId);
  tag.title = cacheTagTitle(cellId);
}

async function clearCellCache(cellId) {
  try {
    const n = await api('POST', `cache/clear?cell=${cellId}`);
    delete cacheStatus[cellId];
    updateCacheTag(cellId);
    setStatus(n ? "Cleared the cell's cache entry" : 'Nothing cached for this cell', '');
  } catch (e) {
    console.error(e);
  }
}

async function clearNotebookCache() {
  try {
    const n = await api('POST', 'cache/clear');
    for (const k of Object.keys(cacheStatus)) delete cacheStatus[k];
    document.querySelectorAll('.cache-tag').forEach((t) => {
      t.className = 'cache-tag';
      t.textContent = 'cache';
    });
    setStatus(`Cleared ${n} cache entr${n === 1 ? 'y' : 'ies'}`, '');
  } catch (e) {
    console.error(e);
  }
}

function replaceCellInNotebook(updated) {
  if (!updated || !notebook || !Array.isArray(notebook.nbCells)) return;
  dirtyCells.delete(updated.cellId);
  render({
    ...notebook,
    nbCells: notebook.nbCells.map((c) => (c.cellId === updated.cellId ? updated : c)),
  });
}

// The `-- compile` directive in the cell text is the single source of truth;
// this button is sugar over an ordinary edit (insert/remove the line).
async function toggleCellCompile(cellId) {
  const cm = editors[cellId];
  if (!cm) return;
  const lines = cm.getValue().split('\n');
  let next;
  if (lines.some((l) => COMPILE_DIRECTIVE_RE.test(l))) {
    next = lines.filter((l) => !COMPILE_DIRECTIVE_RE.test(l)).join('\n');
  } else {
    let at = 0;
    while (at < lines.length && /^--\s*cabal:/.test(lines[at])) at++;
    lines.splice(at, 0, '-- compile');
    next = lines.join('\n');
  }
  const updated = await api('PUT', `cell/${cellId}`, { ucSource: next }).catch(() => null);
  if (updated) replaceCellInNotebook(updated);
  api('POST', `run/${cellId}`).catch(console.error);
}

async function deleteCell(cellId) {
  const nb = await api('DELETE', `cell/${cellId}`);
  delete editors[cellId];
  render(nb);
}

function editProse(cellId) {
  if (document.body.classList.contains('view-dashboard')) return;
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (!el) return;
  el.classList.add('editing');
  const ta = el.querySelector('.prose-edit');
  if (!ta) return;
  ta.style.height = 'auto';
  ta.style.height = Math.max(80, ta.scrollHeight) + 'px';
  ta.focus();
}

async function setCellLang(cellId, lang) {
  const cell = await api('PUT', `cell/${cellId}/lang`, lang);
  replaceCellInNotebook(cell);
}

async function finishEditProse(cellId, textarea) {
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (!el) return;
  const text = textarea.value;
  el.classList.remove('editing');
  await api('PUT', `cell/${cellId}`, { ucSource: text });
  el._proseSource = text;
  const prose = el.querySelector('.prose-rendered');
  if (prose) {
    prose.innerHTML = renderProseHTML(text);
    renderMath(prose);
  }
}

// ── Platform-aware keyboard shortcut hints ──────────────────────
const IS_MAC = /Mac|iPhone|iPad|iPod/.test(navigator.platform || navigator.userAgent || '');
function kbd(...parts) {
  // Mac joins symbols without separator (⌘⇧K); others use Ctrl+Shift+K.
  if (IS_MAC) {
    return parts
      .map((p) => (p === 'mod' ? '⌘' : p === 'shift' ? '⇧' : p === 'enter' ? '↵' : p.toUpperCase()))
      .join('');
  }
  return parts
    .map((p) =>
      p === 'mod' ? 'Ctrl' : p === 'shift' ? 'Shift' : p === 'enter' ? 'Enter' : p.toUpperCase()
    )
    .join('+');
}

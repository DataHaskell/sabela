// ── Actions ──────────────────────────────────────────────────────
async function runCell(cellId) {
  if (editors[cellId])
    await api('PUT', `cell/${cellId}`, { ucSource: editors[cellId].getValue() }).catch(() => {});
  api('POST', `run/${cellId}`).catch(console.error);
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

async function runAll() {
  // Save all editor content without triggering execution
  for (const [id, cm] of Object.entries(editors))
    await api('PUT', `cell/${parseInt(id)}/source`, { ucSource: cm.getValue() }).catch(() => {});
  api('POST', 'run-all').catch(console.error);
  setStatus('Running all cells...', 'running');
}

// Restart and clear outputs.
async function resetNotebook() {
  api('POST', 'reset').then(render).catch(console.error);
}

// Flush editor drafts so a restart that runs cells runs what is on screen.
async function flushDrafts() {
  for (const [id, cm] of Object.entries(editors))
    await api('PUT', `cell/${parseInt(id)}/source`, { ucSource: cm.getValue() }).catch(() => {});
}

async function restartAndRunAll() {
  hideCrashBanner();
  hideEpochBanner();
  setStatus('Restarting and running all...', 'running');
  await flushDrafts();
  await api('POST', 'restart-run-all').catch(console.error);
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
  const nb = await api('GET', 'notebook');
  render(nb);
  return created.cellId;
}

async function clearCellOutput(cellId) {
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
  return `<button class="cache-tag${cls}" onclick="clearCellCache(${cell.cellId})" title="${escapeHtml(cacheTagTitle(cell.cellId)).replace(/"/g, '&quot;')}">${cacheTagLabel(cell.cellId)}</button>`;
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
  await api('PUT', `cell/${cellId}`, { ucSource: next }).catch(() => {});
  const nb = await api('GET', 'notebook');
  render(nb);
  api('POST', `run/${cellId}`).catch(console.error);
}

async function deleteCell(cellId) {
  const nb = await api('DELETE', `cell/${cellId}`);
  delete editors[cellId];
  render(nb);
}

function editProse(cellId) {
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  el.classList.add('editing');
  const ta = el.querySelector('.prose-edit');
  ta.style.height = 'auto';
  ta.style.height = Math.max(80, ta.scrollHeight) + 'px';
  ta.focus();
}

async function setCellLang(cellId, lang) {
  const cell = await api('PUT', `cell/${cellId}/lang`, lang);
  const nb = await api('GET', 'notebook');
  render(nb);
}

async function finishEditProse(cellId, textarea) {
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (!el) return;
  el.classList.remove('editing');
  await api('PUT', `cell/${cellId}`, { ucSource: textarea.value });
  const prose = el.querySelector('.prose-rendered');
  prose.innerHTML = renderProseHTML(textarea.value);
  renderMath(prose);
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

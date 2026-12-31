// ── Code-cell visibility directive (`-- hide` / `# hide`) ────────
// The comment directive in a cell's source is the single source of truth,
// persisted in Markdown alongside `-- compile` and `-- cache: persist`.

const HIDE_HS_RE = /^\s*--\s*hide\s*$/;
const HIDE_PY_RE = /^\s*#\s*hide\s*$/;

function hideLineRe(lang) {
  return lang === 'Python' || lang === 'R' ? HIDE_PY_RE : HIDE_HS_RE;
}

function hasHideDirective(src, lang) {
  const re = hideLineRe(lang);
  return (src || '').split('\n').some((l) => re.test(l));
}

function isCellHiddenInExport(cell) {
  return !!cell && cell.cellType === 'CodeCell' && hasHideDirective(cell.cellSource, cell.cellLang);
}

function stripHideLines(src, lang) {
  const re = hideLineRe(lang);
  return (src || '')
    .split('\n')
    .filter((l) => !re.test(l))
    .join('\n');
}

function setHideDirective(src, lang, hide) {
  const re = hideLineRe(lang);
  const clean = (src || '').split('\n').filter((l) => !re.test(l));
  if (!hide) return clean.join('\n');
  if (lang === 'Python' || lang === 'R') {
    clean.unshift('# hide');
    return clean.join('\n');
  }
  let at = 0;
  while (at < clean.length && /^\s*--\s*cabal:/.test(clean[at])) at++;
  clean.splice(at, 0, '-- hide');
  return clean.join('\n');
}

// Heuristic for "Hide setup": cells containing only comments, pragmas, `:set`,
// or `import` statements (no value definitions or expressions).
function isSetupOnlyCell(src, lang) {
  const lines = stripHideLines(src, lang)
    .split('\n')
    .map((l) => l.trim())
    .filter(Boolean);
  if (!lines.length) return true;
  if (lang === 'Python' || lang === 'R') {
    return lines.every((l) => /^#|^import\s+|^from\s+\S+\s+import\s+|^%|^library\(/.test(l));
  }
  return lines.every((l) => /^--|^\{-#.*#-\}$|^:set\b|^import\s+/.test(l));
}

function exportVisBtnTitle(hidden) {
  return hidden
    ? "Code collapsed behind 'Show code' in notebook exports — click to show by default"
    : 'Code shown in notebook exports — click to collapse as setup';
}

function exportVisBtnHtml(cell) {
  const hidden = isCellHiddenInExport(cell);
  const cls = hidden ? 'export-vis-btn is-hidden' : 'export-vis-btn';
  const icon = hidden ? 'i-eye-off' : 'i-eye';
  return `<button class="${cls}" data-action="toggle-export-vis" data-cell-id="${cell.cellId}" aria-label="Toggle code visibility in notebook export" title="${exportVisBtnTitle(hidden)}"><svg class="icon-svg small"><use href="#${icon}"/></svg></button>`;
}

function hideTagHtml(cell) {
  if (!isCellHiddenInExport(cell)) return '';
  return `<button class="hide-tag" data-action="toggle-export-vis" data-cell-id="${cell.cellId}" title="Code is collapsed behind 'Show code' when exported or shared as a notebook. Click to show by default.">hidden in export</button>`;
}

function syncCellExportVisDom(cellId, hidden) {
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (!el) return;
  el.classList.toggle('export-hidden', !!hidden);
  const btn = el.querySelector('.export-vis-btn');
  if (btn) {
    btn.classList.toggle('is-hidden', !!hidden);
    btn.title = exportVisBtnTitle(hidden);
    btn.innerHTML = `<svg class="icon-svg small"><use href="#${hidden ? 'i-eye-off' : 'i-eye'}"/></svg>`;
  }
  const foot = el.querySelector('.cell-foot');
  if (!foot) return;
  const existing = foot.querySelector('.hide-tag');
  if (hidden && !existing) {
    const tag = document.createElement('button');
    tag.className = 'hide-tag';
    tag.textContent = 'hidden in export';
    tag.title =
      "Code is collapsed behind 'Show code' when exported or shared as a notebook. Click to show by default.";
    tag.onclick = () => toggleCellExportVisibility(cellId);
    foot.appendChild(tag);
  } else if (!hidden && existing) {
    existing.remove();
  }
}

async function applyCellExportSource(cell, nextSrc) {
  const cm = editors[cell.cellId];
  cell.cellSource = nextSrc;
  if (cm && cm.getValue() !== nextSrc) {
    const cur = cm.getCursor();
    cm.setValue(nextSrc);
    cm.setCursor(cur);
  }
  syncCellExportVisDom(cell.cellId, hasHideDirective(nextSrc, cell.cellLang));
  await api('PUT', `cell/${cell.cellId}/source`, { ucSource: nextSrc });
  if (cm && cm.getValue() === nextSrc) dirtyCells.delete(cell.cellId);
  noteNotebookContent(notebook);
}

async function toggleCellExportVisibility(cellId) {
  if (!notebook) return;
  const cell = notebook.nbCells.find((c) => c.cellId === cellId);
  if (!cell || cell.cellType !== 'CodeCell') return;
  const cm = editors[cellId];
  const src = cm ? cm.getValue() : cell.cellSource || '';
  const nextHidden = !hasHideDirective(src, cell.cellLang);
  const nextSrc = setHideDirective(src, cell.cellLang, nextHidden);
  try {
    await applyCellExportSource(cell, nextSrc);
    setStatus(
      nextHidden ? 'Code collapsed in notebook exports' : 'Code shown in notebook exports',
      ''
    );
  } catch (e) {
    setStatus('Could not update cell visibility: ' + e.message, 'error');
  }
}

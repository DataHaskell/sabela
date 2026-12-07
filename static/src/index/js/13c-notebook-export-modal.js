// ── Notebook export / publish checklist modal ────────────────────
let _nbExportState = null;

function cellPreviewSnippet(cell, src) {
  const clean = stripHideLines(src, cell.cellLang)
    .split('\n')
    .map((l) => l.trim())
    .filter(Boolean);
  if (!clean.length) return '(empty cell)';
  return clean.slice(0, 2).join(' · ');
}

function updateNbExportCount() {
  if (!_nbExportState) return;
  const shown = _nbExportState.items.filter((it) => it.checkbox.checked).length;
  const total = _nbExportState.items.length;
  document.getElementById('nb-export-count').textContent =
    `${shown} of ${total} code cell${total === 1 ? '' : 's'} shown by default`;
  for (const it of _nbExportState.items) {
    it.row.classList.toggle('is-collapsed', !it.checkbox.checked);
  }
}

function nbExportSetAll(visible) {
  if (!_nbExportState) return;
  for (const it of _nbExportState.items) it.checkbox.checked = !!visible;
  updateNbExportCount();
}

function nbExportHideSetup() {
  if (!_nbExportState) return;
  for (const it of _nbExportState.items) {
    it.checkbox.checked = !it.isSetup;
  }
  updateNbExportCount();
}

function runNotebookExportAction(mode, pdfWin) {
  if (mode === 'html') {
    window.location.href = '/api/export/notebook';
  } else if (mode === 'pdf') {
    const url = '/dashboard?mode=notebook&print=1';
    if (pdfWin) pdfWin.location.href = url;
    else window.open(url, '_blank');
  } else if (mode === 'publish') {
    publishShare('notebook');
  }
}

function openNotebookExportModal(mode) {
  if (!notebook) return;
  if (_nbExportState) closeNotebookExportModal();
  const entries = [];
  notebook.nbCells.forEach((cell, idx) => {
    if (cell.cellType !== 'CodeCell') return;
    const cm = editors[cell.cellId];
    const src = cm ? cm.getValue() : cell.cellSource || '';
    entries.push({
      cell,
      num: idx + 1,
      src,
      visible: !hasHideDirective(src, cell.cellLang),
      isSetup: isSetupOnlyCell(src, cell.cellLang),
    });
  });

  if (!entries.length) {
    runNotebookExportAction(mode, null);
    return;
  }

  const meta = {
    html: {
      title: 'Export notebook (.html)',
      desc: "Choose which code cells show their source by default. Unchecked setup cells stay collapsed behind a reader 'Show code' toggle while keeping their outputs visible.",
      confirm: 'Export .html',
    },
    pdf: {
      title: 'Save notebook as PDF',
      desc: 'Choose which code cells print their source. Unchecked setup cells omit their code block in the PDF while keeping any outputs visible.',
      confirm: 'Save as PDF',
    },
    publish: {
      title: 'Publish notebook',
      desc: "Choose which code cells show their source by default. Unchecked setup cells stay collapsed behind a reader 'Show code' toggle (and still run in the browser).",
      confirm: 'Publish',
    },
  }[mode];

  document.getElementById('nb-export-title').textContent = meta.title;
  document.getElementById('nb-export-desc').textContent = meta.desc;
  const confirmBtn = document.getElementById('nb-export-confirm');
  confirmBtn.textContent = meta.confirm;

  const list = document.getElementById('nb-export-list');
  list.innerHTML = '';
  const items = entries.map((entry) => {
    const row = document.createElement('label');
    row.className = 'nb-export-row';

    const checkbox = document.createElement('input');
    checkbox.type = 'checkbox';
    checkbox.checked = entry.visible;
    checkbox.addEventListener('change', updateNbExportCount);

    const body = document.createElement('div');
    body.className = 'nb-export-row-body';

    const head = document.createElement('div');
    head.className = 'nb-export-row-head';
    const numEl = document.createElement('span');
    numEl.className = 'nb-export-num';
    numEl.textContent = `[${entry.num}]`;
    const langEl = document.createElement('span');
    langEl.className = 'nb-export-lang';
    langEl.textContent = entry.cell.cellLang || 'Haskell';
    head.append(numEl, langEl);

    if (entry.isSetup) {
      const badge = document.createElement('span');
      badge.className = 'nb-export-badge';
      badge.textContent = 'setup';
      head.appendChild(badge);
    } else if (typeof objectKindOf === 'function' && objectKindOf(entry.cell) === 'chart') {
      const badge = document.createElement('span');
      badge.className = 'nb-export-badge';
      badge.textContent = 'chart';
      head.appendChild(badge);
    }

    const preview = document.createElement('div');
    preview.className = 'nb-export-preview';
    preview.textContent = cellPreviewSnippet(entry.cell, entry.src);

    body.append(head, preview);
    row.append(checkbox, body);
    list.appendChild(row);
    return Object.assign({}, entry, { row, checkbox });
  });

  const onKey = (e) => {
    if (e.key === 'Escape') {
      e.preventDefault();
      closeNotebookExportModal();
    }
  };
  document.addEventListener('keydown', onKey);
  _nbExportState = { mode, items, onKey };
  updateNbExportCount();

  confirmBtn.onclick = async () => {
    const state = _nbExportState;
    if (!state) return;
    const pdfWin = mode === 'pdf' ? window.open('about:blank', '_blank') : null;
    confirmBtn.disabled = true;
    try {
      for (const it of state.items) {
        const cm = editors[it.cell.cellId];
        const curSrc = cm ? cm.getValue() : it.cell.cellSource || '';
        const nextSrc = setHideDirective(curSrc, it.cell.cellLang, !it.checkbox.checked);
        if (nextSrc !== it.cell.cellSource || dirtyCells.has(it.cell.cellId)) {
          await applyCellExportSource(it.cell, nextSrc);
        }
      }
      closeNotebookExportModal();
      runNotebookExportAction(mode, pdfWin);
    } catch (e) {
      if (pdfWin) pdfWin.close();
      setStatus('Export failed: ' + e.message, 'error');
    } finally {
      confirmBtn.disabled = false;
    }
  };

  document.getElementById('notebook-export-overlay').style.display = 'flex';
}

function closeNotebookExportModal() {
  document.getElementById('notebook-export-overlay').style.display = 'none';
  document.getElementById('nb-export-confirm').onclick = null;
  if (_nbExportState && _nbExportState.onKey) {
    document.removeEventListener('keydown', _nbExportState.onKey);
  }
  _nbExportState = null;
}

// ── Extract as component: what the dialog says ───────────────────

// The module text can be edited before accepting, so what it exports is
// read again from the text as it stands, and the warning follows.
function refreshExtractExports(source) {
  const m = /^module\s+[\w.]+\s*\(([\s\S]*?)\)\s*where/m.exec(source);
  const names = m
    ? m[1]
        .split(',')
        .map((x) => x.replace(/\(\.\.\)/, '').trim())
        .filter(Boolean)
    : [];
  const meta = document.getElementById('extract-meta');
  if (meta) meta.textContent = names.length ? 'exports ' + names.join(', ') : 'exports nothing yet';
  const warn = document.getElementById('extract-empty-warning');
  if (warn) warn.style.display = names.length ? 'none' : '';
}

// What saving this chart gives, in words: its parts, and where to find it.
function extractChartNote(p) {
  const parts = (p.epSource.match(/^-- Sabela: param=.*$/gm) || []).map((l) => {
    const [name, kind, ...rest] = l.replace('-- Sabela: param=', '').split(' ');
    return { name, kind: kind.split(':')[0], value: rest.join(' ') };
  });
  const cols = parts.filter((x) => x.kind === 'column').map((x) => reuseLabel(x));
  const n = document.createElement('div');
  n.className = 'extract-summary';
  n.textContent =
    (/C\.chart \(/.test(extractSourceCellText())
      ? 'The rows you filtered out stay with this notebook; the component draws whatever table it is given. '
      : '') +
    'This saves the chart as a component you can draw from any table. You will choose ' +
    ['the table'].concat(cols).join(', ') +
    (parts.some((x) => x.kind === 'text') ? ', and the title' : '') +
    '. After saving, it is listed under Chart components in the Visualize panel; click it there to draw it from another table. This cell becomes a call to the component and draws the same chart.';
  return n;
}

function isChartCell(cellId) {
  const cell = notebook && notebook.nbCells.find((c) => c.cellId === cellId);
  return !!cell && objectKindOf(cell) === 'chart';
}

// What a cell is, in a few words: its chart, the names it defines, or its
// first line that is not an import.
function extractCellLabel(c) {
  if (objectKindOf(c) === 'chart') return vizTitleOf(c);
  const names = cellBindingNames(c.cellId);
  if (names.length) return 'defines ' + names.join(', ');
  const lines = (c.cellSource || '').split('\n').filter((l) => l.trim());
  const line = lines.find((l) => !/^import\s/.test(l)) || lines[0] || '(empty)';
  return lines.some((l) => /^--\s*cabal:/.test(l)) ? 'packages and settings' : line.slice(0, 70);
}

function extractSourceCellText() {
  const id = extractState && extractState.cellIds[0];
  const cell = notebook && notebook.nbCells.find((c) => c.cellId === id);
  return cell ? cell.cellSource || '' : '';
}

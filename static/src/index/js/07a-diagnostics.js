// ── Diagnostics (cell errors) ────────────────────────────────────
// The server reports a cell's errors as text, one block per error headed
// "cell N[, line M]: first line". This renders each block as a card: a header
// with the gist and its location (click to jump there) and the remaining
// GHC context lines beneath it, dimmed.

const DIAG_HEAD_RE = /^cell (\d+)(?:, line (\d+))?: ?(.*)$/;
const DIAG_CTX_RE =
  /^\s*(In (the|an|a) |arising from|Note:|Suggested fix|Relevant bindings|Possible |Probable |Perhaps|•|Where:|Expected:|Actual:|To import|You can |\(Note:)/;

function parseDiagnostics(text) {
  const items = [];
  let cur = null;
  for (const line of text.replace(/\r/g, '').split('\n')) {
    const m = DIAG_HEAD_RE.exec(line);
    if (m) {
      cur = { cell: Number(m[1]), line: m[2] ? Number(m[2]) : null, first: m[3], rest: [] };
      items.push(cur);
    } else if (cur) {
      cur.rest.push(line);
    } else {
      cur = { cell: null, line: null, first: line, rest: [] };
      items.push(cur);
    }
  }
  for (const it of items) {
    while (it.rest.length && !it.rest[it.rest.length - 1].trim()) it.rest.pop();
  }
  return items;
}

function escapeHtml(s) {
  return String(s == null ? '' : s)
    .replace(/&/g, '&amp;')
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;')
    .replace(/'/g, '&#39;');
}

// GHC quotes names as `name' or ‘name’; both become inline code.
function formatGhcInline(s) {
  return escapeHtml(s)
    .replace(/‘([^’\n]+)’/g, '<code>$1</code>')
    .replace(/`([^'\n`]+)'/g, '<code>$1</code>');
}

function diagLocation(item, hostCellId) {
  if (item.cell == null) return '';
  const sameCell = item.cell === hostCellId;
  const where = sameCell ? '' : cellNumberLabel(item.cell);
  const line = item.line != null ? `line ${item.line}` : '';
  return [where, line].filter(Boolean).join(', ');
}

function cellNumberLabel(cellId) {
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  return el && el.dataset.num ? `cell ${el.dataset.num}` : `cell #${cellId}`;
}

function focusCellLine(cellId, line) {
  const cm = editors[cellId];
  if (!cm) return;
  cm.focus();
  if (line != null) cm.setCursor({ line: Math.max(0, line - 1), ch: 0 });
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (el) el.scrollIntoView({ block: 'nearest', behavior: 'smooth' });
}

function renderDiagnostics(container, text, hostCellId) {
  container.innerHTML = '';
  const items = parseDiagnostics(text || '');
  for (const item of items) {
    const card = document.createElement('div');
    card.className = 'diag';
    const head = document.createElement('div');
    head.className = 'diag-head';
    const loc = diagLocation(item, hostCellId);
    head.innerHTML =
      `<span class="diag-dot" aria-hidden="true"></span>` +
      `<span class="diag-msg">${formatGhcInline(item.first)}</span>` +
      (loc ? `<span class="diag-loc">${escapeHtml(loc)}</span>` : '');
    if (item.cell != null && item.line != null) {
      head.classList.add('jump');
      head.title = 'Go to this line';
      head.onclick = () => focusCellLine(item.cell, item.line);
    }
    card.appendChild(head);
    const { main, listings } = splitDiagListings(item.rest);
    if (main.length) {
      const body = document.createElement('div');
      body.className = 'diag-body';
      body.innerHTML = diagLinesHtml(main);
      card.appendChild(body);
    }
    for (const l of listings) card.appendChild(diagListing(l));
    const fix = diagPackageFix([item.first].concat(item.rest).join('\n'));
    if (fix) card.appendChild(fix);
    container.appendChild(card);
  }
}

function diagLinesHtml(lines) {
  return lines
    .map(
      (l) => `<div class="${DIAG_CTX_RE.test(l) ? 'ctx' : ''}">${formatGhcInline(l) || ' '}</div>`
    )
    .join('');
}

/* GHC follows an error with long lists (every name that would fit a hole,
every binding in scope). They bury the message, so each list is folded away
under its own heading and the lines that say what went wrong stay in view. */
const DIAG_LISTING_RE =
  /^\s*(Valid hole fits include|Valid refinement hole fits include|Relevant bindings include)/;

function splitDiagListings(lines) {
  const main = [];
  const listings = [];
  let cur = null;
  let indent = 0;
  for (const line of lines) {
    const lead = line.length - line.trimStart().length;
    if (DIAG_LISTING_RE.test(line)) {
      cur = { head: line.trim(), lines: [] };
      indent = lead;
      listings.push(cur);
    } else if (cur && (!line.trim() || lead > indent)) {
      cur.lines.push(line);
    } else {
      cur = null;
      main.push(line);
    }
  }
  while (main.length && !main[main.length - 1].trim()) main.pop();
  return { main, listings };
}

function diagListing(l) {
  const box = document.createElement('details');
  box.className = 'diag-listing';
  const sum = document.createElement('summary');
  const n = l.lines.filter((x) => x.trim()).length;
  sum.textContent = l.head.replace(/ include$/, '') + ' (' + n + (n === 1 ? ' line)' : ' lines)');
  const body = document.createElement('div');
  body.className = 'diag-body';
  body.innerHTML = diagLinesHtml(l.lines);
  box.append(sum, body);
  return box;
}

// "It is a member of the hidden package ‘dataframe-3.8.0.0’" has a one-click
// answer: declare the package in the notebook.
function diagPackageFix(text) {
  const m = /hidden package [‘`']([A-Za-z0-9][A-Za-z0-9-]*?)-\d[\d.]*['’]/.exec(text);
  if (!m) return null;
  const row = document.createElement('div');
  row.className = 'diag-fix';
  const b = document.createElement('button');
  b.className = 'design-btn primary';
  b.textContent = 'Add ' + m[1] + ' to this notebook';
  b.title = 'Declares the package in a "-- cabal: build-depends" cell and runs the notebook again';
  b.onclick = () => {
    b.disabled = true;
    addPackageToNotebook(m[1]);
  };
  row.appendChild(b);
  return row;
}

// Extend the notebook's build-depends line, or add one in a first cell.
async function addPackageToNotebook(pkg) {
  const cells = (notebook && notebook.nbCells) || [];
  const re = /^(--\s*cabal:\s*build-depends:.*)$/m;
  const host = cells.find((c) => re.test(c.cellSource || ''));
  restartReason = 'The ' + pkg + ' package was added, so the kernel restarted';
  if (host) {
    const src = host.cellSource.replace(re, (line) => line.replace(/[,\s]*$/, '') + ', ' + pkg);
    if (editors[host.cellId]) editors[host.cellId].setValue(src);
    host.cellSource = src;
    await api('PUT', `cell/${host.cellId}/source`, { ucSource: src });
  } else {
    await addCell(-1, 'CodeCell', 'Haskell', '-- cabal: build-depends: ' + pkg);
  }
  await api('POST', 'run-all').catch(() => {});
  setStatus('added ' + pkg + ' to this notebook', 'ok');
}

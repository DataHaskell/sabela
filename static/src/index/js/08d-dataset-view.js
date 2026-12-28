// ── Data panel: rendering a preview, and turning it into a cell ──
// Types that read as numbers, so their columns align right like a spreadsheet.
const DATA_NUM_TYPES = ['Int', 'Double'];

/* A text file whose first row gives no sign of being a header (every column
is text) is still read with that row as the column names when it is loaded,
so the preview shows it the same way instead of "column 0, column 1". */
function withAssumedHeader(d) {
  if (!d || !d.dpDelimited || d.dpHasHeader !== false || dataExt(d.dpPath || '') === 'parquet')
    return d;
  const rows = d.dpRows || [];
  if (rows.length < 2 || (d.dpColumns || []).some((c) => c.dcName)) return d;
  return Object.assign({}, d, {
    dpHasHeader: true,
    dpHeaderAssumed: true,
    dpColumns: d.dpColumns.map((c, i) => Object.assign({}, c, { dcName: rows[0][i] || null })),
    dpRows: rows.slice(1),
    dpRowCount: Math.max(0, d.dpRowCount - 1),
  });
}

function renderDataset(detail, d) {
  d = withAssumedHeader(d);
  detail.innerHTML = '';
  detail.appendChild(datasetHead(d));
  if (!d.dpDelimited) {
    const why = document.createElement('div');
    why.className = 'data-empty';
    why.textContent = d.dpReason || 'That file does not read as a table.';
    detail.appendChild(why);
  } else {
    detail.appendChild(datasetSchema(d));
    // Parquet is read from its footer, which carries the schema and the row
    // count but no values. Headers over an empty body would read as a bug.
    if (d.dpHeaderAssumed)
      detail.appendChild(datasetNote('The first row is used as the column names.'));
    if (d.dpRows.length) detail.appendChild(datasetTable(d));
    else detail.appendChild(datasetNote('Schema only — no row preview for this format.'));
  }
  detail.appendChild(datasetActions(d, detail));
}

function datasetNote(text) {
  const el = document.createElement('div');
  el.className = 'data-empty';
  el.textContent = text;
  return el;
}

function datasetHead(d) {
  const head = document.createElement('div');
  head.className = 'data-detail-head';
  const name = document.createElement('div');
  name.className = 'data-detail-name';
  name.textContent = d.dpPath;
  head.appendChild(name);
  const meta = document.createElement('div');
  meta.className = 'data-detail-meta';
  meta.textContent = datasetCounts(d);
  head.appendChild(meta);
  return head;
}

// Say which bytes a count was taken over. The sample stops at 64 KB, so a row
// count from a bigger file is a count of the sample and must not read as the
// file's own.
function datasetCounts(d) {
  const size = fmtBytes(d.dpBytes);
  if (!d.dpDelimited) return size;
  const cols = d.dpColumns.length + (d.dpColumns.length === 1 ? ' column' : ' columns');
  const rows = d.dpRowCount.toLocaleString();
  return d.dpTruncated
    ? size + ' · ' + cols + ' · at least ' + rows + ' rows (first 64 KB read)'
    : size + ' · ' + cols + ' · ' + rows + ' rows';
}

function datasetSchema(d) {
  const wrap = document.createElement('div');
  wrap.className = 'data-schema';
  const rows = d.dpRows || [];
  d.dpColumns.forEach((c, idx) => {
    const row = document.createElement('div');
    row.className = 'data-col';
    const nm = document.createElement('span');
    nm.className = 'data-col-name';
    nm.textContent = c.dcName === null ? 'column ' + c.dcIndex : c.dcName;
    const meta = document.createElement('span');
    meta.className = 'data-col-meta';
    if (rows.length) {
      let missing = 0;
      const uniq = new Set();
      for (const r of rows) {
        const v = (r[idx] == null ? '' : String(r[idx])).trim();
        if (v === '' || v === 'Nothing' || v === 'null' || v === 'NA') missing++;
        else uniq.add(v);
      }
      const parts = [uniq.size + ' uniq'];
      if (missing > 0) parts.push(missing + ' missing');
      meta.textContent = parts.join(' · ');
      if (missing > 0) meta.classList.add('has-missing');
    }
    const ty = document.createElement('span');
    ty.className = 'data-col-type';
    ty.textContent = c.dcType;
    row.appendChild(nm);
    if (meta.textContent) row.appendChild(meta);
    row.appendChild(ty);
    wrap.appendChild(row);
  });
  return wrap;
}

function datasetTable(d) {
  const scroll = document.createElement('div');
  scroll.className = 'data-table-scroll';
  const table = document.createElement('table');
  table.className = 'data-table';
  const numeric = d.dpColumns.map((c) => DATA_NUM_TYPES.includes(c.dcType));

  const thead = document.createElement('thead');
  const hr = document.createElement('tr');
  hr.appendChild(cellEl('th', '', 'data-idx'));
  d.dpColumns.forEach((c, i) => {
    hr.appendChild(
      cellEl('th', c.dcName === null ? String(c.dcIndex) : c.dcName, numeric[i] ? 'num' : '')
    );
  });
  thead.appendChild(hr);
  table.appendChild(thead);

  const tbody = document.createElement('tbody');
  d.dpRows.forEach((row, n) => {
    const tr = document.createElement('tr');
    tr.appendChild(cellEl('td', String(n), 'data-idx'));
    row.forEach((v, i) => tr.appendChild(cellEl('td', v, numeric[i] ? 'num' : '')));
    tbody.appendChild(tr);
  });
  table.appendChild(tbody);
  scroll.appendChild(table);
  return scroll;
}

function cellEl(tag, text, cls) {
  const el = document.createElement(tag);
  if (cls) el.className = cls;
  el.textContent = text;
  return el;
}

function datasetActions(d, detail) {
  const bar = document.createElement('div');
  bar.className = 'data-actions';
  const loaded = loadedBindingFor(d.dpPath);
  if (loaded) {
    const note = document.createElement('div');
    note.className = 'data-loaded-note';
    const stale = typeof staleCellIds !== 'undefined' && staleCellIds.has(loaded.cellId);
    // The table itself knows how many rows it has; the file's preview only
    // read the start of it.
    if (!stale)
      fetchBindingColumns(loaded.name).then((cols) => {
        if (cols.rows == null || !note.isConnected) return;
        const size = document.createElement('span');
        size.textContent = cols.rows.toLocaleString() + ' rows. ';
        note.prepend(size);
      });
    note.textContent =
      'In the notebook as ' +
      loaded.name +
      (stale ? ' (not run since the kernel restarted)' : '') +
      ' — ';
    const jump = document.createElement('a');
    jump.href = '#';
    jump.textContent = 'show cell';
    jump.onclick = (e) => {
      e.preventDefault();
      jumpToCode(loaded.cellId);
    };
    note.appendChild(jump);
    bar.appendChild(note);
  }
  if (!loaded && d.dpDelimited) {
    const note = document.createElement('div');
    note.className = 'data-loaded-note';
    note.textContent = 'This file is in the workspace but is not a table in the notebook yet.';
    bar.appendChild(note);
  }
  const name = suggestBindingName(d.dpPath);
  const btn = document.createElement('button');
  btn.className = 'data-load-btn';
  btn.textContent = (loaded ? '＋ Load again as ' : '＋ Load as ') + name;
  btn.onclick = async () => {
    const cell = await insertLoadCell(d.dpPath, { name });
    await api('POST', 'run/' + cell.cellId).catch(() => {});
    renderDataList();
    renderDataset(detail, d);
  };
  bar.appendChild(btn);
  return bar;
}

// Only inserted when the notebook does not already declare dataframe;
// Sabela enables DataKinds, TemplateHaskell, TypeApplications, and OverloadedStrings by default.
const TYPED_DEPS_CELL = '-- cabal: build-depends: dataframe, text';

function declaresDataframe() {
  const cells = (notebook && notebook.nbCells) || [];
  return cells.some((c) => /^--\s*cabal:.*\bdataframe\b/m.test(c.cellSource || ''));
}

function notebookHasImport(importLine) {
  const cells = (notebook && notebook.nbCells) || [];
  return cells.some((c) =>
    (c.cellSource || '').split('\n').some((l) => l.trim() === importLine)
  );
}

function existingBindingCell(name) {
  const cells = (notebook && notebook.nbCells) || [];
  const re = new RegExp('^\\s*' + name + '\\s*(?:<-|=)(?!=)', 'm');
  return cells.find((c) => c.cellType === 'CodeCell' && re.test(c.cellSource || '')) || null;
}

function schemaNameFor(name) {
  const parts = name.split(/[^A-Za-z0-9]+/).filter(Boolean);
  const base = parts.map((p) => p.charAt(0).toUpperCase() + p.slice(1)).join('');
  return base || 'Data';
}

function buildLoadCellSource(path, name) {
  const schema = schemaNameFor(name);
  const file = './' + path.replace(/\\/g, '\\\\').replace(/"/g, '\\"');
  const parquet = dataExt(path) === 'parquet';
  const reader = parquet ? 'DT.readParquet' : 'DT.readCsv';
  const splice = parquet ? 'DT.deriveSchemaFromParquetFile' : 'DT.deriveSchemaFromCsvFile';
  const dtImport = 'import qualified DataFrame.Typed as DT';
  const head = notebookHasImport(dtImport) ? '' : dtImport + '\n\n';
  return head + '$(' + splice + ' "' + schema + '" "' + file + '")\n' + name + ' <- ' + reader + ' @' + schema + ' "' + file + '"';
}

function buildFreezeCellSource(name, typedName) {
  const schema = schemaNameFor(name);
  const dtImport = 'import qualified DataFrame.Typed as DT';
  const head = notebookHasImport(dtImport) ? '' : dtImport + '\n\n';
  return head + '$(DT.deriveSchema "' + schema + '" ' + name + ')\n' + typedName + ' <- DT.freezeOrThrow @' + schema + ' ' + name;
}

async function insertLoadCell(path, opts) {
  opts = opts || {};
  const cells = (notebook && notebook.nbCells) || [];
  let after = opts.after != null ? opts.after : cells.length ? cells[cells.length - 1].cellId : -1;
  const name = opts.name || suggestBindingName(path);
  if (!declaresDataframe()) after = await insertDepsCell(after);
  const cellId = await addCell(after, 'CodeCell', 'Haskell', buildLoadCellSource(path, name));
  setStatus('inserted typed load cell for ' + path, 'ok');
  return { cellId, name };
}

async function insertFreezeCell(name, after) {
  const typedName = name + 'Typed';
  const existing = existingBindingCell(typedName);
  if (existing) return { cellId: existing.cellId, name: typedName, reused: true };
  if (!declaresDataframe()) after = await insertDepsCell(after);
  const cellId = await addCell(after, 'CodeCell', 'Haskell', buildFreezeCellSource(name, typedName));
  setStatus('inserted typed frame ' + typedName, 'ok');
  return { cellId, name: typedName };
}

// The deps cell restarts the kernel; say so, or the restart notice that
// follows reads as something having gone wrong.
async function insertDepsCell(after) {
  restartReason = 'A cell declaring the dataframe package was added, so the kernel restarted';
  return addCell(after, 'CodeCell', 'Haskell', TYPED_DEPS_CELL);
}

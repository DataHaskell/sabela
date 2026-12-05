// ── Data panel: loading several datasets at once ──
// Each file is read into its own binding named after it, so a second load
// sits beside the first instead of replacing it.
const dataChecked = new Set();

// The file path a load cell spells, escaped the way insertLoadCell writes it.
function loadCellPathLiteral(path) {
  return '"./' + path.replace(/\\/g, '\\\\').replace(/"/g, '\\"') + '"';
}

// The binding an existing load cell made from this file, or null.
function loadedBindingFor(path) {
  const lit = loadCellPathLiteral(path);
  for (const c of (notebook && notebook.nbCells) || []) {
    const src = c.cellSource || '';
    if (!src.includes(lit) || !/\bread(Csv|Parquet)\b/.test(src)) continue;
    const m = src.match(/^([a-z_][\w']*)\s*<-\s*\w+\.read(?:Csv|Parquet)\b/m);
    if (m) return { name: m[1], cellId: c.cellId };
  }
  return null;
}

function dataCheckbox(f) {
  const box = document.createElement('input');
  box.type = 'checkbox';
  box.className = 'data-check';
  box.checked = dataChecked.has(f.fePath);
  box.title = 'Select to load several datasets at once';
  box.setAttribute('aria-label', 'Select ' + f.feName);
  box.onchange = () => {
    if (box.checked) dataChecked.add(f.fePath);
    else dataChecked.delete(f.fePath);
    renderDataLoadBar();
  };
  // The box sits in a label with room around it, so a click that lands just
  // beside it still ticks it instead of opening the file's preview, and a
  // small slip of the pointer does not start dragging the row.
  const wrap = document.createElement('label');
  wrap.className = 'data-check-wrap';
  wrap.onclick = (e) => e.stopPropagation();
  wrap.draggable = true;
  wrap.ondragstart = (e) => {
    e.preventDefault();
    e.stopPropagation();
  };
  wrap.appendChild(box);
  return wrap;
}

function dataLoadedBadge(path) {
  const loaded = loadedBindingFor(path);
  if (!loaded) return null;
  const badge = document.createElement('span');
  badge.className = 'data-bound';
  badge.textContent = loaded.name;
  badge.title = 'In the notebook as ' + loaded.name;
  return badge;
}

function renderDataLoadBar() {
  const bar = document.getElementById('data-load-bar');
  if (!bar) return;
  bar.innerHTML = '';
  bar.style.display = dataChecked.size ? '' : 'none';
  if (!dataChecked.size) return;
  // Count what will actually be loaded: files ticked that are not loaded yet.
  const ticked = [...dataChecked];
  const n = ticked.filter((p) => !loadedBindingFor(p)).length;
  const already = ticked.length - n;
  const load = document.createElement('button');
  load.className = 'data-load-btn';
  load.textContent =
    '＋ Load ' +
    n +
    (n === 1 ? ' dataset' : ' datasets') +
    (already ? ' (' + already + ' already loaded)' : '');
  load.disabled = n === 0;
  load.onclick = () => loadCheckedDatasets(load);
  const clear = document.createElement('button');
  clear.className = 'data-clear-btn';
  clear.textContent = 'Clear';
  clear.onclick = () => {
    dataChecked.clear();
    renderDataList();
    renderDataLoadBar();
  };
  bar.append(load, clear);
}

/* Insert one load cell per checked file, each under its own name, then run
them in one pass: separate runs would each bump the generation and cancel the
one before. Files already loaded are skipped rather than read twice. */
async function loadCheckedDatasets(btn) {
  const paths = [...dataChecked].filter((p) => !loadedBindingFor(p));
  if (btn) btn.disabled = true;
  const names = [];
  try {
    for (const path of paths) {
      const loaded = await insertLoadCell(path, { name: suggestBindingName(path) });
      names.push(loaded.name);
    }
  } finally {
    dataChecked.clear();
    renderDataList();
    renderDataLoadBar();
  }
  if (!names.length) {
    setStatus('those datasets are already loaded', 'ok');
    return;
  }
  await api('POST', 'run-all').catch(() => {});
  setStatus('loading ' + names.join(', '), 'ok');
}

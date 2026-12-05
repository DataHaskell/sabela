// ── Extract as component ─────────────────────────────────────────
// Pick cells, name the component, review the module the server would write
// and the call site the notebook keeps, then accept. The notebook goes on
// calling the component; nothing is copied.

let extractState = null;

async function startExtract(cellId) {
  const cells = ((notebook && notebook.nbCells) || []).filter((c) => c.cellType === 'CodeCell');
  if (!cells.length) return;
  const name = await askInput({
    title: isChartCell(cellId) ? 'Save chart as a component' : 'Extract as component',
    message:
      'Name the module. It becomes Components.<Name>, importable from any notebook in this workspace.',
    label: 'Name',
    placeholder: 'Retention',
    defaultValue: suggestComponentName(cellId),
    confirmLabel: 'Next',
    validate: (v) =>
      /^[A-Z][A-Za-z0-9_']*(\.[A-Z][A-Za-z0-9_']*)*$/.test(v.trim())
        ? null
        : 'Use a capitalised name like Retention or Charts.Revenue',
  });
  if (!name) return;
  extractState = { name: name.trim(), cellIds: [cellId], preview: null };
  openExtractModal();
  await refreshExtractPreview();
}

// A chart is named after its title ("Murder vs Assault" → MurderVsAssault),
// anything else after the first name it binds.
function suggestComponentName(cellId) {
  const cell = notebook && notebook.nbCells.find((c) => c.cellId === cellId);
  const names = cellBindingNames(cellId);
  let base = names[0] || 'Component';
  // A chart is named after its own title if it has one, else after its kind
  // ("Bar chart of gdp_population" → BarChart): the table is an argument,
  // so its name does not belong in the component's.
  if (cell && !names.length && objectKindOf(cell) === 'chart')
    base = vizTitleOf(cell)
      .replace(/ of [a-z_][\w']*$/, '')
      .split(/[^A-Za-z0-9]+/)
      .filter(Boolean)
      .map((w) => w.charAt(0).toUpperCase() + w.slice(1))
      .join('');
  base = base.replace(/[^A-Za-z0-9_']/g, '').replace(/^[^A-Za-z]+/, '') || 'Component';
  return base.charAt(0).toUpperCase() + base.slice(1);
}

function openExtractModal() {
  let overlay = document.getElementById('extract-modal-overlay');
  if (!overlay) {
    overlay = document.createElement('div');
    overlay.id = 'extract-modal-overlay';
    overlay.className = 'ai-modal-overlay';
    overlay.onclick = (e) => {
      if (e.target === overlay) closeExtractModal();
    };
    document.body.appendChild(overlay);
  }
  overlay.style.display = 'flex';
  renderExtractModal();
}

function closeExtractModal() {
  const overlay = document.getElementById('extract-modal-overlay');
  if (overlay) overlay.style.display = 'none';
  extractState = null;
}

async function refreshExtractPreview() {
  if (!extractState) return;
  try {
    extractState.preview = await api('POST', 'components/extract', {
      erCellIds: extractState.cellIds,
      erName: extractState.name,
      erPurpose: extractState.purpose || null,
    });
    extractState.error = null;
  } catch (e) {
    extractState.error = e.message;
  }
  renderExtractModal();
}

function renderExtractModal() {
  const overlay = document.getElementById('extract-modal-overlay');
  if (!overlay || !extractState) return;
  overlay.innerHTML = '';
  const modal = document.createElement('div');
  modal.className = 'ai-modal extract-modal';
  modal.onclick = (e) => e.stopPropagation();
  const h = document.createElement('div');
  h.className = 'extract-head';
  h.textContent =
    (isChartCell(extractState.cellIds[0]) ? 'Save chart as component ' : 'Extract ') +
    'Components.' +
    extractState.name;
  modal.appendChild(h);
  // A chart component takes its table as an argument, so it never needs the
  // cells that load data; offering them only invites pulling them in.
  if (!isChartCell(extractState.cellIds[0])) modal.appendChild(renderExtractCellPicker());
  const p = extractState.preview;
  if (extractState.error) {
    const err = document.createElement('div');
    err.className = 'design-notice';
    err.textContent = extractState.error;
    modal.appendChild(err);
  }
  if (p) {
    for (const w of p.epWarnings) {
      const n = document.createElement('div');
      n.className = 'design-notice';
      if (/export nothing/.test(w)) n.id = 'extract-empty-warning';
      if (/bind with `<-`/.test(w)) n.id = 'extract-bind-warning';
      n.textContent = w;
      modal.appendChild(n);
    }
    const isChart = /^-- Sabela: kind=chart$/m.test(p.epSource);
    if (isChart) modal.appendChild(extractChartNote(p));
    const cols = document.createElement('div');
    cols.className = 'extract-cols';
    cols.append(
      extractPane('Module ' + p.epPath, 'extract-source', p.epSource),
      extractPane('The notebook keeps', 'extract-replacement', p.epReplacement)
    );
    // A chart needs no reading of code to be saved; the code is one click
    // away for whoever wants to check or edit it.
    if (isChart) {
      const fold = document.createElement('details');
      fold.className = 'extract-code';
      fold.open = !!extractState.codeOpen;
      fold.ontoggle = () => (extractState.codeOpen = fold.open);
      const sum = document.createElement('summary');
      sum.textContent = 'Show the code';
      fold.append(sum, cols);
      modal.appendChild(fold);
    } else modal.appendChild(cols);
    const meta = document.createElement('div');
    meta.id = 'extract-meta';
    meta.className = 'design-hint';
    meta.textContent = p.epExports.length
      ? 'exports ' + p.epExports.join(', ')
      : 'exports nothing yet';
    modal.appendChild(meta);
  }
  const actions = document.createElement('div');
  actions.className = 'ai-modal-actions';
  const cancel = document.createElement('button');
  cancel.className = 'secondary';
  cancel.textContent = 'Cancel';
  cancel.onclick = closeExtractModal;
  const accept = document.createElement('button');
  accept.className = 'primary';
  accept.textContent = isChartCell(extractState.cellIds[0]) ? 'Save component' : 'Accept';
  // A module with a top-level `<-` does not compile, and one broken
  // component stops every notebook's kernel, so it cannot be saved.
  const blocked = !!p && p.epWarnings.some((w) => /bind with `<-`/.test(w));
  accept.disabled = !p || blocked;
  if (blocked) {
    const why = document.createElement('div');
    why.className = 'modal-error';
    why.textContent =
      'This cannot be saved as it stands: a component cannot hold the lines above that load or bind data. Untick the cells they come from.';
    modal.appendChild(why);
  }
  accept.onclick = acceptExtract;
  actions.append(cancel, accept);
  modal.appendChild(actions);
  overlay.appendChild(modal);
}

// Which cells go into the module; the first one keeps the call site.
function renderExtractCellPicker() {
  const box = document.createElement('div');
  box.className = 'extract-cells';
  const head = document.createElement('div');
  head.className = 'design-hint';
  head.textContent =
    'Cells that go into the component. Tick another cell only if this one needs what it defines.';
  box.appendChild(head);
  const cells = ((notebook && notebook.nbCells) || []).filter((c) => c.cellType === 'CodeCell');
  for (const c of cells) {
    const row = document.createElement('label');
    row.className = 'extract-cell';
    const cb = document.createElement('input');
    cb.type = 'checkbox';
    cb.checked = extractState.cellIds.includes(c.cellId);
    cb.onchange = () => {
      if (cb.checked) extractState.cellIds.push(c.cellId);
      else extractState.cellIds = extractState.cellIds.filter((id) => id !== c.cellId);
      extractState.cellIds.sort(
        (a, b) => cells.findIndex((x) => x.cellId === a) - cells.findIndex((x) => x.cellId === b)
      );
      refreshExtractPreview();
    };
    const label = document.createElement('span');
    label.textContent = '[' + cellNumberOf(c.cellId) + '] ' + extractCellLabel(c);
    row.append(cb, label);
    box.appendChild(row);
  }
  return box;
}

function extractPane(title, id, text) {
  const pane = document.createElement('div');
  pane.className = 'extract-pane';
  const h = document.createElement('div');
  h.className = 'design-label';
  h.textContent = title;
  const ta = document.createElement('textarea');
  ta.id = id;
  ta.value = text;
  ta.spellcheck = false;
  if (id === 'extract-source') ta.oninput = () => refreshExtractExports(ta.value);
  pane.append(h, ta);
  return pane;
}

async function acceptExtract() {
  if (!extractState || !extractState.preview) return;
  const source = document.getElementById('extract-source').value;
  const replacement = document.getElementById('extract-replacement').value;
  try {
    const nb = await api('POST', 'components/accept', {
      eaCellIds: extractState.cellIds,
      eaModule: extractState.preview.epModule,
      eaSource: source,
      eaReplacement: replacement,
    });
    const savedCell = extractState.cellIds[0];
    const wasChart = isChartCell(savedCell);
    closeExtractModal();
    render(nb);
    // The cell is a component call now: the builder's state for the chart
    // it was no longer applies to it.
    if (designer.cellId === savedCell) closeDesigner();
    if (wasChart && activeTab === 'design') setTimeout(() => openDesigner(savedCell), 300);
    restartReason = 'A component was added, so the kernel restarted to build it';
    setStatus(
      'saved ' + extractState?.preview?.epModule + '; find it under Components and in Visualize',
      'ok'
    );
    if (typeof loadComponents === 'function') loadComponents();
  } catch (e) {
    extractState.error = e.message;
    renderExtractModal();
  }
}

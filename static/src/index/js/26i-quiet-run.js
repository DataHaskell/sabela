// ── Small confirmations ──────────────────────────────────────────
// A cell that ran and printed nothing, and a link pasted into the Data pane.

// The names a quiet cell defined, said under it: without this a cell that
// only binds a value looks the same after running as before.
function noteQuietRun(cellId, outputs, error) {
  const el = document.querySelector(`.cell[data-id="${cellId}"]`);
  if (!el) return;
  const old = el.querySelector('.cell-ran-note');
  if (old) old.remove();
  const shown = (outputs || []).some((o) => o.oiOutput && o.oiOutput.trim());
  const cell = notebook && notebook.nbCells.find((c) => c.cellId === cellId);
  if (shown || (error && error.trim()) || !cell || !(cell.cellSource || '').trim()) return;
  if (/^\s*--\s*cabal:/m.test(cell.cellSource)) return;
  const names = cellBindingNames(cellId);
  const note = document.createElement('div');
  note.className = 'cell-ran-note';
  note.textContent = names.length ? '✓ Ran. Defined ' + names.join(', ') : '✓ Ran. No output';
  el.appendChild(note);
}

// Fetch a dataset by link from the Data pane, the same import the Visualize
// panel offers, without starting a chart.
function renderDataLinkForm() {
  const form = document.createElement('form');
  form.className = 'add-data-form data-link-form';
  const input = document.createElement('input');
  input.type = 'text';
  input.spellcheck = false;
  input.placeholder = 'Paste a link to a CSV or Parquet file';
  input.setAttribute('aria-label', 'Link to a dataset');
  const go = document.createElement('button');
  go.className = 'design-btn';
  go.type = 'submit';
  go.textContent = 'Fetch';
  const err = document.createElement('div');
  err.className = 'modal-error';
  form.onsubmit = async (e) => {
    e.preventDefault();
    const url = input.value.trim();
    if (!url) return;
    go.disabled = true;
    go.textContent = 'Fetching…';
    err.textContent = '';
    try {
      const path = await importDataLink(url);
      setStatus(path + ' added', 'ok');
      await loadDataFiles();
      // Fetched is not loaded: tick it, so the button that loads it is up.
      if (!loadedBindingFor(path)) dataChecked.add(path);
      renderDataList();
      renderDataLoadBar();
      showDataset(path);
    } catch (ex) {
      err.textContent = ex.message;
      go.disabled = false;
      go.textContent = 'Fetch';
    }
  };
  form.append(input, go, err);
  return form;
}

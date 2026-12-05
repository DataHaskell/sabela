// ── The live notebook is never thrown away ───────────────────────
// "Unsaved" means the notebook differs from what was last written to disk,
// however the difference came about: typing, the chart builder, a join, an
// undo. And looking at another file does not drop the notebook: the file is
// shown over it, with a way back that does not go through the disk.

let savedSignature = null;
let previewOpen = false;

function notebookSignature(nb) {
  return (
    nb.nbTitle +
    '\u0000' +
    nb.nbCells.map((c) => c.cellType + c.cellLang + '\u0000' + c.cellSource).join('\u0001')
  );
}

// Called with every notebook the page is given: the first one is what was
// on disk or just loaded; any later difference is a change to save.
function noteNotebookContent(nb) {
  const sig = notebookSignature(nb);
  if (savedSignature === null) savedSignature = sig;
  else if (sig !== savedSignature) unsavedChanges = true;
}

function noteNotebookSaved(nb) {
  savedSignature = notebookSignature(nb);
}

// A notebook was opened from disk: that is the saved state now.
function noteNotebookLoaded(nb) {
  savedSignature = notebookSignature(nb);
  unsavedChanges = false;
}

// Write the notebook now if it has anything unsaved, before leaving it.
async function saveBeforeLeaving() {
  if (notebook && unsavedChanges) await saveNotebook();
}

// The bar over a file opened from a notebook: where you came from, and back.
function previewBackBar(fileName) {
  if (!notebook) return null;
  const bar = document.createElement('div');
  bar.className = 'preview-back';
  const back = document.createElement('button');
  back.className = 'preview-back-btn';
  back.textContent = '← Back to ' + notebook.nbTitle;
  back.title = 'Return to the notebook as you left it';
  back.onclick = backToNotebook;
  const name = document.createElement('span');
  name.className = 'preview-back-name';
  name.textContent = fileName;
  bar.append(back, name);
  return bar;
}

/* Return from a file to the notebook the server still holds: its cells and
their results are as they were, because nothing is read from disk. */
async function backToNotebook() {
  if (activePreviewCm && activePreviewCm._editable && activePreviewCm._dirty)
    await saveArbitraryFile(activePreviewCm);
  activePreviewCm = null;
  const nb = await api('GET', 'notebook');
  render(nb);
  if (typeof refreshPanel === 'function') refreshPanel();
}

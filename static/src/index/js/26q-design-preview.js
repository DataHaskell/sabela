// ── Visualize panel: a live copy of the chart ────────────────────
// The chart being edited is drawn again at the top of the panel, smaller,
// so the controls and their result are seen together. It sits outside the
// part of the panel that is redrawn on every change, and its messages are
// ignored by the notebook, so it is only ever a picture of the cell's chart.

const PREVIEW_HEIGHT = 170;

function designPreviewBox() {
  const panel = document.getElementById('panel-design');
  if (!panel) return null;
  let box = document.getElementById('design-preview');
  if (!box) {
    box = document.createElement('div');
    box.id = 'design-preview';
    panel.prepend(box);
  }
  return box;
}

// The part of the panel that is redrawn from the designer's state.
function designerPanel() {
  const panel = document.getElementById('panel-design');
  if (!panel) return null;
  designPreviewBox();
  let body = document.getElementById('design-body');
  if (!body) {
    body = document.createElement('div');
    body.id = 'design-body';
    panel.appendChild(body);
  }
  return body;
}

function previewCellId() {
  if (reuseForm) return reuseForm.cellId == null ? null : reuseForm.cellId;
  return designer.cellId;
}

// Is this window the preview's? Its chart must not be taken for the cell's.
function isPreviewWindow(win) {
  const frame = document.querySelector('#design-preview iframe');
  return !!frame && frame.contentWindow === win;
}

// The cell's chart markup with its height set for the panel.
function previewContentOf(cell) {
  const item = (cell.cellOutputs || []).find(
    (o) => o.oiMime === 'text/html' && (o.oiOutput || '').includes('sabela-viz-spec')
  );
  if (!item) return null;
  return item.oiOutput.replace(
    /(class="sabela-viz-spec">)([\s\S]*?)(<\/script>)/,
    (whole, open, json, close) => {
      try {
        const payload = JSON.parse(json);
        payload.vegaLite.height = PREVIEW_HEIGHT;
        delete payload.vegaLite.title;
        return open + JSON.stringify(payload).replace(/</g, '\\u003c') + close;
      } catch (_e) {
        return whole;
      }
    }
  );
}

function updateDesignPreview() {
  const box = designPreviewBox();
  if (!box) return;
  const id = previewCellId();
  const cell = id == null ? null : notebook && notebook.nbCells.find((c) => c.cellId === id);
  const content = cell ? previewContentOf(cell) : null;
  if (!content) {
    box.innerHTML = '';
    box._shown = null;
    box.style.display = 'none';
    return;
  }
  box.style.display = '';
  if (box._shown === content) return;
  box._shown = content;
  // Hold the height while the new drawing comes in, so the panel below does
  // not jump up and back.
  if (box.offsetHeight) box.style.minHeight = box.offsetHeight + 'px';
  setTimeout(() => (box.style.minHeight = ''), 1500);
  box.innerHTML = '';
  const holder = document.createElement('div');
  box.appendChild(holder);
  renderMimeOutput(holder, content, 'text/html');
}

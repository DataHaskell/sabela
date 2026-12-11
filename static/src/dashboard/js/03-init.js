// ── Initialization ───────────────────────────────────────────────
async function init() {
  if (isStatic) {
    notebookData = window.__SABELA_STATIC__;
    document.getElementById('edit-link').style.display = 'none';
    document.getElementById('export-btn').style.display = 'none';
  } else {
    const resp = await fetch('/api/notebook');
    notebookData = await resp.json();
  }
  renderDashboard(notebookData);
  setupDownloadMd();
  if (!isStatic) connectSSE();
  // Opened with ?print=1 — let layout settle (iframes report heights, fonts
  // load), then drop straight into the print dialog.
  if (autoPrint) requestAnimationFrame(() => setTimeout(printToPdf, 300));
}

// Reconstruct runnable markdown from notebook cells when a static export
// predates embedded __SABELA_MARKDOWN__.
function notebookCellsToMarkdown(nb) {
  const cells = (nb && nb.nbCells) || [];
  return (
    cells
      .map((c) => {
        if (c.cellType === 'CodeCell') {
          const lang = (c.cellLang || 'haskell').toLowerCase();
          return '```' + lang + '\n' + (c.cellSource || '') + '\n```';
        }
        return c.cellSource || '';
      })
      .join('\n\n') + '\n'
  );
}

// Offer the full notebook markdown for download so any reader can run it
// themselves in Sabela, in both dashboard and notebook/share views.
function setupDownloadMd() {
  const actions = document.getElementById('header-actions');
  if (!actions || document.getElementById('dl-md-btn')) return;
  const md = isStatic
    ? window.__SABELA_MARKDOWN__ || notebookCellsToMarkdown(notebookData)
    : null;
  if (isStatic && !md) return;
  const btn = document.createElement('button');
  btn.id = 'dl-md-btn';
  btn.textContent = 'Download .md';
  btn.title = 'Download the full notebook as Markdown to run it yourself';
  btn.addEventListener('click', () => {
    if (!isStatic) {
      window.location.href = '/api/export/markdown';
      return;
    }
    const title = (notebookData && notebookData.nbTitle) || 'notebook.md';
    const name = /\.md$/.test(title) ? title.split('/').pop() : 'notebook.md';
    const blob = new Blob([md], { type: 'text/markdown' });
    const a = document.createElement('a');
    a.href = URL.createObjectURL(blob);
    a.download = name;
    document.body.appendChild(a);
    a.click();
    setTimeout(() => {
      URL.revokeObjectURL(a.href);
      a.remove();
    }, 0);
  });
  actions.insertBefore(btn, actions.firstChild);
}

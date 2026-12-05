// ── Design panel: whose cell is it ───────────────────────────────

// Server verdict on whether the bound cell is still the builder's to rewrite.
async function designerCheckOwnership() {
  if (designer.cellId == null || !designer.spec) return;
  try {
    const res = await api('POST', 'viz/source', {
      vsrSpec: designer.spec,
      vsrData: designer.source ? printChartData(designer.source) : undefined,
      vsrCellId: designer.cellId,
    });
    designer.ownership = res.vsOwnership;
    designer.message = res.vsMessage;
    designer.blocked = res.vsOwnership === 'edited';
    if (!designer.source && res.vsDataExpr && res.vsDataExpr !== '_data')
      designer.source = {
        kind: 'binding',
        ref: res.vsDataExpr,
        label: res.vsDataExpr,
        columns: designer.columns,
      };
    renderDesigner();
  } catch (_e) {
    /* offline; the panel still shows the spec */
  }
}

/* With the Visualize panel open, selecting another chart shows that chart
in the panel. Only charts: selecting a cell of code or text leaves the panel
on the chart being worked on, and nothing half-done (a join, a filter being
chosen) is interrupted. */
function designerFollow(cellId) {
  const panel = document.getElementById('right-panel');
  if (activeTab !== 'design' || !panel || panel.classList.contains('collapsed')) return;
  if (joinForm || designer.filterEdit) return;
  if (designer.cellId === cellId || (reuseForm && reuseForm.cellId === cellId)) return;
  const cell = notebook && notebook.nbCells.find((c) => c.cellId === cellId);
  if (!cell || objectKindOf(cell) !== 'chart') return;
  openDesigner(cellId);
}

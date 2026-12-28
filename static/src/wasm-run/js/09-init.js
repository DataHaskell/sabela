// ── Bootstrap: wire everything up on DOMContentLoaded ────────────────────

function initWasmRun() {
  // Dashboard shares intentionally omit code cells; skip mounting the runner.
  if (typeof renderMode !== 'undefined' && renderMode === 'dashboard') return;
  const { source, slug } = readSourceIsland();
  const cells = parseHaskellCells(source);
  if (cells.length === 0) return; // nothing runnable (prose-only share)

  injectRunStyles();
  const controls = mountCellControls(cells);
  if (controls.length === 0) return;

  SwasmState.controls = controls;
  SwasmState.slug = slug;

  // Reactive: a Run click re-runs the cell + its active dependents; so does an
  // edit, after a short quiet period. Only affected cells re-run (dependency
  // scoped), each ~90ms against the warm persistent session.
  let editTimer = null;
  controls.forEach((ctrl, idx) => {
    ctrl.runBtn.addEventListener('click', () => {
      if (editTimer) clearTimeout(editTimer);
      recompute(idx);
    });
    ctrl.textarea.addEventListener('input', () => {
      if (editTimer) clearTimeout(editTimer);
      editTimer = setTimeout(() => recompute(idx), 700);
    });
  });

  // Widget bridge: controls inside output iframes post `{ type: 'widget',
  // cellId, name, value }`. Debounce rapid slider drags so intermediate ticks
  // coalesce while keeping reactive updates snappy (~120ms, no :reload).
  let widgetTimer = null;
  window.addEventListener('message', (e) => {
    const d = e.data;
    if (!d || d.type !== 'widget' || typeof d.name !== 'string') return;
    const cid = Number(d.cellId);
    if (!Number.isFinite(cid)) return;
    if (typeof SwasmWidgets !== 'undefined') SwasmWidgets.set(d.name, String(d.value ?? ''));
    if (widgetTimer) clearTimeout(widgetTimer);
    widgetTimer = setTimeout(() => recomputeFromWidget(cid, d.name, d.value ?? ''), 80);
  });

  // Start warming the MicroHs session immediately on page load so both the
  // WASM boot (~470ms) and Prelude warmup (~1.7s) finish before the first Run.
  MhsEngine.load().catch(() => {});
}

if (document.readyState === 'loading') {
  document.addEventListener('DOMContentLoaded', initWasmRun);
} else {
  initWasmRun();
}

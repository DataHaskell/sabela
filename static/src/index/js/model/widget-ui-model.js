// ── TEA Model: Two-tier committed widget UI state ────────────────
// Holds committed presentation state lifted out of sandboxed output iframes
// (table sort/query/page/selection, scatter pan/zoom/selection, text cursor)
// so widget UI survives cell re-renders and iframe reloads cleanly.

function widgetUiEmpty() {
  return {};
}

function widgetUiKey(cellId, widgetId) {
  return String(cellId) + '::' + String(widgetId || 'default');
}

function widgetUiLookup(map, cellId, widgetId) {
  if (!map) return null;
  const entry = map[widgetUiKey(cellId, widgetId)];
  return entry || null;
}

function widgetUiPut(map, cellId, widgetId, kind, state) {
  const key = widgetUiKey(cellId, widgetId);
  const prev = (map && map[key]) || null;
  const mergedState = Object.assign({}, prev ? prev.state : null, state);
  return Object.assign({}, map, {
    [key]: {
      cellId: Number(cellId),
      widgetId: String(widgetId || 'default'),
      kind: kind || (prev ? prev.kind : 'widget'),
      state: mergedState,
    },
  });
}

function widgetUiDropCell(map, cellId) {
  if (!map) return {};
  const prefix = String(cellId) + '::';
  const next = {};
  for (const key of Object.keys(map)) {
    if (!key.startsWith(prefix)) next[key] = map[key];
  }
  return next;
}

// ── TEA Update: Pure two-tier widget UI reducer ──────────────────
// Pure function: widgetUiUpdate(widgetUi, msg) -> { widgetUi, cmds }
// Commits presentation state into host memory and emits HydrateWidget commands
// whenever a freshly mounted output iframe announces WidgetReady.

function widgetUiUpdate(widgetUi, msg) {
  if (!msg || !msg.type) return { widgetUi, cmds: [] };

  switch (msg.type) {
    case 'WidgetUiCommit': {
      if (msg.cellId == null || !msg.state || typeof msg.state !== 'object') {
        return { widgetUi, cmds: [] };
      }
      const next = widgetUiPut(widgetUi, msg.cellId, msg.widgetId, msg.kind, msg.state);
      return { widgetUi: next, cmds: [] };
    }

    case 'WidgetReady': {
      if (msg.cellId == null) return { widgetUi, cmds: [] };
      const saved = widgetUiLookup(widgetUi, msg.cellId, msg.widgetId);
      if (!saved) return { widgetUi, cmds: [] };
      return {
        widgetUi,
        cmds: [
          {
            type: 'HydrateWidget',
            cellId: saved.cellId,
            widgetId: saved.widgetId,
            kind: saved.kind,
            state: saved.state,
          },
        ],
      };
    }

    case 'CellCleared': {
      if (msg.cellId == null) return { widgetUi, cmds: [] };
      return { widgetUi: widgetUiDropCell(widgetUi, msg.cellId), cmds: [] };
    }

    case 'NotebookReset':
      return { widgetUi: widgetUiEmpty(), cmds: [] };

    default:
      return { widgetUi, cmds: [] };
  }
}

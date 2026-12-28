// ── TEA Update: Pure mobile interaction transitions ──────────────
// Pure function: mobileUpdate(model, msg) -> { model, cmds }
// Never mutates its input and performs zero DOM/network/timer I/O.

function mobileUpdate(model, msg) {
  if (!msg || !msg.type) return { model, cmds: [] };

  switch (msg.type) {
    case 'SetMode': {
      const nextMode = msg.mode === 'reading' ? 'reading' : 'editing';
      if (model.mode === nextMode && nextMode === 'editing') return { model, cmds: [] };
      const closing = nextMode === 'reading';
      const next = Object.assign({}, model, {
        mode: nextMode,
        focusedCellId: closing ? null : model.focusedCellId,
        insertSheetAfterId: closing ? null : model.insertSheetAfterId,
      });
      const cmds = [{ type: 'SyncMobileMode', mode: nextMode }];
      if (closing && model.focusedCellId != null) cmds.push({ type: 'CloseFocusedEditorDom' });
      return { model: next, cmds };
    }

    case 'ToggleMode': {
      const nextMode = model.mode === 'reading' ? 'editing' : 'reading';
      return mobileUpdate(model, { type: 'SetMode', mode: nextMode });
    }

    case 'OpenFocusedEditor': {
      if (msg.cellId == null || Number.isNaN(Number(msg.cellId))) return { model, cmds: [] };
      const cellId = Number(msg.cellId);
      const next = Object.assign({}, model, {
        mode: 'editing',
        focusedCellId: cellId,
        insertSheetAfterId: null,
        wasmSheetOpen: false,
      });
      return {
        model: next,
        cmds: [
          { type: 'SyncMobileMode', mode: 'editing' },
          { type: 'OpenFocusedEditorDom', cellId },
        ],
      };
    }

    case 'CloseFocusedEditor': {
      if (model.focusedCellId == null) return { model, cmds: [] };
      const prevId = model.focusedCellId;
      const next = Object.assign({}, model, { focusedCellId: null });
      return { model: next, cmds: [{ type: 'CloseFocusedEditorDom', cellId: prevId }] };
    }

    case 'ToggleSoftWrap': {
      const softWrap = msg.value == null ? !model.softWrap : !!msg.value;
      if (softWrap === model.softWrap) return { model, cmds: [] };
      return {
        model: Object.assign({}, model, { softWrap }),
        cmds: [{ type: 'ApplySoftWrap', softWrap }],
      };
    }

    case 'OpenInsertSheet': {
      const afterId = msg.afterId == null ? -1 : Number(msg.afterId);
      return {
        model: Object.assign({}, model, {
          insertSheetAfterId: afterId,
          wasmSheetOpen: false,
        }),
        cmds: [{ type: 'SyncInsertSheet', afterId }],
      };
    }

    case 'CloseInsertSheet': {
      if (model.insertSheetAfterId == null) return { model, cmds: [] };
      return {
        model: Object.assign({}, model, { insertSheetAfterId: null }),
        cmds: [{ type: 'SyncInsertSheet', afterId: null }],
      };
    }

    case 'ToggleWasmSheet': {
      const wasmSheetOpen = msg.open == null ? !model.wasmSheetOpen : !!msg.open;
      if (wasmSheetOpen === model.wasmSheetOpen) return { model, cmds: [] };
      return {
        model: Object.assign({}, model, {
          wasmSheetOpen,
          insertSheetAfterId: wasmSheetOpen ? null : model.insertSheetAfterId,
        }),
        cmds: [{ type: 'SyncWasmSheet', open: wasmSheetOpen }],
      };
    }

    case 'NotebookLoaded': {
      const nextMode = msg.isPublic ? 'reading' : model.mode;
      const hadFocused = model.focusedCellId != null;
      const next = Object.assign({}, model, {
        mode: nextMode,
        focusedCellId: null,
        insertSheetAfterId: null,
        wasmSheetOpen: false,
      });
      const cmds = [{ type: 'SyncMobileMode', mode: nextMode }];
      if (hadFocused) cmds.push({ type: 'CloseFocusedEditorDom' });
      return { model: next, cmds };
    }

    default:
      return { model, cmds: [] };
  }
}

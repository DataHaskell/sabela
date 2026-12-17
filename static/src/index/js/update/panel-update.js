// ── TEA Update: Pure right-panel state transitions ───────────────
// Pure function: panelUpdate(model, msg) -> { model, cmds }
// Never mutates its input (verified under deepFreeze in panel-update-test.mjs)
// and performs zero DOM or network I/O directly.

function panelUpdate(model, msg) {
  if (!msg || !msg.type) return { model, cmds: [] };

  switch (msg.type) {
    case 'OpenDesign': {
      const nextDesign = Object.assign({}, initialDesignState(), {
        cellId: msg.cellId == null ? null : msg.cellId,
        afterId: msg.afterId == null ? null : msg.afterId,
        spec: msg.spec || null,
        source: msg.source || null,
        columns: msg.columns ? msg.columns.slice() : [],
        markAsked: msg.markAsked == null ? null : msg.markAsked,
        asked: msg.asked !== false,
        sources: model.design ? model.design.sources.slice() : [],
      });
      return {
        model: { mode: 'design', design: nextDesign, join: null, reuse: null },
        cmds: [{ type: 'RefreshSources' }],
      };
    }

    case 'CloseDesign': {
      const cleared = Object.assign({}, model.design, {
        cellId: null,
        spec: null,
        source: null,
        columns: [],
        typeChange: null,
        note: null,
        awaiting: null,
        filterEdit: null,
      });
      return {
        model: { mode: 'idle', design: cleared, join: null, reuse: null },
        cmds: [{ type: 'CancelApplyTimer' }],
      };
    }

    case 'OpenJoin': {
      const join = makeJoinState(msg.left, msg.right, msg.how);
      return {
        model: { mode: 'join', design: model.design, join, reuse: null },
        cmds: [{ type: 'LoadJoinColumns', left: join.left, right: join.right }],
      };
    }

    case 'CloseJoin': {
      const nextMode = model.design && model.design.source ? 'design' : 'idle';
      return {
        model: { mode: nextMode, design: model.design, join: null, reuse: null },
        cmds: [],
      };
    }

    case 'OpenReuse': {
      const reuse = Object.assign({}, msg.reuse);
      return {
        model: { mode: 'reuse', design: model.design, join: null, reuse },
        cmds: reuse.table ? [{ type: 'LoadReuseColumns', table: reuse.table }] : [],
      };
    }

    case 'CloseReuse': {
      return {
        model: { mode: 'design', design: model.design, join: null, reuse: null },
        cmds: [],
      };
    }

    case 'SetSources': {
      const sources = Array.isArray(msg.sources) ? msg.sources.slice() : [];
      return {
        model: Object.assign({}, model, {
          design: Object.assign({}, model.design, { sources }),
        }),
        cmds: [],
      };
    }

    case 'SetColumns': {
      const cur = model.design;
      if (!cur || !cur.source || cur.source.ref !== msg.sourceRef) {
        return { model, cmds: [] };
      }
      const columns = Array.isArray(msg.columns) ? msg.columns.slice() : [];
      const nextDesign = Object.assign({}, cur, {
        columns,
        awaiting: columns.length ? null : cur.awaiting,
        source: Object.assign({}, cur.source, { columns }),
      });
      return {
        model: Object.assign({}, model, { design: nextDesign }),
        cmds: columns.length ? [{ type: 'ScheduleApply', delay: 0 }] : [],
      };
    }

    case 'SetOwnership': {
      const nextDesign = Object.assign({}, model.design, {
        ownership: msg.ownership || null,
        message: msg.message || '',
        blocked: !!msg.blocked,
      });
      return {
        model: Object.assign({}, model, { design: nextDesign }),
        cmds: [],
      };
    }

    case 'SetNote': {
      const nextDesign = Object.assign({}, model.design, { note: msg.note || null });
      return {
        model: Object.assign({}, model, { design: nextDesign }),
        cmds: [],
      };
    }

    default:
      return { model, cmds: [] };
  }
}

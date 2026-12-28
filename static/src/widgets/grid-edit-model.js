// ── Grid edit model: op log, validation, dirty tracking ──────────
// Pure data transformations for editable tables. No DOM: every function takes
// plain rows/columns/ops and returns new values so it can be tested standalone.

function sabelaGridParseOps(raw) {
  if (!raw) return [];
  let parsed = raw;
  if (typeof raw === 'string') {
    try {
      parsed = JSON.parse(raw);
    } catch (_e) {
      return [];
    }
  }
  const list = Array.isArray(parsed) ? parsed : parsed && Array.isArray(parsed.ops) ? parsed.ops : [];
  return list.filter(sabelaGridValidOp);
}

function sabelaGridValidOp(op) {
  if (!op || typeof op !== 'object') return false;
  if (op.op === 'set') return Number.isInteger(op.row) && Number.isInteger(op.col);
  if (op.op === 'add') return op.values == null || Array.isArray(op.values);
  if (op.op === 'dup' || op.op === 'del') return Number.isInteger(op.row);
  return false;
}

function sabelaGridSerializeOps(ops) {
  return JSON.stringify({ ops: ops || [] });
}

function sabelaGridPushOp(ops, op) {
  const next = (ops || []).slice();
  if (op.op === 'set' && next.length > 0) {
    const prev = next[next.length - 1];
    if (prev.op === 'set' && prev.row === op.row && prev.col === op.col) {
      next[next.length - 1] = op;
      return next;
    }
  }
  next.push(op);
  return next;
}

function sabelaGridShiftSet(set, pivot, delta, dropExact) {
  const out = new Set();
  for (const r of set) {
    if (dropExact && r === pivot) continue;
    out.add(r > pivot ? r + delta : r);
  }
  return out;
}

function sabelaGridShiftDirty(dirty, pivot, delta, dropExact) {
  const out = new Set();
  for (const key of dirty) {
    const sep = key.indexOf(':');
    const r = Number(key.slice(0, sep));
    const c = key.slice(sep + 1);
    if (dropExact && r === pivot) continue;
    out.add((r > pivot ? r + delta : r) + ':' + c);
  }
  return out;
}

function sabelaGridFitRow(values, colCount) {
  const row = new Array(colCount).fill('');
  const src = Array.isArray(values) ? values : [];
  for (let i = 0; i < colCount && i < src.length; i++) {
    row[i] = String(src[i] ?? '');
  }
  return row;
}

function sabelaGridApplyOps(baseRows, colCount, ops) {
  const rows = (baseRows || []).map((r) => sabelaGridFitRow(r, colCount));
  let dirtyCells = new Set();
  let addedRows = new Set();
  for (const op of ops || []) {
    if (op.op === 'set') {
      if (op.row >= 0 && op.row < rows.length && op.col >= 0 && op.col < colCount) {
        rows[op.row][op.col] = String(op.val ?? '');
        dirtyCells.add(op.row + ':' + op.col);
      }
    } else if (op.op === 'add') {
      rows.push(sabelaGridFitRow(op.values, colCount));
      addedRows.add(rows.length - 1);
    } else if (op.op === 'dup') {
      if (op.row >= 0 && op.row < rows.length) {
        const copy = rows[op.row].slice();
        rows.splice(op.row + 1, 0, copy);
        dirtyCells = sabelaGridShiftDirty(dirtyCells, op.row, 1, false);
        addedRows = sabelaGridShiftSet(addedRows, op.row, 1, false);
        addedRows.add(op.row + 1);
      }
    } else if (op.op === 'del') {
      if (op.row >= 0 && op.row < rows.length) {
        rows.splice(op.row, 1);
        dirtyCells = sabelaGridShiftDirty(dirtyCells, op.row, -1, true);
        addedRows = sabelaGridShiftSet(addedRows, op.row, -1, true);
      }
    }
  }
  return { rows, dirtyCells, addedRows };
}

function sabelaGridColExpectation(col) {
  const ty = (col && col.type ? col.type : '').trim();
  const isMaybe = /^Maybe\s+/.test(ty);
  const inner = isMaybe ? ty.replace(/^Maybe\s+/, '').replace(/^\((.*)\)$/, '$1').trim() : ty;
  if (/^(Int|Integer|Word)$/.test(inner)) return { kind: 'int', strict: !isMaybe };
  if (/^(Double|Float)$/.test(inner)) return { kind: 'num', strict: !isMaybe };
  if (inner === 'Bool') return { kind: 'bool', strict: !isMaybe };
  if (inner) return { kind: 'str', strict: false };
  return { kind: (col && col.kind) || 'str', strict: false };
}

function sabelaGridValidateCell(val, col) {
  const raw = String(val ?? '');
  const t = raw.trim();
  const exp = sabelaGridColExpectation(col);
  if (t === '') {
    if (exp.strict && exp.kind !== 'str') {
      return { ok: false, msg: 'Required (' + (col.type || exp.kind) + ')' };
    }
    return { ok: true, value: '' };
  }
  if (exp.kind === 'int') {
    return /^[-+]?\d+$/.test(t)
      ? { ok: true, value: t }
      : { ok: false, msg: 'Expected integer' };
  }
  if (exp.kind === 'num') {
    return Number.isFinite(Number(t))
      ? { ok: true, value: t }
      : { ok: false, msg: 'Expected number' };
  }
  if (exp.kind === 'bool') {
    if (/^true$/i.test(t)) return { ok: true, value: 'True' };
    if (/^false$/i.test(t)) return { ok: true, value: 'False' };
    return { ok: false, msg: 'Expected True or False' };
  }
  return { ok: true, value: raw };
}

function sabelaGridIsMultiline(val) {
  const s = String(val ?? '');
  return s.includes('\n') || s.length > 90;
}

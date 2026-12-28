// ── In-browser Sabela WASM backend: reactive MicroHs execution ───────────
//
// Runs code cells in WasmNbState.notebook through MhsEngine (Web Worker) and
// emits standard Sabela SSE events (`sessionStatus`, `cellUpdating`,
// `cellResult`, `executionDone`) so `static/index.html` renders outputs,
// errors, widgets, and status indicators natively.

// Semantic normalization for Haskell cells: strip comments (preserving
// pragmas `{-# ... #-}` and `-- cabal:` directives), trim trailing spaces,
// and collapse blank lines while preserving significant indentation.
function wasmNormalizeHaskell(src) {
  let out = '';
  let i = 0;
  const n = src.length;
  let inStr = false;
  let blockDepth = 0;
  let inPragma = false;
  while (i < n) {
    const ch = src[i];
    const next = src[i + 1];
    if (inStr) {
      out += ch;
      if (ch === '\\' && i + 1 < n) {
        out += next;
        i += 2;
        continue;
      }
      if (ch === '"') inStr = false;
      i++;
      continue;
    }
    if (blockDepth > 0) {
      if (ch === '{' && next === '-') {
        blockDepth++;
        i += 2;
      } else if (ch === '-' && next === '}') {
        blockDepth--;
        i += 2;
      } else {
        i++;
      }
      continue;
    }
    if (inPragma) {
      out += ch;
      if (ch === '#' && next === '-' && src[i + 2] === '}') {
        out += '-}';
        inPragma = false;
        i += 3;
        continue;
      }
      i++;
      continue;
    }
    if (ch === '"') {
      inStr = true;
      out += ch;
      i++;
      continue;
    }
    if (ch === '{' && next === '-') {
      if (src[i + 2] === '#') {
        inPragma = true;
        out += '{-#';
        i += 3;
      } else {
        blockDepth = 1;
        i += 2;
      }
      continue;
    }
    if (ch === '-' && next === '-') {
      const eol = src.indexOf('\n', i);
      const line = eol < 0 ? src.slice(i) : src.slice(i, eol);
      if (/^--\s*cabal:/i.test(line)) {
        out += line;
      }
      i = eol < 0 ? n : eol;
      continue;
    }
    out += ch;
    i++;
  }
  return out
    .split('\n')
    .map((l) => l.replace(/[ \t]+$/, ''))
    .filter((l) => l.length > 0)
    .join('\n');
}

function wasmComputeFingerprints(live, fwdDeps, storeExpr) {
  const memo = new Map();
  const norm = live.map((c) => wasmNormalizeHaskell(c.code));
  const visit = (idx, stack) => {
    if (memo.has(idx)) return memo.get(idx);
    if (stack.has(idx)) return 'cycle:' + idx;
    stack.add(idx);
    const deps = [...(fwdDeps.get(idx) || [])].sort((a, b) => a - b);
    const depFps = deps.map((d) => d + '=' + visit(d, stack)).join('|');
    const usesW = typeof WIDGETS_RE !== 'undefined' && WIDGETS_RE.test(live[idx].code);
    const fp = norm[idx] + '\x1e' + depFps + (usesW ? '\x1e' + storeExpr : '');
    stack.delete(idx);
    memo.set(idx, fp);
    return fp;
  };
  for (let i = 0; i < live.length; i++) visit(i, new Set());
  return memo;
}

function wasmScheduleRun(cellIds) {
  const running = WasmNbState.runningSources;
  for (const id of cellIds) {
    if (WasmNbState.busy && running && running.has(id)) {
      const c = wasmFindCell(id);
      if (c && running.get(id) === c.cellSource) continue;
    }
    WasmNbState.pendingRoots.add(id);
  }
  if (WasmNbState.busy) return;
  WasmNbState.busy = true;
  const roots = new Set(WasmNbState.pendingRoots);
  WasmNbState.pendingRoots.clear();
  WasmNbState.runningSources = new Map();
  for (const id of roots) {
    const c = wasmFindCell(id);
    if (c) WasmNbState.runningSources.set(id, c.cellSource);
  }
  WasmNbState.runPromise = wasmRunCells(roots).finally(() => {
    WasmNbState.busy = false;
    WasmNbState.runningSources = null;
    if (WasmNbState.pendingRoots.size) wasmScheduleRun([]);
  });
}

// Ensure all code cells have fresh outputs (awaits any in-flight run and only
// runs cells that haven't produced output yet or are marked dirty).
function wasmHasPendingCells() {
  if (WasmNbState.busy) return true;
  return wasmCodeCells().some(
    (c) => c.cellDirty || (!isDeclarationCell(c.cellSource) && c.cellOutputs.length === 0 && !c.cellError)
  );
}

async function wasmEnsureRunAll() {
  if (WasmNbState.busy && WasmNbState.runPromise) {
    await WasmNbState.runPromise;
  }
  const missing = wasmCodeCells()
    .filter((c) => c.cellDirty || (!isDeclarationCell(c.cellSource) && c.cellOutputs.length === 0 && !c.cellError))
    .map((c) => c.cellId);
  if (missing.length === 0) return;
  wasmScheduleRun(missing);
  if (WasmNbState.runPromise) await WasmNbState.runPromise;
}

async function wasmRunCells(rootIds) {
  const codeCells = wasmCodeCells();
  if (codeCells.length === 0) {
    wasmEmitSSE({ type: 'executionDone' });
    return;
  }

  // Build 0-based index views for buildDeps / assembleModule from 04-program.js.
  const idToIdx = new Map();
  const idxToCell = [];
  const live = codeCells.map((c, idx) => {
    idToIdx.set(c.cellId, idx);
    idxToCell.push(c);
    return { index: idx, code: c.cellSource };
  });

  const { revDeps, fwdDeps } = buildDeps(live);
  const affectedIdx = new Set();
  for (const cid of rootIds) {
    const idx = idToIdx.get(cid);
    if (idx === undefined) continue;
    for (const d of affectedFrom(idx, revDeps)) affectedIdx.add(d);
  }
  if (affectedIdx.size === 0) {
    wasmEmitSSE({ type: 'executionDone' });
    return;
  }

  if (!WasmNbState.cellCache) WasmNbState.cellCache = new Map();
  const storeSnap = widgetStoreHaskellExpr();
  const fps = wasmComputeFingerprints(live, fwdDeps, storeSnap);
  const runIdx = new Set();
  for (const i of affectedIdx) {
    const cell = idxToCell[i];
    const cached = WasmNbState.cellCache.get(cell.cellId);
    const hasFreshCache = cached && cached.fp === fps.get(i) && !cached.error && !cell.cellDirty;
    if (hasFreshCache) {
      wasmEmitSSE({ type: 'cellCache', cellId: cell.cellId, status: 'hit', detail: 'unchanged' });
    } else {
      runIdx.add(i);
    }
  }
  if (runIdx.size === 0) {
    wasmEmitSSE({ type: 'executionDone' });
    return;
  }

  if (!MhsEngine.available) {
    wasmEmitSSE({ type: 'sessionStatus', state: 'starting', message: 'Starting MicroHs WASM…' });
  }
  try {
    await MhsEngine.load();
    wasmEmitSSE({ type: 'sessionStatus', state: 'ready', message: 'MicroHs WASM ready' });
  } catch (err) {
    for (const i of runIdx) {
      const cell = idxToCell[i];
      cell.cellError = String(err.message || err);
      wasmEmitSSE({ type: 'cellResult', cellId: cell.cellId, outputs: [], error: cell.cellError });
    }
    wasmEmitSSE({ type: 'executionDone' });
    return;
  }

  const forkIdx = new Set([...runIdx].filter((i) => cellNeedsFork(live[i].code)));
  // Always compile every runnable cell's `_sabela_val_i` into `SabelaCells.hs`
  // so partial cell runs and widget ticks never lose another cell's binding or
  // trigger unnecessary `:reload`s, while still only evaluating `runIdx`.
  const allRunnable = live
    .filter((c) => !cellNeedsFork(c.code))
    .map((c) => c.index);
  const allRunnableSet = new Set(allRunnable);
  const runnable = allRunnable;

  for (const i of runIdx) {
    const cell = idxToCell[i];
    if (forkIdx.has(i)) {
      const msg =
        'This cell requires a full GHC kernel (unsupported package or extension in MicroHs WASM).';
      cell.cellOutputs = [];
      cell.cellError = msg;
      wasmEmitSSE({ type: 'cellResult', cellId: cell.cellId, outputs: [], error: msg });
    } else {
      wasmEmitSSE({ type: 'cellUpdating', cellId: cell.cellId });
    }
  }

  if (runnable.length === 0) {
    wasmEmitSSE({ type: 'executionDone' });
    return;
  }

  const mod = assembleModule(live, runnable, allRunnableSet);
  if (WasmNbState.lastCompiledSource !== mod.source) {
    const loadRes = await MhsEngine.loadModule('SabelaCells', mod.source);
    if (loadRes.err && loadRes.err.trim()) {
      WasmNbState.compiledEvalCells = new Set();
      WasmNbState.lastCompiledSource = null;
      const errByIdx = mapModuleErrors(loadRes.err, mod.lineMap);
      const anyMatched = [...runIdx].some((i) => !forkIdx.has(i) && errByIdx.has(i));
      const fallback = (errByIdx.get(-1) || []).join('\n') || loadRes.err;
      for (const i of runIdx) {
        if (forkIdx.has(i)) continue;
        const cell = idxToCell[i];
        const errText = errByIdx.has(i)
          ? errByIdx.get(i).join('\n')
          : anyMatched
            ? null
            : fallback;
        cell.cellOutputs = [];
        cell.cellError = errText;
        WasmNbState.cellCache.delete(cell.cellId);
        wasmEmitSSE({ type: 'cellResult', cellId: cell.cellId, outputs: [], error: errText });
      }
      wasmEmitSSE({ type: 'executionDone' });
      return;
    }
    WasmNbState.lastCompiledSource = mod.source;
  }

  const evalSet = new Set(mod.evalCells);
  WasmNbState.compiledEvalCells = evalSet;
  const usesWidgets =
    mod.source.includes('import Sabela.Widgets') || mod.source.includes('import Sabela.Notebook');
  if (usesWidgets && !WasmNbState.widgetImportsReady) {
    await MhsEngine.feed([
      'import Data.IORef (writeIORef)',
      'import Sabela.Widgets (_sabelaCellIdRef, _sabelaWidgetRef)',
    ]);
    WasmNbState.widgetImportsReady = true;
  }
  const storeExpr = usesWidgets ? storeSnap : '[]';
  for (const i of [...runIdx].sort((a, b) => a - b)) {
    if (forkIdx.has(i)) continue;
    const cell = idxToCell[i];
    if (!evalSet.has(i)) {
      cell.cellOutputs = [];
      cell.cellError = null;
      cell.cellDirty = false;
      WasmNbState.cellCache.set(cell.cellId, { fp: fps.get(i), outputs: [], error: null });
      wasmEmitSSE({ type: 'cellResult', cellId: cell.cellId, outputs: [], error: null });
      continue;
    }
    const cellUsesWidget = typeof WIDGETS_RE !== 'undefined' && WIDGETS_RE.test(cell.cellSource);
    let res;
    try {
      res =
        usesWidgets && cellUsesWidget
          ? await MhsEngine.feedIO(
              'writeIORef _sabelaCellIdRef ' +
                JSON.stringify(String(cell.cellId)) +
                ' >> writeIORef _sabelaWidgetRef ' +
                storeExpr +
                ' >> _sabela_val_' +
                i
            )
          : await MhsEngine.feed(['_sabela_val_' + i]);
    } catch (err) {
      res = { out: '', err: String(err && err.message ? err.message : err) };
    }
    const outputs = parseMimeOutputs(res.out);
    const errText = res.err && res.err.trim() ? res.err : null;
    cell.cellOutputs = outputs;
    cell.cellError = errText;
    cell.cellDirty = false;
    if (!errText) {
      WasmNbState.cellCache.set(cell.cellId, { fp: fps.get(i), outputs, error: null });
    } else {
      WasmNbState.cellCache.delete(cell.cellId);
    }
    wasmEmitSSE({ type: 'cellResult', cellId: cell.cellId, outputs, error: errText });
  }
  wasmEmitSSE({ type: 'executionDone' });
}

async function wasmHandleWidget(wuCellId, wuName, wuValue) {
  SwasmWidgets.set(wuName, String(wuValue));
  if (!MhsEngine.available) return;
  if (WasmNbState.busy) {
    // Coalesce rapid drags: never drop the latest slider value.
    WasmNbState.pendingWidget = { wuCellId, wuName, wuValue };
    return;
  }
  const codeCells = wasmCodeCells();
  const idToIdx = new Map();
  const live = codeCells.map((c, idx) => {
    idToIdx.set(c.cellId, idx);
    return { index: idx, code: c.cellSource };
  });
  const srcIdx = idToIdx.get(wuCellId);
  const { revDeps, fwdDeps } = buildDeps(live);
  const depSet = srcIdx !== undefined ? affectedFrom(srcIdx, revDeps) : new Set();
  const quoted = JSON.stringify(wuName);
  const scatterCallRe = new RegExp(
    'scatterSelect(?:With)?\\s+' + quoted.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
  );
  const isScatterSelf = (src) => scatterCallRe.test(src);
  const downstream = codeCells
    .map((c, idx) => ({ cell: c, idx }))
    .filter(
      ({ cell, idx }) =>
        !cellNeedsFork(cell.cellSource) &&
        (cell.cellId === wuCellId
          ? cell.cellSource.includes('mkWidget') && !isScatterSelf(cell.cellSource)
          : depSet.has(idx) || cell.cellSource.includes(quoted))
    );
  if (downstream.length === 0) return;

  // If any downstream cell's _sabela_val_i isn't in the currently loaded
  // SabelaCells module (e.g. after a partial cell re-run), recompile it first.
  const compiled = WasmNbState.compiledEvalCells;
  if (!compiled || downstream.some(({ idx }) => !compiled.has(idx))) {
    wasmScheduleRun(downstream.map(({ cell }) => cell.cellId));
    return;
  }

  WasmNbState.busy = true;
  try {
    if (!WasmNbState.widgetImportsReady) {
      await MhsEngine.feed([
        'import Data.IORef (writeIORef)',
        'import Sabela.Widgets (_sabelaCellIdRef, _sabelaWidgetRef)',
      ]);
      WasmNbState.widgetImportsReady = true;
    }
    const storeExpr = widgetStoreHaskellExpr();
    const fps = wasmComputeFingerprints(live, fwdDeps, storeExpr);
    if (!WasmNbState.cellCache) WasmNbState.cellCache = new Map();
    for (const { cell, idx } of downstream) {
      const res = await MhsEngine.feedIO(
        'writeIORef _sabelaWidgetRef ' +
          storeExpr +
          ' >> writeIORef _sabelaCellIdRef ' +
          JSON.stringify(String(cell.cellId)) +
          ' >> _sabela_val_' +
          idx
      );
      const outputs = parseMimeOutputs(res.out);
      const errText = res.err && res.err.trim() ? res.err : null;
      cell.cellOutputs = outputs;
      cell.cellError = errText;
      if (!errText) {
        WasmNbState.cellCache.set(cell.cellId, { fp: fps.get(idx), outputs, error: null });
      } else {
        WasmNbState.cellCache.delete(cell.cellId);
      }
      wasmEmitSSE({ type: 'cellResult', cellId: cell.cellId, outputs, error: errText });
    }
    wasmEmitSSE({ type: 'executionDone' });
  } finally {
    WasmNbState.busy = false;
    if (WasmNbState.pendingWidget) {
      const next = WasmNbState.pendingWidget;
      WasmNbState.pendingWidget = null;
      wasmHandleWidget(next.wuCellId, next.wuName, next.wuValue);
    } else if (WasmNbState.pendingRoots.size) {
      wasmScheduleRun([]);
    }
  }
}

// ── In-browser Sabela WASM backend: fetch + EventSource shim ─────────────
//
// Loaded before `static/index.html`'s scripts. Intercepts `/api/*` `fetch`
// calls and `/api/events` `EventSource`, routing them to the local MicroHs
// WASM engine so the full Sabela IDE runs 100% serverless in the browser.

(function installSabelaWasmBackend() {
  window.__SABELA_WASM_BACKEND__ = true;
  // Under `/s/<slug>`'s `CSP: sandbox allow-scripts` (opaque origin), accessing
  // `window.localStorage` or `window.sessionStorage` throws SecurityError.
  // Provide an in-memory fallback before any IDE script reads storage.
  for (const prop of ['localStorage', 'sessionStorage']) {
    try {
      void window[prop];
    } catch (_e) {
      const mem = new Map();
      const stub = {
        get length() { return mem.size; },
        key: (i) => Array.from(mem.keys())[i] ?? null,
        getItem: (k) => (mem.has(String(k)) ? mem.get(String(k)) : null),
        setItem: (k, v) => { mem.set(String(k), String(v)); },
        removeItem: (k) => { mem.delete(String(k)); },
        clear: () => { mem.clear(); },
      };
      try {
        Object.defineProperty(window, prop, { configurable: true, get: () => stub });
      } catch (_e2) {}
    }
  }

  const realFetch = window.fetch.bind(window);
  const RealEventSource = window.EventSource;

  function jsonResp(data, status = 200) {
    return new Response(data === null ? '' : JSON.stringify(data), {
      status,
      headers: { 'Content-Type': 'application/json' },
    });
  }

  // In-browser EventSource shim for `/api/events`.
  class WasmEventSource {
    constructor(url) {
      this.url = url;
      this.readyState = 1;
      this.onopen = null;
      this.onmessage = null;
      this.onerror = null;
      WasmNbState.sseListeners.add(this);
      setTimeout(() => {
        if (typeof this.onopen === 'function') this.onopen({});
        // Warm MicroHs + precompiled packages/datasets in the background without
        // auto-running cells until the user clicks Run or edits a cell.
        MhsEngine.load()
          .then(() => {
            wasmEmitSSE({ type: 'sessionStatus', state: 'ready', message: 'MicroHs WASM ready' });
          })
          .catch(() => {});
      }, 0);
    }
    close() {
      this.readyState = 2;
      WasmNbState.sseListeners.delete(this);
    }
  }

  window.EventSource = function (url, opts) {
    if (typeof url === 'string' && url.startsWith('/api/events')) {
      return new WasmEventSource(url);
    }
    return new RealEventSource(url, opts);
  };

  async function handleApi(method, path, bodyText) {
    const body = bodyText ? JSON.parse(bodyText) : null;
    const clean = path.split('?')[0];

    if (method === 'GET' && clean === 'notebook') {
      if (!WasmNbState.slugLoaded) {
        WasmNbState.slugLoaded = true;
        const inlineEl = document.getElementById('sabela-share-source');
        const title = window.SABELA_SHARE_TITLE || ((window.SABELA_SHARE_SLUG || 'notebook') + '.md');
        if (inlineEl && inlineEl.textContent && inlineEl.textContent.trim()) {
          const mdText = inlineEl.textContent.replace(/<\\\/script/gi, '</script');
          const parsed = wasmParseMarkdown(title, mdText);
          if (parsed.nbCells.length > 0) {
            WasmNbState.notebook = parsed;
            WasmNbState.readOnlyWasm = window.SABELA_SHARE_RUNNABLE === false;
            WASM_EXAMPLES[parsed.nbTitle] = JSON.parse(JSON.stringify(parsed));
          }
        } else {
          const qs = new URLSearchParams(window.location.search || '');
          const slug = window.SABELA_SHARE_SLUG || qs.get('slug');
          if (slug) {
            try {
              const resp = await realFetch('/_hub/source/' + encodeURIComponent(slug), {
                credentials: 'same-origin',
              });
              if (resp.ok) {
                const mdText = await resp.text();
                const parsed = wasmParseMarkdown(title, mdText);
                if (parsed.nbCells.length > 0) {
                  WasmNbState.notebook = parsed;
                  WasmNbState.readOnlyWasm = window.SABELA_SHARE_RUNNABLE === false;
                  WASM_EXAMPLES[parsed.nbTitle] = JSON.parse(JSON.stringify(parsed));
                }
              }
            } catch (_e) {}
          }
        }
      }
      return jsonResp(wasmCloneNb());
    }
    if (method === 'GET' && clean === 'examples') {
      return jsonResp(WASM_SNIPPET_EXAMPLES);
    }
    if (method === 'GET' && clean === 'files') {
      return jsonResp(
        Object.keys(WASM_EXAMPLES).map((name) => ({
          feName: name,
          fePath: name,
          feIsDir: false,
        }))
      );
    }
    if (method === 'POST' && clean === 'file/create') {
      const p = (body && body.cfPath) || 'untitled.md';
      const name = p.endsWith('.md') ? p : p + '.md';
      if (!WASM_EXAMPLES[name]) {
        WASM_EXAMPLES[name] = {
          nbTitle: name,
          nbCells: [
            {
              cellId: 1,
              cellType: 'CodeCell',
              cellLang: 'Haskell',
              cellSource: 'import Sabela.Notebook\n',
              cellOutputs: [],
              cellError: null,
              cellDirty: false,
            },
          ],
        };
      }
      return jsonResp({ created: name });
    }
    if (method === 'POST' && clean === 'file/delete') {
      if (body && body.dfPath && Object.keys(WASM_EXAMPLES).length > 1) {
        delete WASM_EXAMPLES[body.dfPath];
      }
      return jsonResp({ deleted: true });
    }
    if (method === 'GET' && clean === 'bindings') {
      return jsonResp(wasmCollectBindings());
    }
    if (method === 'GET' && (clean === 'history' || clean === 'components')) {
      return jsonResp([]);
    }
    if (method === 'POST' && clean === 'info') {
      const name = body && (body.irName || body.name);
      if (!name || !MhsEngine.available) return jsonResp({ info: '' });
      const res = await MhsEngine.feed([':type ' + name]);
      return jsonResp({ info: (res.out || res.err || '').trim() });
    }
    if (method === 'GET' && clean === 'components/status') return jsonResp({ enabled: false });
    if (method === 'GET' && clean === 'kernel') return jsonResp({ backend: 'microhs-wasm', ready: MhsEngine.available });
    if (method === 'GET' && clean === 'config/ai') return jsonResp({ configured: false, provider: null });
    if (method === 'PUT' && clean === 'mode') {
      if (body && (body.mode === 'reactive' || body.mode === 'deferred')) {
        WasmNbState.mode = body.mode;
        wasmEmitSSE({ type: 'runMode', mode: WasmNbState.mode });
        if (WasmNbState.mode === 'reactive') {
          const dirty = wasmCodeCells().filter((c) => c.cellDirty).map((c) => c.cellId);
          if (dirty.length) wasmScheduleRun(dirty);
        }
      }
      return jsonResp({ mode: WasmNbState.mode });
    }
    if (method === 'POST' && clean === 'load') {
      const target = body && body.lrPath && WASM_EXAMPLES[body.lrPath];
      if (!target) return jsonResp({ error: 'Notebook not found' }, 404);
      WasmNbState.notebook = JSON.parse(JSON.stringify(target));
      WasmNbState.readOnlyWasm =
        window.SABELA_SHARE_RUNNABLE === false && body.lrPath === window.SABELA_SHARE_TITLE;
      WasmNbState.compiledEvalCells = new Set();
      WasmNbState.cellCache = new Map();
      WasmNbState.lastCompiledSource = null;
      WasmNbState.pendingRoots.clear();
      WasmNbState.pendingWidget = null;
      WasmNbState.widgetImportsReady = false;
      SwasmWidgets.clear();
      return jsonResp(wasmCloneNb());
    }
    if (method === 'POST' && clean === 'save') {
      if (body && typeof body.srPath === 'string' && body.srPath.trim()) {
        WasmNbState.notebook.nbTitle = body.srPath.trim();
      }
      try {
        localStorage.setItem('sabela-wasm-nb:' + WasmNbState.notebook.nbTitle, JSON.stringify(WasmNbState.notebook));
      } catch (_e) {}
      return jsonResp(wasmCloneNb());
    }
    if (method === 'POST' && clean === 'cache/clear') {
      const qs = path.includes('?') ? new URLSearchParams(path.slice(path.indexOf('?') + 1)) : null;
      const cellParam = qs && qs.get('cell');
      if (cellParam) {
        const cid = Number(cellParam);
        if (WasmNbState.cellCache) WasmNbState.cellCache.delete(cid);
        const c = wasmFindCell(cid);
        if (c) c.cellDirty = true;
      } else {
        WasmNbState.cellCache = new Map();
        WasmNbState.lastCompiledSource = null;
        for (const c of wasmCodeCells()) c.cellDirty = true;
      }
      return jsonResp({ cleared: true });
    }
    if (method === 'POST' && clean === 'widget') {
      if (body) wasmHandleWidget(Number(body.wuCellId), String(body.wuName), String(body.wuValue ?? ''));
      return jsonResp(null);
    }
    if (method === 'POST' && clean === 'cell') {
      const newCell = {
        cellId: ++WasmNbState.nextId,
        cellType: (body && body.icType) || 'CodeCell',
        cellLang: (body && body.icLang) || 'Haskell',
        cellSource: (body && body.icSource) || '',
        cellOutputs: [],
        cellError: null,
        cellDirty: true,
      };
      const cells = WasmNbState.notebook.nbCells;
      const after = body ? body.icAfter : -1;
      if (after === -1) cells.unshift(newCell);
      else {
        const idx = cells.findIndex((c) => c.cellId === after);
        if (idx >= 0) cells.splice(idx + 1, 0, newCell);
        else cells.push(newCell);
      }
      WasmNbState.lastCompiledSource = null;
      return jsonResp(JSON.parse(JSON.stringify(newCell)));
    }
    if (method === 'POST' && (clean === 'run-all' || clean === 'restart-run-all')) {
      if (WasmNbState.readOnlyWasm) {
        const reason = window.SABELA_SHARE_REASON || 'requires the full GHC/Python kernel';
        wasmEmitSSE({
          type: 'sessionStatus',
          state: 'error',
          message: 'Not runnable in WASM — ' + reason + '. Use "Try with GHC kernel" or Fork.',
        });
        return jsonResp(null);
      }
      if (body && Array.isArray(body.dbDrafts)) {
        for (const d of body.dbDrafts) {
          const c = wasmFindCell(Number(d.cdCellId));
          if (c && typeof d.cdSource === 'string') c.cellSource = d.cdSource;
        }
      }
      if (clean === 'restart-run-all') {
        WasmNbState.widgetImportsReady = false;
        WasmNbState.compiledEvalCells = new Set();
        WasmNbState.cellCache = new Map();
        WasmNbState.lastCompiledSource = null;
        SwasmWidgets.clear();
        await MhsEngine.reset();
      }
      wasmScheduleRun(wasmCodeCells().map((c) => c.cellId));
      return jsonResp(null);
    }
    if (method === 'POST' && (clean === 'reset' || clean === 'restart-kernel')) {
      WasmNbState.widgetImportsReady = false;
      WasmNbState.compiledEvalCells = new Set();
      WasmNbState.cellCache = new Map();
      WasmNbState.lastCompiledSource = null;
      SwasmWidgets.clear();
      wasmEmitSSE({ type: 'sessionStatus', state: 'starting', message: 'Restarting MicroHs WASM…' });
      if (clean === 'reset') {
        for (const c of wasmCodeCells()) {
          c.cellOutputs = [];
          c.cellError = null;
          c.cellDirty = true;
          wasmEmitSSE({ type: 'cellResult', cellId: c.cellId, outputs: [], error: null });
        }
      }
      await MhsEngine.reset();
      wasmEmitSSE({ type: 'sessionStatus', state: 'ready', message: 'MicroHs WASM ready' });
      return jsonResp(wasmCloneNb());
    }
    if (method === 'POST' && clean === 'interrupt') return jsonResp(null);
    if (method === 'POST' && clean === 'complete') return jsonResp({ completions: [] });

    const mCellSource = clean.match(/^cell\/(\d+)\/source$/);
    if (method === 'PUT' && mCellSource) {
      const c = wasmFindCell(Number(mCellSource[1]));
      if (!c) return jsonResp({ error: 'Cell not found' }, 404);
      if (body && typeof body.ucSource === 'string' && body.ucSource !== c.cellSource) {
        c.cellSource = body.ucSource;
        c.cellDirty = true;
      }
      return jsonResp(JSON.parse(JSON.stringify(c)));
    }
    const mCellLang = clean.match(/^cell\/(\d+)\/lang$/);
    if (method === 'PUT' && mCellLang) {
      const c = wasmFindCell(Number(mCellLang[1]));
      if (!c) return jsonResp({ error: 'Cell not found' }, 404);
      if (typeof body === 'string') c.cellLang = body;
      else if (body && typeof body.lang === 'string') c.cellLang = body.lang;
      c.cellDirty = true;
      WasmNbState.lastCompiledSource = null;
      return jsonResp(JSON.parse(JSON.stringify(c)));
    }
    const mCell = clean.match(/^cell\/(\d+)$/);
    if (mCell) {
      const cid = Number(mCell[1]);
      if (method === 'PUT') {
        const c = wasmFindCell(cid);
        if (!c) return jsonResp({ error: 'Cell not found' }, 404);
        const prevNorm = wasmNormalizeHaskell(c.cellSource);
        if (body && typeof body.ucSource === 'string') c.cellSource = body.ucSource;
        const nextNorm = wasmNormalizeHaskell(c.cellSource);
        if (prevNorm !== nextNorm) c.cellDirty = true;
        if (c.cellType === 'CodeCell' && WasmNbState.mode === 'reactive') {
          wasmScheduleRun([cid]);
        }
        return jsonResp(JSON.parse(JSON.stringify(c)));
      }
      if (method === 'DELETE') {
        WasmNbState.notebook.nbCells = WasmNbState.notebook.nbCells.filter((c) => c.cellId !== cid);
        if (WasmNbState.cellCache) WasmNbState.cellCache.delete(cid);
        WasmNbState.lastCompiledSource = null;
        return jsonResp(wasmCloneNb());
      }
    }
    const mRun = clean.match(/^run\/(\d+)$/);
    if (method === 'POST' && mRun) {
      if (WasmNbState.readOnlyWasm) {
        const reason = window.SABELA_SHARE_REASON || 'requires the full GHC/Python kernel';
        wasmEmitSSE({
          type: 'sessionStatus',
          state: 'error',
          message: 'Not runnable in WASM — ' + reason + '. Use "Try with GHC kernel" or Fork.',
        });
        return jsonResp(null);
      }
      wasmScheduleRun([Number(mRun[1])]);
      return jsonResp(null);
    }
    const mClear = clean.match(/^clear\/(\d+)$/);
    if (method === 'POST' && mClear) {
      const cid = Number(mClear[1]);
      const c = wasmFindCell(cid);
      if (c) {
        c.cellOutputs = [];
        c.cellError = null;
        if (WasmNbState.cellCache) WasmNbState.cellCache.delete(cid);
        wasmEmitSSE({ type: 'cellResult', cellId: cid, outputs: [], error: null });
      }
      return jsonResp(null);
    }
    return jsonResp(null);
  }

  window.fetch = function (input, init) {
    const url = typeof input === 'string' ? input : input && input.url ? input.url : '';
    if (url.startsWith('/api/')) {
      const method = ((init && init.method) || 'GET').toUpperCase();
      const bodyText = init && typeof init.body === 'string' ? init.body : '';
      return handleApi(method, url.slice('/api/'.length), bodyText);
    }
    return realFetch(input, init);
  };

  const realOpen = window.open.bind(window);
  window.open = function (url, target, features) {
    if (typeof url === 'string' && (url.startsWith('/dashboard') || url.startsWith('/slideshow'))) {
      openWasmView(url, realOpen, realFetch);
      return null;
    }
    return realOpen(url, target, features);
  };

  // Inject a slim, transparent WASM-mode banner into the Sabela IDE top bar,
  // and switch HTML output iframes from `/sandbox-frame` to inline `srcdoc`
  // so animations, widgets, and tables work 100% serverless.
  window.addEventListener('DOMContentLoaded', () => {
    window.loadSandboxFrame = function (iframe, html, onDone) {
      if (onDone) iframe.addEventListener('load', onDone, { once: true });
      iframe.srcdoc = html;
    };
    if (document.getElementById('sabela-wasm-mode-bar')) return;
    const nonRunnable = window.SABELA_SHARE_RUNNABLE === false;
    const reason = window.SABELA_SHARE_REASON || 'requires the full GHC/Python kernel';
    const slug = window.SABELA_SHARE_SLUG || '';
    document.body.classList.add('is-wasm-mode');
    if (nonRunnable) document.body.classList.add('is-wasm-readonly');
    const wasmLabel = document.getElementById('mobile-wasm-label');
    if (wasmLabel && nonRunnable) wasmLabel.textContent = 'WASM · Read-only';
    const drawerFooter = document.getElementById('mobile-drawer-footer');
    if (drawerFooter) {
      drawerFooter.innerHTML =
        '<a class="mobile-drawer-link" href="/_hub/login">Sign in</a>' +
        '<a class="mobile-drawer-link" href="/gallery">← Gallery</a>';
    }
    const sheetActions = document.getElementById('mobile-wasm-sheet-actions');
    if (sheetActions) {
      const forkForm = slug
        ? '<form method="post" action="/_hub/fork/' + encodeURIComponent(slug) + '">' +
          '<button type="submit" class="mobile-wasm-btn secondary">Fork notebook</button></form>'
        : '';
      sheetActions.innerHTML =
        '<form method="post" action="/_hub/try">' +
        '<button type="submit" class="mobile-wasm-btn primary">Switch to GHC kernel</button></form>' +
        forkForm;
    }
    const bar = document.createElement('div');
    bar.id = 'sabela-wasm-mode-bar';
    if (nonRunnable) {
      bar.className = 'wasm-mode-bar wasm-mode-readonly';
      bar.style.cssText =
        'display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:8px;' +
        'padding:6px 14px;background:color-mix(in srgb,var(--yellow,#f59e0b) 16%,var(--bg-panel,#1e293b));' +
        'color:var(--fg-bright,#fef3c7);border-bottom:1px solid var(--yellow,#f59e0b);' +
        'font:500 12px/1.4 var(--font-sans,system-ui,sans-serif)';
      const forkBtn = slug
        ? '<form method="post" action="/_hub/fork/' + encodeURIComponent(slug) + '" style="margin:0;display:inline">' +
          '<button type="submit" style="cursor:pointer;border:1px solid var(--yellow,#f59e0b);border-radius:6px;padding:3px 10px;' +
          'background:transparent;color:var(--fg-bright,#fef3c7);font:600 12px inherit">Fork</button></form>'
        : '';
      bar.innerHTML =
        '<span style="display:inline-flex;align-items:center;gap:6px">' +
        '<strong>Not runnable in WASM</strong>' +
        '<span>— ' + reason + '. Showing pre-computed outputs.</span></span>' +
        '<span style="display:inline-flex;gap:10px;align-items:center">' +
        '<form method="post" action="/_hub/try" style="margin:0;display:inline">' +
        '<button type="submit" style="cursor:pointer;border:0;border-radius:6px;padding:3px 10px;' +
        'background:var(--accent,#509ee3);color:#fff;font:600 12px inherit">Try with GHC kernel</button></form>' +
        forkBtn +
        '<a href="/gallery" style="color:var(--fg-bright,#fef3c7);font-weight:600;text-decoration:none">← Gallery</a></span>';
    } else {
      bar.className = 'wasm-mode-bar';
      bar.style.cssText =
        'display:flex;flex-wrap:wrap;align-items:center;justify-content:space-between;gap:8px;' +
        'padding:5px 14px;background:var(--bg-panel,#1e293b);color:var(--fg,#cbd5e1);' +
        'border-bottom:1px solid var(--border,#334155);font:500 12px/1.4 var(--font-sans,system-ui,sans-serif)';
      bar.innerHTML =
        '<span style="display:inline-flex;align-items:center;gap:6px">' +
        '<span style="width:7px;height:7px;border-radius:50%;background:var(--accent,#509ee3);display:inline-block"></span>' +
        '<strong>WASM · Limited</strong></span>' +
        '<span style="display:inline-flex;gap:10px;align-items:center">' +
        '<form method="post" action="/_hub/try" style="margin:0;display:inline">' +
        '<button type="submit" style="cursor:pointer;border:0;border-radius:6px;padding:3px 10px;' +
        'background:var(--accent,#509ee3);color:#fff;font:500 12px inherit">Switch to GHC kernel</button></form>' +
        '<a href="/_hub/login" style="color:var(--accent,#509ee3);font-weight:600;text-decoration:none">Sign in</a>' +
        '<a href="/gallery" style="color:var(--fg-dim,#94a3b8);text-decoration:none">← Gallery</a></span>';
    }
    document.body.prepend(bar);
  });
})();

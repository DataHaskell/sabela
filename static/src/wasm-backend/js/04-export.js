// ── In-browser Sabela WASM backend: dashboard & slideshow exports ────────
//
// Intercepts `window.open('/dashboard...')` and `window.open('/slideshow...')`,
// fetches the static template from `/_hub/assets/wasm-{dashboard,slideshow}.html`,
// injects `window.__SABELA_STATIC__` + `window.__SABELA_MARKDOWN__`, and renders
// it directly in the new tab with zero server round-trip.

function wasmNotebookMarkdown(nb) {
  return (nb.nbCells || [])
    .map((c) =>
      c.cellType === 'ProseCell'
        ? c.cellSource
        : '```' + (c.cellLang === 'Python' ? 'python' : 'haskell') + '\n' + c.cellSource + '\n```'
    )
    .join('\n\n');
}

function wasmSafeJson(v) {
  return JSON.stringify(v).replace(/<\//g, '<\\/');
}

// Live bridge injected into WASM Dashboard tabs: forwards `/api/*` fetch and
// `/api/events` EventSource to `window.opener` so `dashboard.html` runs in
// live mode (`isStatic === false`) with full widget & lasso interactivity.
function buildLiveDashboardBridge(isNb) {
  return [
    '(function(){',
    '  var op = window.opener;',
    '  if (!op) return;',
    '  var rf = window.fetch.bind(window);',
    '  window.fetch = function(u, init) {',
    '    var s = typeof u === "string" ? u : (u && u.url) || "";',
    '    if (s.startsWith("/api/")) return op.fetch(u, init);',
    '    return rf(u, init);',
    '  };',
    '  var RE = window.EventSource;',
    '  window.EventSource = function(u, opts) {',
    '    if (typeof u === "string" && u.startsWith("/api/events")) return new op.EventSource(u, opts);',
    '    return new RE(u, opts);',
    '  };',
    '})();',
    isNb ? 'window.__SABELA_RENDER_MODE__ = "notebook";' : '',
  ].join('\n');
}

function buildWasmViewHtml(tpl, isNb, showSpinner) {
  const inject = buildLiveDashboardBridge(isNb);
  let html = tpl.replace('/*__SABELA_INJECT__*/', inject);
  const extras = [];
  if (showSpinner) {
    extras.push(
      '<style>@keyframes swasmSpin{to{transform:rotate(360deg)}}' +
        '#swasm-view-spin{position:fixed;top:12px;right:16px;z-index:9999;display:inline-flex;' +
        'align-items:center;gap:8px;padding:6px 12px;border-radius:6px;background:#e3f2fd;' +
        'color:#0d47a1;border:1px solid #bbdefb;font:500 12px Roboto,system-ui,sans-serif;' +
        'box-shadow:0 2px 6px rgba(0,0,0,.08)}' +
        '#swasm-view-spin i{width:13px;height:13px;border:2px solid #90caf9;' +
        'border-top-color:#1a73e8;border-radius:50%;animation:swasmSpin .75s linear infinite}</style>' +
        '<div id="swasm-view-spin"><i></i><span>Running cells in MicroHs WASM…</span></div>'
    );
  }
  if (extras.length) html = html.replace('<body>', '<body>' + extras.join(''));
  return html;
}

async function openWasmView(url, realOpen, realFetch) {
  const win = realOpen('about:blank', '_blank');
  if (!win) return;
  const isSlides = url.startsWith('/slideshow');
  const asset = isSlides ? '/_hub/assets/wasm-slideshow.html' : '/_hub/assets/wasm-dashboard.html';
  try {
    const resp = await realFetch(asset);
    if (!resp.ok) throw new Error('Template not found: ' + asset);
    const tpl = await resp.text();
    const q = new URL(url, window.location.href).searchParams;
    const isNb = !isSlides && q.get('mode') === 'notebook';
    const needsRun = wasmHasPendingCells();

    const writeView = (spinning) => {
      const html = buildWasmViewHtml(tpl, isNb, spinning);
      win.document.open();
      win.document.write(html);
      win.document.close();
    };
    writeView(needsRun);
    if (needsRun) {
      await wasmEnsureRunAll();
      if (!win.closed) {
        const sp = win.document.getElementById('swasm-view-spin');
        if (sp) sp.remove();
      }
    }
    if (q.get('print') === '1' && !win.closed) setTimeout(() => win.print(), 600);
  } catch (e) {
    if (!win.closed) win.document.body.textContent = 'Could not open view: ' + e.message;
  }
}

// Build the `GET /api/bindings` payload from notebook cell definitions +
// MicroHs WASM heap stats (`MhsEngine.getMemoryStats()`).
function wasmCollectBindings() {
  if (!MhsEngine.available) return { brStatus: 'no-session', brBindings: [], brMemory: null };
  if (WasmNbState.busy) return { brStatus: 'busy', brBindings: [], brMemory: MhsEngine.getMemoryStats() };
  const seen = new Set();
  const bindings = [];
  for (const cell of wasmCodeCells()) {
    for (const raw of cell.cellSource.split('\n')) {
      const line = raw.replace(/--.*$/, '');
      const mType = line.match(/^\s*(data|newtype|type|class)\s+([A-Z][\w']*)/);
      if (mType && !seen.has(mType[2])) {
        seen.add(mType[2]);
        bindings.push({ beName: mType[2], beKind: mType[1], beType: mType[1], beValue: null, beLive: true });
        continue;
      }
      const mSig = line.match(/^([a-z_][\w']*)\s*::\s*(.+)$/);
      if (mSig && !seen.has(mSig[1])) {
        seen.add(mSig[1]);
        bindings.push({ beName: mSig[1], beKind: 'value', beType: mSig[2].trim(), beValue: null, beLive: true });
        continue;
      }
      const mVal = line.match(/^(?:let\s+)?([a-z_][\w']*)\s*[^=]*=(?!=)/);
      if (mVal && !seen.has(mVal[1]) && !/^(let|if|case|do|import|module)$/.test(mVal[1])) {
        seen.add(mVal[1]);
        bindings.push({ beName: mVal[1], beKind: 'value', beType: 'defined in cell ' + cell.cellId, beValue: null, beLive: true });
      }
    }
  }
  return { brStatus: 'ok', brBindings: bindings, brMemory: MhsEngine.getMemoryStats() };
}

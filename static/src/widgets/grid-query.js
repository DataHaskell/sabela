// ── Grid: expression box over the frame a table came from ────────
// Takes the search box's place when the table was printed from a frame the
// kernel still holds (data-frame-slot) and the page is the live editor. The
// expression is Haskell over `df`; the editor's widget bridge carries it to
// /api/frame/query and posts the reply back here. In an export, where no
// kernel answers, the plain search box stays.
var sabelaGridQuerySeq = 0;
var sabelaGridQueryPending = window.sabelaGridQueryPending || new Map();
window.sabelaGridQueryPending = sabelaGridQueryPending;

if (!window.sabelaGridQueryListening) {
  window.sabelaGridQueryListening = true;
  window.addEventListener('message', (e) => {
    if (e.source !== parent) return;
    const d = e.data;
    if (!d || d.type !== 'frameResult') return;
    const cb = window.sabelaGridQueryPending.get(d.id);
    if (!cb) return;
    window.sabelaGridQueryPending.delete(d.id);
    cb(d);
  });
}

function sabelaGridLive() {
  if (parent === window) return false;
  return !!getComputedStyle(document.documentElement).getPropertyValue('--sabela-live').trim();
}

function sabelaGridQueryBar(state, bar, refresh, searchRef) {
  const simple = document.createElement('input');
  simple.className = 'sg-search';
  simple.type = 'search';
  simple.placeholder = 'Filter rows…';
  simple.value = state.query || '';
  let timer = 0;
  simple.oninput = () => {
    state.query = simple.value;
    state.page = 0;
    clearTimeout(timer);
    timer = setTimeout(() => {
      refresh();
      sabelaGridCommitUi(state);
    }, 120);
  };
  if (searchRef) searchRef.el = simple;

  const exprInput = document.createElement('input');
  exprInput.className = 'sg-search sg-expr';
  exprInput.type = 'text';
  exprInput.spellcheck = false;
  exprInput.placeholder = sabelaGridFilterHint(state.original);
  exprInput.title =
    'Kernel expression filter (Expr Bool), e.g. homeplanet .==. D.lit (Just "Earth"). ' +
    'Press Enter to run; empty restores the table.';
  exprInput.value = state.expr || '';
  const showExpr = !!(state.expr || state.exprOpen);
  exprInput.style.display = showExpr ? '' : 'none';
  simple.style.display = showExpr ? 'none' : '';

  const fxBtn = document.createElement('button');
  fxBtn.type = 'button';
  fxBtn.className = 'sg-tool-btn' + (showExpr ? ' active' : '');
  fxBtn.textContent = 'fx Expression';
  fxBtn.title =
    'Expression-based filtering: filter rows with a Haskell DataFrame expression (e.g. age .>. D.lit 30)';
  fxBtn.onclick = () => {
    state.exprOpen = !state.exprOpen;
    const on = state.exprOpen;
    fxBtn.classList.toggle('active', on);
    exprInput.style.display = on ? '' : 'none';
    simple.style.display = on ? 'none' : '';
    (on ? exprInput : simple).focus();
  };

  const status = document.createElement('span');
  status.className = 'sg-status';
  if (state.note) {
    status.textContent = state.note.text;
    status.title = state.note.full || state.note.text;
    if (state.note.isError) status.classList.add('err');
  }
  exprInput.onkeydown = (ev) => {
    if (ev.key === 'Escape') exprInput.value = '';
    if (ev.key !== 'Enter' && ev.key !== 'Escape') return;
    const expr = exprInput.value.trim();
    if (!expr) {
      sabelaGridRemount(state, state.original, '', null);
      return;
    }
    status.textContent = 'running…';
    status.className = 'sg-status';
    sabelaGridRunQuery(state, expr);
  };
  bar.appendChild(simple);
  bar.appendChild(exprInput);
  bar.appendChild(fxBtn);
  bar.appendChild(status);
}

function sabelaGridWrapBtn(state) {
  const wrapBtn = document.createElement('button');
  wrapBtn.type = 'button';
  wrapBtn.className = 'sg-tool-btn' + (state.wrap ? ' active' : '');
  wrapBtn.textContent = state.wrap ? 'Truncate' : 'Wrap';
  wrapBtn.title = 'Toggle wrapping vs truncating long cell values';
  wrapBtn.onclick = () => {
    state.wrap = !state.wrap;
    state.container.classList.toggle('sg-wrap', state.wrap);
    wrapBtn.classList.toggle('active', state.wrap);
    wrapBtn.textContent = state.wrap ? 'Truncate' : 'Wrap';
    sabelaGridCommitUi(state);
    if (typeof sabelaGridNotifyHeight === 'function') sabelaGridNotifyHeight();
  };
  return wrapBtn;
}

function sabelaGridExpandBtn(state) {
  const expBtn = document.createElement('button');
  expBtn.type = 'button';
  expBtn.className = 'sg-tool-btn' + (state.expanded ? ' active' : '');
  expBtn.textContent = state.expanded ? '✕ Close' : '⤢ Expand';
  expBtn.title = 'Expand dataframe to full screen';
  expBtn.onclick = () => {
    state.expanded = !state.expanded;
    expBtn.classList.toggle('active', state.expanded);
    expBtn.textContent = state.expanded ? '✕ Close' : '⤢ Expand';
    if (parent !== window) {
      try {
        parent.postMessage(
          { type: 'sabelaExpand', expanded: state.expanded },
          typeof sabelaGridTargetOrigin === 'function' ? sabelaGridTargetOrigin() : '*'
        );
      } catch (_e) {}
    } else {
      state.container.classList.toggle('sg-fullscreen', state.expanded);
    }
  };
  return expBtn;
}

function sabelaGridAttachColResize(state, th, col, refresh) {
  const grip = document.createElement('span');
  grip.className = 'sg-col-resizer';
  grip.title = 'Drag to resize column · Double-click to reset';
  grip.onclick = (e) => e.stopPropagation();
  grip.ondblclick = (e) => {
    e.stopPropagation();
    col.width = 0;
    refresh();
  };
  grip.onpointerdown = (e) => {
    e.stopPropagation();
    e.preventDefault();
    grip.setPointerCapture(e.pointerId);
    const startX = e.clientX;
    const startW = th.getBoundingClientRect().width;
    const onMove = (ev) => {
      const next = Math.max(56, Math.min(640, Math.round(startW + ev.clientX - startX)));
      col.width = next;
      th.style.width = next + 'px';
      th.style.minWidth = next + 'px';
      th.style.maxWidth = next + 'px';
      state.container
        .querySelectorAll(`td[data-col="${col.index}"]`)
        .forEach((td) => {
          td.style.width = next + 'px';
          td.style.maxWidth = next + 'px';
        });
    };
    const onUp = () => {
      grip.removeEventListener('pointermove', onMove);
      grip.removeEventListener('pointerup', onUp);
      grip.removeEventListener('pointercancel', onUp);
    };
    grip.addEventListener('pointermove', onMove);
    grip.addEventListener('pointerup', onUp);
    grip.addEventListener('pointercancel', onUp);
  };
  th.appendChild(grip);
}

function sabelaGridBindScrollShadows(wrap, scroll) {
  const sync = () => {
    const max = scroll.scrollWidth - scroll.clientWidth;
    wrap.classList.toggle('can-left', scroll.scrollLeft > 2);
    wrap.classList.toggle('can-right', max > 2 && scroll.scrollLeft < max - 2);
  };
  scroll.addEventListener('scroll', sync, { passive: true });
  if (typeof ResizeObserver === 'function') new ResizeObserver(sync).observe(scroll);
  requestAnimationFrame(sync);
  return sync;
}

function sabelaGridRunQuery(state, expr) {
  const id = 'q' + ++sabelaGridQuerySeq + '-' + Math.random().toString(36).slice(2, 8);
  const timer = setTimeout(() => {
    if (window.sabelaGridQueryPending.delete(id)) {
      sabelaGridRemount(state, state.raw, expr, {
        text: 'no reply from the editor',
        isError: true,
      });
    }
  }, 120000);
  window.sabelaGridQueryPending.set(id, (d) => {
    clearTimeout(timer);
    sabelaGridApplyResult(state, expr, d);
  });
  parent.postMessage(
    {
      type: 'frameQuery',
      id,
      slot: state.slot,
      query: state.queryFn,
      expr,
      cols: state.original.cols,
      types: state.original.types || [],
    },
    typeof sabelaGridTargetOrigin === 'function' ? sabelaGridTargetOrigin() : '*'
  );
}

// A table in the reply replaces the rows; any text (a scalar, a printed
// value) or error goes on the status line and the rows stay as they were.
function sabelaGridApplyResult(state, expr, d) {
  const outputs = d.outputs || [];
  const html = outputs.find(
    (o) => o.oiMime === 'text/html' && String(o.oiOutput).includes('sabela-grid-data')
  );
  let raw = state.raw;
  if (html) {
    const m = String(html.oiOutput).match(
      /<script type="application\/json" class="sabela-grid-data">([\s\S]*?)<\/script>/
    );
    if (m) raw = sabelaGridNormalize(JSON.parse(m[1]));
  }
  const texts = outputs
    .filter((o) => o !== html)
    .map((o) => String(o.oiOutput).trim())
    .filter(Boolean);
  let note = null;
  if (d.error) note = { text: sabelaGridOneLine(d.error), full: d.error, isError: true };
  else if (texts.length)
    note = { text: sabelaGridOneLine(texts.join(' ')), full: texts.join('\n') };
  else if (!html) note = { text: 'no output' };
  sabelaGridRemount(state, raw, expr, note);
}

function sabelaGridRemount(state, raw, expr, note) {
  sabelaGrid(state.container, {
    raw,
    original: state.original,
    slot: state.slot,
    queryFn: state.queryFn,
    expr,
    note,
  });
}

function sabelaGridOneLine(s) {
  const t = String(s).replace(/\s+/g, ' ').trim();
  return t.length > 200 ? t.slice(0, 200) + '…' : t;
}

// A filter the first column would take, as the box's placeholder: a numeric
// column compared, a text column matched, a column with gaps matched on Just.
function sabelaGridFilterHint(raw) {
  const name = raw.cols && raw.cols[0];
  if (!name) return 'row filter, e.g. age .>. D.lit 30';
  const ident = sabelaGridColumnIdent(name);
  const ty = (raw.types && raw.types[0]) || '';
  if (/^Maybe /.test(ty)) return `row filter, e.g. ${ident} .==. D.lit (Just …)`;
  if (/^(Int|Double|Float|Integer|Word)$/.test(ty)) return `row filter, e.g. ${ident} .>. D.lit 0`;
  return `row filter, e.g. ${ident} .==. D.lit "…"`;
}

// The identifier the kernel binds a column as (see Sabela.Server.FrameFilter).
function sabelaGridColumnIdent(name) {
  if (/^[a-z_][A-Za-z0-9]*$/.test(name)) return name;
  const cleaned = name
    .replace(/[()]/g, '')
    .replace(/[^A-Za-z0-9]/g, '_')
    .toLowerCase();
  return /^[a-z_]/.test(cleaned) ? cleaned : '_' + cleaned + '_';
}

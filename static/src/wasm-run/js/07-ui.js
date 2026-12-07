// ── UI: decorate the export DOM with Run controls + editable sources ─────
//
// EVERY haskell code cell must get its own Run control, in place. The export DOM
// renders each ```haskell fence as one code-cell element, in source order, so
// the Nth code-cell element is the Nth haskell cell parsed from the island.
// Observed export shapes (see findCodeCellHosts):
//   - server seed/static export: <pre class="code"><code class="language-haskell">
//   - client notebook-mode (dashboard.html): <div class="dash-code">…</div>
// Only when NO per-cell code DOM exists (plain dashboard mode hides source) do we
// fall back to a single self-contained panel listing each cell. Each cell gets a
// <textarea> (lightly editable — NOT CodeMirror), a Run button, an output slot,
// and a status line.

// Styles for the injected controls — the Sabela editor's cell shape (white
// card, gutter with cell number + lang, run button, top-bordered output).
// Colours follow the export page's own tokens (hub page or dashboard), with
// the editor's light values as the fallback. Tokens are scoped to .swasm-cell
// so they don't leak into the export page.
function injectRunStyles() {
  if (document.getElementById('swasm-style')) return;
  const s = document.createElement('style');
  s.id = 'swasm-style';
  s.textContent = [
    '.swasm-cell{--sb:var(--bg-cell,var(--bg-card,#fff));',
    '--so:var(--bg-output,var(--bg-muted,#f4f7f9));--sf:var(--fg-bright,var(--fg,#4c5773));',
    '--sd:var(--fg-dim,#949aab);--sbd:var(--border,#eeecec);--sac:var(--accent,#509ee3);',
    '--sad:var(--accent-dim,#eef6fc);--sg:var(--green,#84bb4c);--sr:var(--red,#ed6e6e);',
    "--sm:var(--font-mono,'Nordwand Mono','JetBrains Mono',ui-monospace,monospace);",
    'position:relative;background:var(--sb);border:1px solid var(--sbd);border-radius:.5rem;',
    'box-shadow:0 1px 3px rgba(76,87,115,.09);overflow:hidden;margin:.75rem 0}',
    '.swasm-cell.running{border-color:var(--sac)}',
    '.swasm-cell.has-error{border-color:var(--sr)}',
    '.swasm-gutter{display:flex;align-items:center;gap:8px;padding:8px 12px 0;',
    'font-family:var(--sm);font-size:11px;color:var(--sd)}',
    '.swasm-num{min-width:14px;text-align:right;color:var(--sd)}',
    '.swasm-lang{color:var(--sd)}',
    '.swasm-status{color:var(--sac)}',
    // Always visible (not hover-revealed like the editor) — this is a runner, so
    // the run affordance stays in the cell at full opacity.
    '.swasm-actions{position:absolute;top:6px;right:8px;z-index:5}',
    '.swasm-run{display:inline-flex;align-items:center;gap:4px;height:1.5rem;padding:0 .5rem;',
    "font:700 .75rem var(--font-sans,'Lato',system-ui,sans-serif);border:0;border-radius:.25rem;",
    'background:transparent;color:var(--sf);cursor:pointer;line-height:1}',
    '.swasm-run svg{width:12px;height:12px;color:var(--sg)}',
    '.swasm-run:hover{color:var(--sac);background:var(--sad)}',
    '.swasm-run:disabled{opacity:.5;cursor:default}',
    '.swasm-ed{position:relative;overflow:hidden}',
    '.swasm-hl,.swasm-src{margin:0;border:0;box-sizing:border-box;font-family:var(--sm);',
    'font-size:.8125rem;line-height:1.65;padding:4px 14px 10px;tab-size:2;',
    'white-space:pre;overflow-wrap:normal;word-break:normal}',
    '.swasm-hl{position:absolute;inset:0;overflow:hidden;pointer-events:none;',
    'background:transparent;color:var(--sf)}',
    '.swasm-hl code{font:inherit;background:transparent;display:block;white-space:pre}',
    '.swasm-src{position:relative;display:block;width:100%;background:transparent;',
    'resize:vertical;overflow:auto;color:var(--sf)}',
    '.swasm-ed.has-hl .swasm-src{color:transparent;caret-color:var(--sf)}',
    '.swasm-ed.has-hl .swasm-src::selection{background:var(--selection,rgba(80,158,227,.3))}',
    '.swasm-src:focus{outline:none}',
    '.swasm-out{border-top:1px solid var(--sbd);padding:10px 14px;background:var(--so);',
    'font-family:var(--sm);font-size:.78rem;line-height:1.5;color:var(--sf);white-space:pre-wrap;',
    'word-break:break-word;max-height:500px;overflow:auto}',
    '.swasm-out:empty{display:none}',
    '.swasm-out .cell-output{white-space:pre-wrap;font-family:inherit;color:var(--sf)}',
    '.swasm-out .cell-output.error{color:var(--sr)}',
    '.swasm-fork{font-size:.8125rem;color:var(--sd)}',
    '.swasm-fork-btn{cursor:pointer;border:1px solid var(--sac);border-radius:.375rem;',
    'padding:.25rem .625rem;margin-left:6px;background:var(--sac);color:#fff;',
    "font:700 .75rem var(--font-sans,'Lato',system-ui,sans-serif)}",
  ].join('');
  document.head.appendChild(s);
}

// Build one cell's control block in the editor's shape: gutter (number + lang),
// hover-revealed Run action, editable source, output slot.
// Returns { root, textarea, out, status, runBtn } for the runner to drive.
function buildCellControls(cell) {
  const root = document.createElement('div');
  root.className = 'swasm-cell code';
  root.dataset.cellIndex = cell.index;

  const gutter = document.createElement('div');
  gutter.className = 'swasm-gutter';
  const num = document.createElement('span');
  num.className = 'swasm-num';
  num.textContent = cell.index + 1;
  const lang = document.createElement('span');
  lang.className = 'swasm-lang';
  lang.textContent = 'hs';
  const status = document.createElement('span');
  status.className = 'swasm-status';
  gutter.append(num, lang, status);

  const actions = document.createElement('div');
  actions.className = 'swasm-actions';
  const runBtn = document.createElement('button');
  runBtn.type = 'button';
  runBtn.className = 'swasm-run';
  // Sabela's run affordance: the #i-play triangle + "run" (inlined — a standalone
  // bundle has no icon sprite on the export page).
  runBtn.innerHTML =
    '<svg viewBox="0 0 24 24"><polygon points="6 4 20 12 6 20 6 4" fill="currentColor"/></svg>run';
  actions.appendChild(runBtn);

  const ed = document.createElement('div');
  ed.className = 'swasm-ed';
  const pre = document.createElement('pre');
  pre.className = 'swasm-hl';
  pre.setAttribute('aria-hidden', 'true');
  const codeEl = document.createElement('code');
  codeEl.className = 'hljs';
  pre.appendChild(codeEl);

  const cleanCode = (cell.code || '')
    .split('\n')
    .filter((l) => !/^\s*--\s*hide\s*$/.test(l))
    .join('\n');
  const textarea = document.createElement('textarea');
  textarea.className = 'swasm-src';
  textarea.spellcheck = false;
  textarea.value = cleanCode;
  textarea.rows = Math.min(20, Math.max(1, cleanCode.split('\n').length));

  function paintHighlight() {
    if (window.hljs && hljs.getLanguage('haskell')) {
      const v = textarea.value.endsWith('\n') ? textarea.value + ' ' : textarea.value;
      codeEl.innerHTML = hljs.highlight(v, { language: 'haskell' }).value;
      ed.classList.add('has-hl');
    } else {
      ed.classList.remove('has-hl');
      codeEl.textContent = '';
    }
  }
  paintHighlight();
  textarea.addEventListener('input', paintHighlight);
  textarea.addEventListener('scroll', () => {
    pre.scrollTop = textarea.scrollTop;
    pre.scrollLeft = textarea.scrollLeft;
  });
  ed.append(pre, textarea);

  const out = document.createElement('div');
  out.className = 'swasm-out';

  root.append(gutter, actions, ed, out);
  return { root, textarea, out, status, runBtn };
}

// The per-cell code-cell host elements in source order, or [] if this export
// shows no per-cell code DOM. Tries each known export shape; the static block to
// hide/replace is the outermost <pre>/<div> wrapper, found via closest().
function findCodeCellHosts() {
  const seed = document.querySelectorAll('code.language-haskell');
  if (seed.length) {
    return Array.from(seed).map((c) => c.closest('pre') || c.parentNode || c);
  }
  const dash = document.querySelectorAll('.dash-code:not([data-lang="Python"])');
  return Array.from(dash);
}

// Remove a cell's frozen export output — the `.out` block(s) the export rendered
// right after the code. The live runner owns output now, so the cached copy would
// just be a stale duplicate.
function dropPreseededOutput(block) {
  let sib = block.nextElementSibling;
  while (sib && sib.classList && sib.classList.contains('out')) {
    const next = sib.nextElementSibling;
    sib.remove();
    sib = next;
  }
}

// Attach controls to the page. Map the N code-cell hosts 1:1 to the N parsed
// haskell cells (same source order) and insert each cell's controls right after
// its host, hiding the read-only source. Only when the host count does NOT match
// (no per-cell code DOM, e.g. plain dashboard mode) fall back to one panel.
function mountCellControls(cells) {
  const hosts = findCodeCellHosts();
  const useInline = hosts.length === cells.length && cells.length > 0;
  const controls = cells.map(buildCellControls);
  if (useInline) {
    hosts.forEach((block, i) => {
      dropPreseededOutput(block); // the live runner replaces the frozen output
      block.style.display = 'none'; // the textarea replaces the static view
      block.parentNode.insertBefore(controls[i].root, block.nextSibling);
    });
  } else {
    const host = document.querySelector('main') || document.body;
    const panel = document.createElement('section');
    panel.className = 'swasm-panel';
    const h = document.createElement('h2');
    h.textContent = 'Run this notebook';
    h.style.cssText = 'font-size:15px;margin:18px 10px 6px';
    panel.appendChild(h);
    controls.forEach((c) => panel.appendChild(c.root));
    host.appendChild(panel);
  }
  return controls;
}

// Render a per-cell run result (or error) into its output slot, reusing the
// shared MIME renderer so output matches the editor. `outputs` is a list of
// { oiMime, oiOutput }; `error` is plain text (or empty).
function renderCellResult(slot, outputs, error) {
  slot.innerHTML = '';
  const merged = mergeOutputs(outputs || []).filter((o) => o.oiOutput && o.oiOutput.trim());
  for (const item of merged) {
    const block = document.createElement('div');
    slot.appendChild(block);
    renderMimeOutput(block, item.oiOutput, item.oiMime);
  }
  if (error && error.trim()) {
    const err = document.createElement('div');
    err.className = 'cell-output error';
    err.textContent = error;
    slot.appendChild(err);
  }
}

// ── Render dashboard ─────────────────────────────────────────────
function renderDashboard(nb) {
  document.getElementById('dashboard-title').textContent = formatTitle(nb.nbTitle);
  document.title =
    formatTitle(nb.nbTitle) + ' — Sabela ' + (renderMode === 'notebook' ? 'Notebook' : 'Dashboard');

  const main = document.getElementById('main-content');
  main.innerHTML = '';

  const cells = nb.nbCells || [];
  for (const cell of cells) {
    renderCellOutputs(main, cell, null);
  }
}

// Render KaTeX inside a markdown source before handing to marked, so
// $...$ / $$...$$ blocks survive marked's underscore/star handling.
// Safe no-op if katex isn't available.
function renderMarkdownWithMath(src) {
  let s = src || '';
  if (typeof katex !== 'undefined') {
    s = s.replace(/\$\$([\s\S]+?)\$\$/g, (_, tex) => {
      try {
        return katex.renderToString(tex.trim(), { displayMode: true, throwOnError: false });
      } catch (_e) {
        return _;
      }
    });
    s = s.replace(/(^|[^\\$])\$([^\$\n]+?)\$(?!\d)/g, (_, pre, tex) => {
      try {
        return pre + katex.renderToString(tex, { displayMode: false, throwOnError: false });
      } catch (_e) {
        return _;
      }
    });
  }
  return sanitizeSafeHtml(marked.parse(s));
}

// ── Render a single cell's outputs into the container ────────────
function renderCellOutputs(container, cell, insertBefore) {
  if (cell.cellType === 'ProseCell') {
    const section = document.createElement('div');
    section.className = 'dash-section';
    section.dataset.cellId = cell.cellId;
    section.innerHTML = renderMarkdownWithMath(cell.cellSource || '');
    section.querySelectorAll('table').forEach((t) => {
      const w = document.createElement('div');
      w.style.overflowX = 'auto';
      t.parentNode.insertBefore(w, t);
      w.appendChild(t);
    });
    container.insertBefore(section, insertBefore);
    return;
  }

  // CodeCell — in notebook (tutorial) mode, show the source above its outputs
  // unless marked `-- hide` / `# hide`, which collapses it behind a reader toggle.
  if (renderMode === 'notebook' && (cell.cellSource || '').trim()) {
    renderNotebookCode(container, cell, insertBefore);
  }

  // CodeCell — render all outputs inline in order
  const outputs = cell.cellOutputs || [];
  const merged = mergeHtmlOutputs(outputs);
  for (const o of merged) {
    if (!o.oiOutput || !o.oiOutput.trim()) continue;
    const isWidget = classifyOutput(o) === 'widget';
    const card = document.createElement('div');
    card.className = isWidget ? 'dash-widget' : 'dash-output';
    card.dataset.cellId = cell.cellId;
    card._mime = o.oiMime;
    card._rendered = o.oiOutput;

    if (isWidget) {
      renderWidgetOutput(card, o, cell.cellId);
    } else {
      renderOutput(card, o.oiOutput, o.oiMime);
    }
    container.insertBefore(card, insertBefore);
  }

  // Show errors
  if (cell.cellError && cell.cellError.trim()) {
    const errEl = document.createElement('div');
    errEl.className = 'dash-error';
    errEl.dataset.cellId = cell.cellId;
    errEl.textContent = cell.cellError;
    container.insertBefore(errEl, insertBefore);
  }
}

// ── Notebook code block + `-- hide` / `# hide` reader fold ──────
function hideDirectiveRe(lang) {
  return lang === 'Python' ? /^\s*#\s*hide\s*$/ : /^\s*--\s*hide\s*$/;
}

function isHiddenCodeCell(cell) {
  const re = hideDirectiveRe(cell.cellLang);
  return (cell.cellSource || '').split('\n').some((l) => re.test(l));
}

function stripHideDirective(cell) {
  const re = hideDirectiveRe(cell.cellLang);
  return (cell.cellSource || '')
    .split('\n')
    .filter((l) => !re.test(l))
    .join('\n');
}

function buildCodeBlock(cell, src, lang) {
  const codeWrap = document.createElement('div');
  codeWrap.className = 'dash-code';
  codeWrap.dataset.cellId = cell.cellId;
  codeWrap.dataset.lang = lang;
  const pre = document.createElement('pre');
  const codeEl = document.createElement('code');
  codeEl.className = 'hljs';
  const hl = HLJS_LANG[lang];
  if (hl && window.hljs && hljs.getLanguage(hl)) {
    codeEl.innerHTML = hljs.highlight(src, { language: hl }).value;
  } else {
    codeEl.textContent = src;
  }
  pre.appendChild(codeEl);
  codeWrap.appendChild(pre);
  return codeWrap;
}

function renderNotebookCode(container, cell, insertBefore) {
  const lang = cell.cellLang || 'Haskell';
  const hidden = isHiddenCodeCell(cell);
  const src = hidden ? stripHideDirective(cell) : cell.cellSource || '';
  if (!src.trim()) {
    if (lang !== 'Python') {
      const empty = document.createElement('div');
      empty.className = 'dash-code';
      empty.dataset.cellId = cell.cellId;
      empty.dataset.lang = lang;
      empty.dataset.hiddenCode = '1';
      empty.style.display = 'none';
      container.insertBefore(empty, insertBefore);
    }
    return;
  }
  const codeWrap = buildCodeBlock(cell, src, lang);
  if (!hidden) {
    container.insertBefore(codeWrap, insertBefore);
    return;
  }
  codeWrap.dataset.hiddenCode = '1';
  const fold = document.createElement('div');
  fold.className = 'dash-code-fold';
  fold.dataset.cellId = cell.cellId;
  const toggle = document.createElement('button');
  toggle.type = 'button';
  toggle.className = 'dash-code-toggle';
  toggle.setAttribute('aria-expanded', 'false');
  toggle.textContent = '▸ Show code';
  toggle.addEventListener('click', () => {
    const open = fold.classList.toggle('expanded');
    toggle.setAttribute('aria-expanded', open ? 'true' : 'false');
    toggle.textContent = open ? '▾ Hide code' : '▸ Show code';
  });
  const body = document.createElement('div');
  body.className = 'dash-code-body';
  body.appendChild(codeWrap);
  fold.append(toggle, body);
  container.insertBefore(fold, insertBefore);
}

// ── Output classification ────────────────────────────────────────
function classifyOutput(item) {
  if (
    item.oiMime === 'text/html' &&
    item.oiOutput &&
    item.oiOutput.includes('class="sabela-viz"')
  ) {
    return 'content';
  }
  if (
    item.oiMime === 'text/html' &&
    item.oiOutput &&
    (item.oiOutput.includes('parent.postMessage') ||
      item.oiOutput.includes('class="sabela-anywidget"') ||
      item.oiOutput.includes('class="sw-form"') ||
      item.oiOutput.includes('sabelaUi({') ||
      /sabela(?:Slider|Dropdown|Checkbox|TextInput|Button)\(/.test(item.oiOutput))
  ) {
    return 'widget';
  }
  return 'content';
}

// ── Merge consecutive HTML outputs (non-widget only) ─────────────
function mergeHtmlOutputs(outputs) {
  const merged = [];
  for (const o of outputs) {
    const isWidget = classifyOutput(o) === 'widget';
    const last = merged[merged.length - 1];
    if (
      !isWidget &&
      o.oiMime === 'text/html' &&
      last &&
      last.oiMime === 'text/html' &&
      classifyOutput(last) !== 'widget'
    ) {
      last.oiOutput += '\n' + o.oiOutput;
    } else {
      merged.push({ oiMime: o.oiMime, oiOutput: o.oiOutput });
    }
  }
  return merged;
}

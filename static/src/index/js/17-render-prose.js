function notebookDir() {
  const t = (notebook && notebook.nbTitle) || '';
  const i = t.lastIndexOf('/');
  return i >= 0 ? t.slice(0, i) : '';
}
// Resolve a notebook-relative path to a work-dir-relative path.
function resolveAssetPath(p) {
  let parts;
  if (p.startsWith('/')) {
    parts = [];
    p = p.slice(1);
  } else parts = notebookDir().split('/').filter(Boolean);
  for (const seg of p.split('/')) {
    if (seg === '' || seg === '.') continue;
    if (seg === '..') parts.pop();
    else parts.push(seg);
  }
  return parts.join('/');
}
function isExternalUrl(u) {
  return (
    /^[a-z][a-z0-9+.-]*:/i.test(u) ||
    u.startsWith('//') ||
    u.startsWith('data:') ||
    u.startsWith('/api/')
  );
}
// Run KaTeX auto-render on an element after marked.parse, so that
// $...$ (inline) and $$...$$ (display) blocks in prose render as math.
function renderMath(el) {
  if (!el || typeof renderMathInElement !== 'function') return;
  try {
    renderMathInElement(el, {
      delimiters: [
        { left: '$$', right: '$$', display: true },
        { left: '\\[', right: '\\]', display: true },
        { left: '\\(', right: '\\)', display: false },
        { left: '$', right: '$', display: false },
      ],
      throwOnError: false,
      ignoredTags: ['script', 'noscript', 'style', 'textarea', 'pre', 'code'],
    });
  } catch (_) {
    /* swallow so a bad expression never breaks the page */
  }
}

function protectMath(src) {
  const blocks = [];
  let out = src.replace(/\$\$([\s\S]+?)\$\$/g, (_, tex) => {
    const i = blocks.length;
    blocks.push({ tex: tex.trim(), display: true });
    return ` MATH${i} `;
  });
  out = out.replace(/(^|[^\\$])\$([^\$\n]+?)\$(?!\d)/g, (_, pre, tex) => {
    const i = blocks.length;
    blocks.push({ tex, display: false });
    return `${pre} MATH${i} `;
  });
  return [out, blocks];
}

function injectMath(html, blocks) {
  if (blocks.length === 0) return html;
  return html.replace(/ MATH(\d+) /g, (_, i) => {
    const { tex, display } = blocks[+i] || {};
    if (tex == null) return _;
    try {
      return katex.renderToString(tex, { displayMode: display, throwOnError: false });
    } catch (_e) {
      return display ? `$$${tex}$$` : `$${tex}$`;
    }
  });
}

// Render $$..$$ / $..$ to KaTeX HTML, ignoring fenced code blocks and inline code.
function renderMathInMarkdown(src) {
  const code = [];
  let s = String(src == null ? '' : src).replace(
    /(```[\s\S]*?```|~~~[\s\S]*?~~~|(`+)[^`\n]*?\2)/g,
    (m) => {
      code.push(m);
      return `@@CODE${code.length - 1}@@`;
    }
  );
  s = s
    .replace(/\$\$([\s\S]+?)\$\$/g, (_, tex) => {
      try {
        return katex.renderToString(tex.trim(), { displayMode: true, throwOnError: false });
      } catch (_e) {
        return _;
      }
    })
    .replace(/(^|[^\\$])\$([^\$\n]+?)\$(?!\d)/g, (_, pre, tex) => {
      try {
        return pre + katex.renderToString(tex, { displayMode: false, throwOnError: false });
      } catch (_e) {
        return _;
      }
    });
  return s.replace(/@@CODE(\d+)@@/g, (_, i) => code[+i]);
}

function renderProseHTML(source) {
  let src = (source || '').replace(/!\[([^\]]*)\]\(([^)\n]*\s[^)\n]*)\)/g, (m, alt, dest) => {
    const d = dest.trim();
    if (d.startsWith('<') || /["']/.test(d)) return m;
    return `![${alt}](<${d}>)`;
  });
  src = renderMathInMarkdown(src);
  const tpl = document.createElement('template');
  tpl.innerHTML = sanitizeHtml(marked.parse(src));
  tpl.content.querySelectorAll('img[src]').forEach((img) => {
    const s = img.getAttribute('src');
    if (!s || isExternalUrl(s)) return;
    img.setAttribute('src', '/api/asset?path=' + encodeURIComponent(resolveAssetPath(s)));
  });
  const box = document.createElement('div');
  box.appendChild(tpl.content);
  return box.innerHTML;
}

function patchProseCell(div, cell, cellNum) {
  div.dataset.num = cellNum;
  div.classList.toggle('collapsed', collapsedCells.has(cell.cellId));
  if (div._proseSource === cell.cellSource) return;
  div._proseSource = cell.cellSource;
  const sum = div.querySelector('.cell-summary');
  if (sum) {
    sum.textContent =
      (cell.cellSource || '')
        .replace(/^#+\s*/, '')
        .split('\n')[0]
        .trim() || '(empty)';
  }
  const rendered = div.querySelector('.prose-rendered');
  if (rendered) {
    rendered.innerHTML = renderProseHTML(cell.cellSource);
    renderMath(rendered);
  }
  const ta = div.querySelector('.prose-edit');
  if (ta && !div.classList.contains('editing')) ta.value = cell.cellSource;
}

function renderProseCell(cell, cellNum) {
  const div = document.createElement('div');
  div.className = 'cell prose';
  div.dataset.id = cell.cellId;
  div.dataset.num = cellNum;
  div._proseSource = cell.cellSource;
  const collapsed = collapsedCells.has(cell.cellId);
  if (collapsed) div.classList.add('collapsed');
  const actions = document.createElement('div');
  actions.className = 'cell-actions';
  actions.innerHTML = `
    <button class="collapse-btn" data-action="toggle-cell-collapse" title="Hide/show cell" aria-label="Toggle cell visibility" aria-expanded="${collapsed ? 'false' : 'true'}"><svg class="icon-svg small"><use href="#${collapsed ? 'i-chev-right' : 'i-chev-down'}"/></svg></button>
    <button data-action="edit-prose" aria-label="Edit prose cell" title="Edit">edit</button>
    <button class="delete-btn" data-action="delete-cell" aria-label="Delete cell" title="Delete cell"><svg class="icon-svg small"><use href="#i-trash"/></svg></button>`;
  div.appendChild(actions);
  const summary = document.createElement('div');
  summary.className = 'cell-summary';
  summary.textContent =
    (cell.cellSource || '')
      .replace(/^#+\s*/, '')
      .split('\n')[0]
      .trim() || '(empty)';
  div.appendChild(summary);
  const rendered = document.createElement('div');
  rendered.className = 'prose-rendered';
  rendered.innerHTML = renderProseHTML(cell.cellSource);
  renderMath(rendered);
  div.appendChild(rendered);
  const textarea = document.createElement('textarea');
  textarea.className = 'prose-edit';
  textarea.value = cell.cellSource;
  textarea.addEventListener('blur', () => finishEditProse(cell.cellId, textarea));
  textarea.addEventListener('input', () => {
    textarea.style.height = 'auto';
    textarea.style.height = Math.max(80, textarea.scrollHeight) + 'px';
  });
  textarea.addEventListener('keydown', (e) => {
    if (e.key === 'Escape') finishEditProse(cell.cellId, textarea);
  });
  div.appendChild(textarea);
  return div;
}

function makeAddRow(afterId) {
  const row = document.createElement('div');
  row.className = 'add-cell-row';
  row.dataset.after = afterId;
  row.innerHTML =
    `<button class="add-cell-desktop" data-action="add-cell-code" data-after="${afterId}" title="Insert a code cell here">+ Code</button>` +
    `<button class="add-cell-desktop" data-action="add-cell-prose" data-after="${afterId}" title="Insert a Markdown cell here">+ Markdown</button>` +
    `<button class="add-cell-mobile" data-action="open-mobile-insert-sheet" data-after="${afterId}" aria-label="Add cell" title="Add cell"><svg class="icon-svg small"><use href="#i-plus"/></svg></button>`;
  return row;
}

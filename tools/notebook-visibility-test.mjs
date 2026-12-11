// Code-cell visibility (`-- hide` / `# hide`) across the editor helpers,
// notebook-mode dashboard renderer, and WASM share runner — tested without a
// browser.
//
//   node tools/notebook-visibility-test.mjs
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const read = (rel) => readFileSync(new URL('../' + rel, import.meta.url), 'utf8');

// ── 1. Editor directive helpers (`13b-cell-visibility.js`) ──────
const visHelpers = new Function(
  read('static/src/index/js/13b-cell-visibility.js') +
    '\nreturn { hasHideDirective, isCellHiddenInExport, stripHideLines, setHideDirective, isSetupOnlyCell };'
)();

// Haskell `-- hide`
assert.equal(visHelpers.hasHideDirective('x = 1', 'Haskell'), false);
assert.equal(visHelpers.hasHideDirective('-- hide\nx = 1', 'Haskell'), true);
assert.equal(visHelpers.hasHideDirective('  --   hide  \nx = 1', 'Haskell'), true);
assert.equal(visHelpers.hasHideDirective('-- hidden\nx = 1', 'Haskell'), false);
assert.equal(visHelpers.hasHideDirective('# hide\nx = 1', 'Haskell'), false);

// Preserves leading `-- cabal:` lines at the top when inserting `-- hide`
assert.equal(
  visHelpers.setHideDirective(
    '-- cabal: build-depends: text\nimport Data.Text (Text)\nx = 1',
    'Haskell',
    true
  ),
  '-- cabal: build-depends: text\n-- hide\nimport Data.Text (Text)\nx = 1'
);

// Idempotent enable + clean removal
const hsHidden = visHelpers.setHideDirective('x = 1\ny = 2', 'Haskell', true);
assert.equal(hsHidden, '-- hide\nx = 1\ny = 2');
assert.equal(visHelpers.setHideDirective(hsHidden, 'Haskell', true), hsHidden);
assert.equal(visHelpers.setHideDirective(hsHidden, 'Haskell', false), 'x = 1\ny = 2');

// Python `# hide`
assert.equal(visHelpers.hasHideDirective('import numpy as np', 'Python'), false);
const pyHidden = visHelpers.setHideDirective('import numpy as np\nx = 1', 'Python', true);
assert.equal(pyHidden, '# hide\nimport numpy as np\nx = 1');
assert.equal(visHelpers.hasHideDirective(pyHidden, 'Python'), true);
assert.equal(visHelpers.stripHideLines(pyHidden, 'Python'), 'import numpy as np\nx = 1');
assert.equal(visHelpers.setHideDirective(pyHidden, 'Python', false), 'import numpy as np\nx = 1');

// `isSetupOnlyCell` heuristic for "Hide setup"
assert.equal(
  visHelpers.isSetupOnlyCell(
    '-- cabal: build-depends: containers\n{-# LANGUAGE OverloadedStrings #-}\nimport Data.Map (Map)\n:set -Wall',
    'Haskell'
  ),
  true
);
assert.equal(
  visHelpers.isSetupOnlyCell('import Data.List (sort)\nresult = sort [3, 1, 2]', 'Haskell'),
  false
);
assert.equal(
  visHelpers.isSetupOnlyCell(
    'import pandas as pd\nfrom math import sqrt\n%matplotlib inline',
    'Python'
  ),
  true
);
assert.equal(
  visHelpers.isSetupOnlyCell('import pandas as pd\ndf = pd.DataFrame()', 'Python'),
  false
);

// ── 2. Minimal DOM shim for dashboard reader + WASM runner ──────
class MiniEl {
  constructor(tag) {
    this.tagName = tag.toUpperCase();
    this.className = '';
    this.id = '';
    this.dataset = {};
    this.style = {};
    this.attributes = {};
    this.children = [];
    this.parentNode = null;
    this.listeners = {};
    this._text = '';
    this._html = '';
    const self = this;
    this.classList = {
      _set() {
        return new Set(self.className.split(/\s+/).filter(Boolean));
      },
      add(...cls) {
        const s = this._set();
        cls.forEach((c) => s.add(c));
        self.className = [...s].join(' ');
      },
      remove(...cls) {
        const s = this._set();
        cls.forEach((c) => s.delete(c));
        self.className = [...s].join(' ');
      },
      contains(c) {
        return this._set().has(c);
      },
      toggle(c, force) {
        const s = this._set();
        const next = force === undefined ? !s.has(c) : !!force;
        if (next) s.add(c);
        else s.delete(c);
        self.className = [...s].join(' ');
        return next;
      },
    };
  }
  get textContent() {
    if (this.children.length) return this.children.map((c) => c.textContent).join('');
    return this._text;
  }
  set textContent(v) {
    this.children = [];
    this._text = String(v);
  }
  get innerHTML() {
    return this._html;
  }
  set innerHTML(v) {
    this.children = [];
    this._html = String(v);
  }
  setAttribute(k, v) {
    this.attributes[k] = String(v);
  }
  getAttribute(k) {
    return this.attributes[k] ?? null;
  }
  addEventListener(ev, fn) {
    (this.listeners[ev] ||= []).push(fn);
  }
  click() {
    (this.listeners.click || []).forEach((fn) => fn({ stopPropagation() {}, preventDefault() {} }));
  }
  appendChild(child) {
    if (child.parentNode) child.remove();
    child.parentNode = this;
    this.children.push(child);
    return child;
  }
  append(...nodes) {
    nodes.forEach((n) => this.appendChild(n));
  }
  insertBefore(node, ref) {
    if (node.parentNode) node.remove();
    node.parentNode = this;
    if (!ref) {
      this.children.push(node);
      return node;
    }
    const idx = this.children.indexOf(ref);
    if (idx < 0) this.children.push(node);
    else this.children.splice(idx, 0, node);
    return node;
  }
  remove() {
    if (!this.parentNode) return;
    const i = this.parentNode.children.indexOf(this);
    if (i >= 0) this.parentNode.children.splice(i, 1);
    this.parentNode = null;
  }
  get nextSibling() {
    if (!this.parentNode) return null;
    const i = this.parentNode.children.indexOf(this);
    return this.parentNode.children[i + 1] || null;
  }
  get nextElementSibling() {
    return this.nextSibling;
  }
  matches(sel) {
    if (sel === 'table') return this.tagName === 'TABLE';
    if (sel === 'code.language-haskell')
      return this.tagName === 'CODE' && this.classList.contains('language-haskell');
    if (sel === '.dash-code[data-lang="Haskell"]')
      return this.classList.contains('dash-code') && this.dataset.lang === 'Haskell';
    if (sel === '.dash-code:not([data-lang="Python"])')
      return this.classList.contains('dash-code') && this.dataset.lang !== 'Python';
    if (sel === 'main') return this.tagName === 'MAIN';
    if (sel.startsWith('.')) return this.classList.contains(sel.slice(1));
    return false;
  }
  querySelectorAll(sel) {
    const out = [];
    const walk = (n) => {
      for (const c of n.children) {
        if (c.matches(sel)) out.push(c);
        walk(c);
      }
    };
    walk(this);
    return out;
  }
  querySelector(sel) {
    return this.querySelectorAll(sel)[0] || null;
  }
}

function makeDoc() {
  const head = new MiniEl('head');
  const body = new MiniEl('body');
  const main = new MiniEl('main');
  const titleEl = new MiniEl('h1');
  titleEl.id = 'dashboard-title';
  const mainContent = new MiniEl('div');
  mainContent.id = 'main-content';
  main.appendChild(mainContent);
  body.append(titleEl, main);
  return {
    title: '',
    head,
    body,
    mainContent,
    createElement: (t) => new MiniEl(t),
    getElementById: (id) => {
      if (id === 'dashboard-title') return titleEl;
      if (id === 'main-content') return mainContent;
      return body.querySelectorAll('.' + id)[0] || null;
    },
    querySelectorAll: (sel) => body.querySelectorAll(sel),
    querySelector: (sel) => (sel === 'main' ? main : body.querySelector(sel)),
  };
}

// ── 3. Notebook-mode reader rendering + toggle (`05-render.js`) ─
const doc = makeDoc();
const renderedOutputs = [];
const dashRender = new Function(
  'document',
  'window',
  'renderMode',
  'HLJS_LANG',
  'marked',
  'formatTitle',
  'renderOutput',
  'renderWidgetOutput',
  read('static/src/dashboard/js/05-render.js') + '\nreturn { renderDashboard };'
)(
  doc,
  {},
  'notebook',
  { Haskell: 'haskell', Python: 'python' },
  { parse: (s) => `<p>${s}</p>` },
  (t) => t,
  (card, out) => {
    card.textContent = out;
    renderedOutputs.push(out);
  },
  () => {}
);

dashRender.renderDashboard({
  nbTitle: 'Demo',
  nbCells: [
    {
      cellId: 1,
      cellType: 'CodeCell',
      cellLang: 'Haskell',
      cellSource: '-- hide\nimport Data.List (sort)\nnums = [3, 1, 2]',
      cellOutputs: [{ oiMime: 'text/plain', oiOutput: 'setup ok' }],
      cellError: null,
    },
    {
      cellId: 2,
      cellType: 'CodeCell',
      cellLang: 'Haskell',
      cellSource: 'sorted = sort nums',
      cellOutputs: [{ oiMime: 'text/plain', oiOutput: '[1,2,3]' }],
      cellError: null,
    },
    {
      cellId: 3,
      cellType: 'CodeCell',
      cellLang: 'Python',
      cellSource: '# hide\nimport sys',
      cellOutputs: [],
      cellError: null,
    },
  ],
});

// Hidden cell 1 + Python cell 3 are wrapped in `.dash-code-fold`; logic cell 2 is shown directly.
const folds = doc.mainContent.querySelectorAll('.dash-code-fold');
assert.equal(folds.length, 2);
assert.equal(folds[0].dataset.cellId, 1);
assert.equal(folds[0].classList.contains('expanded'), false);

const toggleBtn = folds[0].querySelector('.dash-code-toggle');
assert.equal(toggleBtn.textContent, '▸ Show code');
assert.equal(toggleBtn.getAttribute('aria-expanded'), 'false');

// `-- hide` was stripped from the displayed setup source
const hiddenCodeBlock = folds[0].querySelector('.dash-code');
assert.equal(hiddenCodeBlock.textContent, 'import Data.List (sort)\nnums = [3, 1, 2]');

// Clicking the reader toggle expands and collapses the setup code
toggleBtn.click();
assert.equal(folds[0].classList.contains('expanded'), true);
assert.equal(toggleBtn.textContent, '▾ Hide code');
assert.equal(toggleBtn.getAttribute('aria-expanded'), 'true');
toggleBtn.click();
assert.equal(folds[0].classList.contains('expanded'), false);

// Hidden cell's output is still rendered outside the collapsed fold
assert.deepEqual(renderedOutputs, ['setup ok', '[1,2,3]']);

// ── 4. WASM runner mounts 1:1 with Haskell cells, keeping setup collapsed ─
const wasmUi = new Function(
  'document',
  'window',
  'mergeOutputs',
  'renderMimeOutput',
  read('static/src/wasm-run/js/02-source-island.js') +
    '\n' +
    read('static/src/wasm-run/js/07-ui.js') +
    '\nreturn { parseHaskellCells, mountCellControls };'
)(
  doc,
  {},
  (xs) => xs,
  () => {}
);

const parsedHs = wasmUi.parseHaskellCells(
  [
    '```haskell',
    '-- hide',
    'import Data.List (sort)',
    'nums = [3, 1, 2]',
    '```',
    '',
    '```haskell',
    'sorted = sort nums',
    '```',
    '',
    '```python',
    '# hide',
    'import sys',
    '```',
  ].join('\n')
);
assert.equal(parsedHs.length, 2);

const controls = wasmUi.mountCellControls(parsedHs);
assert.equal(controls.length, 2);
// Setup cell's runnable control sits inside the collapsed `.dash-code-body`, with `-- hide` stripped
assert.equal(controls[0].textarea.value, 'import Data.List (sort)\nnums = [3, 1, 2]');
assert.equal(controls[0].root.parentNode.classList.contains('dash-code-body'), true);
assert.equal(folds[0].classList.contains('expanded'), false);
// Visible logic cell's runnable control sits directly in `#main-content` (no fallback `.swasm-panel`)
assert.equal(controls[1].root.parentNode, doc.mainContent);
assert.equal(doc.body.querySelectorAll('.swasm-panel').length, 0);

// Empty fences are skipped and mismatches never append a fallback `.swasm-panel`
assert.equal(wasmUi.parseHaskellCells('```haskell\n\n```\n\n```haskell\nx = 1\n```').length, 1);
assert.equal(wasmUi.mountCellControls([{ index: 0, code: 'x = 1' }]).length, 0);
assert.equal(doc.body.querySelectorAll('.swasm-panel').length, 0);

console.log('✓ notebook code-cell visibility checks passed');

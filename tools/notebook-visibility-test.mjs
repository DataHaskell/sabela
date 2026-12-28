// Code-cell visibility (`-- hide` / `# hide`) across editor helpers,
// notebook-mode dashboard renderer, and WASM share runner — built-in node:test (AAA).
//
//   node --test tools/notebook-visibility-test.mjs
import { describe, it } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

const read = (rel) => readFileSync(new URL('../' + rel, import.meta.url), 'utf8');

const visHelpers = new Function(
  read('static/src/index/js/13b-cell-visibility.js') +
    '\nreturn { hasHideDirective, isCellHiddenInExport, stripHideLines, setHideDirective, isSetupOnlyCell };'
)();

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
    return this.children.length ? this.children.map((c) => c.textContent).join('') : this._text;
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

function mountDemoNotebook() {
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
  return { doc, renderedOutputs };
}

describe('cell visibility directive helpers (AAA)', () => {
  it('recognizes Haskell -- hide and Python # hide directives accurately', () => {
    const samples = [
      ['x = 1', 'Haskell'],
      ['-- hide\nx = 1', 'Haskell'],
      ['  --   hide  \nx = 1', 'Haskell'],
      ['-- hidden\nx = 1', 'Haskell'],
      ['# hide\nx = 1', 'Haskell'],
      ['import numpy as np', 'Python'],
    ];

    const flags = samples.map(([s, l]) => visHelpers.hasHideDirective(s, l));

    assert.deepEqual(flags, [false, true, true, false, false, false]);
  });

  it('inserts -- hide after leading -- cabal: headers and toggles idempotently', () => {
    const withCabal = '-- cabal: build-depends: text\nimport Data.Text (Text)\nx = 1';
    const plain = 'x = 1\ny = 2';
    const py = 'import numpy as np\nx = 1';

    const cabalHidden = visHelpers.setHideDirective(withCabal, 'Haskell', true);
    const hsHidden = visHelpers.setHideDirective(plain, 'Haskell', true);
    const hsIdempotent = visHelpers.setHideDirective(hsHidden, 'Haskell', true);
    const hsShown = visHelpers.setHideDirective(hsHidden, 'Haskell', false);
    const pyHidden = visHelpers.setHideDirective(py, 'Python', true);
    const pyStripped = visHelpers.stripHideLines(pyHidden, 'Python');
    const pyShown = visHelpers.setHideDirective(pyHidden, 'Python', false);

    assert.equal(cabalHidden, '-- cabal: build-depends: text\n-- hide\nimport Data.Text (Text)\nx = 1');
    assert.equal(hsHidden, '-- hide\nx = 1\ny = 2');
    assert.equal(hsIdempotent, hsHidden);
    assert.equal(hsShown, plain);
    assert.equal(pyHidden, '# hide\nimport numpy as np\nx = 1');
    assert.equal(visHelpers.hasHideDirective(pyHidden, 'Python'), true);
    assert.equal(pyStripped, py);
    assert.equal(pyShown, py);
  });

  it('identifies setup-only Haskell and Python cells', () => {
    const hsSetup =
      '-- cabal: build-depends: containers\n{-# LANGUAGE OverloadedStrings #-}\nimport Data.Map (Map)\n:set -Wall';
    const hsLogic = 'import Data.List (sort)\nresult = sort [3, 1, 2]';
    const pySetup = 'import pandas as pd\nfrom math import sqrt\n%matplotlib inline';
    const pyLogic = 'import pandas as pd\ndf = pd.DataFrame()';

    const got = [
      visHelpers.isSetupOnlyCell(hsSetup, 'Haskell'),
      visHelpers.isSetupOnlyCell(hsLogic, 'Haskell'),
      visHelpers.isSetupOnlyCell(pySetup, 'Python'),
      visHelpers.isSetupOnlyCell(pyLogic, 'Python'),
    ];

    assert.deepEqual(got, [true, false, true, false]);
  });
});

describe('dashboard notebook reader & WASM runner visibility (AAA)', () => {
  it('wraps hidden code cells in collapsed .dash-code-fold while keeping outputs visible', () => {
    const { doc, renderedOutputs } = mountDemoNotebook();

    const folds = doc.mainContent.querySelectorAll('.dash-code-fold');
    const toggleBtn = folds[0].querySelector('.dash-code-toggle');
    const hiddenCodeBlock = folds[0].querySelector('.dash-code');

    assert.equal(folds.length, 2);
    assert.equal(folds[0].dataset.cellId, 1);
    assert.equal(folds[0].classList.contains('expanded'), false);
    assert.equal(toggleBtn.textContent, '▸ Show code');
    assert.equal(toggleBtn.getAttribute('aria-expanded'), 'false');
    assert.equal(hiddenCodeBlock.textContent, 'import Data.List (sort)\nnums = [3, 1, 2]');
    assert.deepEqual(renderedOutputs, ['setup ok', '[1,2,3]']);
  });

  it('expands a collapsed code fold when its toggle button is clicked', () => {
    const { doc } = mountDemoNotebook();
    const fold = doc.mainContent.querySelectorAll('.dash-code-fold')[0];
    const toggleBtn = fold.querySelector('.dash-code-toggle');

    toggleBtn.click();

    assert.equal(fold.classList.contains('expanded'), true);
    assert.equal(toggleBtn.textContent, '▾ Hide code');
    assert.equal(toggleBtn.getAttribute('aria-expanded'), 'true');
  });

  it('mounts WASM cell controls 1:1 with Haskell cells and keeps hidden setup collapsed', () => {
    const { doc } = mountDemoNotebook();
    const fold = doc.mainContent.querySelectorAll('.dash-code-fold')[0];
    const wasmUi = new Function(
      'document',
      'window',
      'mergeOutputs',
      'renderMimeOutput',
      read('static/src/wasm-run/js/02-source-island.js') +
        '\n' +
        read('static/src/wasm-run/js/07-ui.js') +
        '\nreturn { parseHaskellCells, mountCellControls };'
    )(doc, {}, (xs) => xs, () => {});
    const md = [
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
    ].join('\n');

    const parsedHs = wasmUi.parseHaskellCells(md);
    const controls = wasmUi.mountCellControls(parsedHs);
    const skippedEmpty = wasmUi.parseHaskellCells('```haskell\n\n```\n\n```haskell\nx = 1\n```');
    const mismatched = wasmUi.mountCellControls([{ index: 0, code: 'x = 1' }]);

    assert.equal(parsedHs.length, 2);
    assert.equal(controls.length, 2);
    assert.equal(controls[0].textarea.value, 'import Data.List (sort)\nnums = [3, 1, 2]');
    assert.equal(controls[0].root.parentNode.classList.contains('dash-code-body'), true);
    assert.equal(fold.classList.contains('expanded'), false);
    assert.equal(controls[1].root.parentNode, doc.mainContent);
    assert.equal(skippedEmpty.length, 1);
    assert.equal(mismatched.length, 0);
    assert.equal(doc.body.querySelectorAll('.swasm-panel').length, 0);
  });

  it('splits WASM stdout MIME envelopes into typed output blocks and drops empty chunks', () => {
    const wasmDisplay = new Function(
      read('static/src/wasm-run/js/02b-display.js') +
        '\nreturn { SABELA_DISPLAY_HS, parseMimeOutputs };'
    )();
    const raw = [
      'intro line',
      '<!-- MIME:image/svg+xml -->',
      '<svg><circle r="5"/></svg>',
      '<!-- MIME:text/plain -->',
      '',
      '---MIME:text/html---',
      '<b>hello</b>',
      '<!-- MIME:text/plain -->',
      '42',
    ].join('\n');

    const blocks = wasmDisplay.parseMimeOutputs(raw);

    assert.equal(blocks.length, 4);
    assert.deepEqual(blocks[0], { oiMime: 'text/plain', oiOutput: 'intro line' });
    assert.deepEqual(blocks[1], { oiMime: 'image/svg+xml', oiOutput: '<svg><circle r="5"/></svg>' });
    assert.deepEqual(blocks[2], { oiMime: 'text/html', oiOutput: '<b>hello</b>' });
    assert.deepEqual(blocks[3], { oiMime: 'text/plain', oiOutput: '42' });
    assert.equal(wasmDisplay.SABELA_DISPLAY_HS.includes('module Sabela.Display'), true);
  });

  it('assembles multi-line cells into SabelaCells and maps compile errors back to cells', () => {
    const prog = new Function(
      read('static/src/wasm-run/js/04-program.js') +
        '\nreturn { assembleModule, mapModuleErrors };'
    )();
    const live = [
      {
        index: 0,
        code: [
          '-- cabal: build-depends: dataframe-mhs, granite',
          'import Data.List (sort)',
          'greet name =',
          '  case name of',
          '    "" -> "hi"',
          '    s  -> "hi " ++ s',
        ].join('\n'),
      },
      {
        index: 1,
        code: ['do', '  let m = greet "world"', '  putStrLn m'].join('\n'),
      },
      {
        index: 2,
        code: 'svg "<svg width=\\"20\\"></svg>"',
      },
    ];

    const mod = prog.assembleModule(live, [0, 1, 2], new Set([1, 2]));
    const cell1Line = mod.lineMap.find((r) => r.cellIndex === 1).startLine;
    const errMap = prog.mapModuleErrors(
      `error: "./SabelaCells.hs": line ${cell1Line}, col 1: bad`,
      mod.lineMap
    );

    assert.equal(mod.source.includes('module SabelaCells where'), true);
    assert.equal(mod.source.includes('import Data.List (sort)'), true);
    assert.equal(mod.source.includes('-- cabal:'), false);
    assert.deepEqual(mod.evalCells, [1, 2]);
    assert.equal(errMap.has(1), true);
  });

  it('desugars top-level IO binds (<-) into SabelaCells and tracks reactive dependencies', () => {
    const prog = new Function(
      read('static/src/wasm-run/js/04-program.js') +
        '\nreturn { assembleModule, buildDeps, isDeclarationCell };'
    )();
    const live = [
      { index: 0, code: 'df <- D.readCsv "iris.csv" -- load iris' },
      { index: 1, code: '(a, b) <-\n  pure (1, 2)' },
      { index: 2, code: 'D.take a df' },
    ];

    const deps = prog.buildDeps(live);
    const mod = prog.assembleModule(live, [0, 1, 2], new Set([0, 1, 2]));

    assert.equal(prog.isDeclarationCell(live[0].code), true);
    assert.equal(deps.revDeps.get(0).has(2), true);
    assert.equal(deps.revDeps.get(1).has(2), true);
    assert.equal(mod.source.includes('import qualified System.IO.Unsafe as SabelaUnsafe'), true);
    assert.equal(
      mod.source.includes('df = SabelaUnsafe.unsafePerformIO (D.readCsv "iris.csv") -- load iris'),
      true
    );
    assert.equal(mod.source.includes('(a, b) = SabelaUnsafe.unsafePerformIO ('), true);
    assert.deepEqual(mod.evalCells, [2]);
  });

  it('allows -- cabal: cells when all requested packages are in WASM_BUNDLED_PACKAGES', () => {
    const fork = new Function(
      read('static/src/wasm-run/js/01-constants.js') +
        '\n' +
        read('static/src/wasm-run/js/05-fork-nudge.js') +
        '\nreturn { WASM_BUNDLED_PACKAGES, parseCabalDeps, cellNeedsFork };'
    )();
    const dfCell = '-- cabal: build-depends: dataframe-mhs >= 0.1, granite\nimport DataFrame';
    const nativeCell = '-- cabal: build-depends: inline-python\nimport Python';

    const beforeBundled = fork.cellNeedsFork(dfCell);
    fork.WASM_BUNDLED_PACKAGES.add('dataframe-mhs');
    fork.WASM_BUNDLED_PACKAGES.add('granite');
    const afterBundled = fork.cellNeedsFork(dfCell);
    const stillNeedsFork = fork.cellNeedsFork(nativeCell);

    assert.equal(beforeBundled, true);
    assert.equal(afterBundled, false);
    assert.equal(stillNeedsFork, true);
  });
});

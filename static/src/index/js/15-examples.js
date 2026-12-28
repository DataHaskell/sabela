// ── Examples ─────────────────────────────────────────────────────
let examplesFilter = '';
const collapsedExampleCats = new Set(['Haskell fundamentals', 'Libraries']);

const ANALYTICAL_EXAMPLES = [
  {
    exCategory: 'Getting started',
    exTitle: 'Load a CSV dataset',
    exDesc: 'Read a CSV file into a typed dataframe',
    exCode:
      '-- cabal: build-depends: dataframe\n' +
      'import qualified DataFrame as D\n\n' +
      'df <- D.readCsv "examples/data/iris.csv"\n' +
      'df',
  },
  {
    exCategory: 'Exploring data',
    exTitle: 'Summary statistics',
    exDesc: 'Inspect column distributions, means, and missing values',
    exCode: 'D.describeColumns df',
  },
  {
    exCategory: 'Exploring data',
    exTitle: 'Compare groups',
    exDesc: 'Group rows by a category and compute averages',
    exCode:
      'D.groupBy ["species"] df\n' +
      '  |> D.aggregate [D.mean (D.col @Double "sepal_length") `D.as` "avg_sepal"]',
  },
  {
    exCategory: 'Cleaning data',
    exTitle: 'Filter rows & drop missing',
    exDesc: 'Keep rows matching a condition and remove nulls',
    exCode:
      'df\n' +
      '  |> D.filterWhere (D.col @Double "sepal_length" .>. D.lit 5.0)',
  },
];

const EXAMPLE_CATEGORY_MAP = {
  'Getting started': 'Getting started',
  'Exploring data': 'Exploring data',
  'Cleaning data': 'Cleaning data',
  Charts: 'Visualization',
  Plotting: 'Visualization',
  Widgets: 'Interactive analysis',
  Display: 'Reports & output',
  Libraries: 'Libraries',
  Basics: 'Haskell fundamentals',
};

const EXAMPLE_CATEGORY_ORDER = [
  'Getting started',
  'Exploring data',
  'Cleaning data',
  'Visualization',
  'Interactive analysis',
  'Reports & output',
  'Libraries',
  'Haskell fundamentals',
];

async function loadExamples() {
  try {
    examples = await api('GET', 'examples');
    renderExamples();
  } catch (e) {
    console.error('Failed to load examples:', e);
  }
}

async function insertExampleCell(ex) {
  const afterId =
    notebook && notebook.nbCells.length > 0
      ? notebook.nbCells[notebook.nbCells.length - 1].cellId
      : -1;
  await api('POST', 'cell', {
    icAfter: afterId,
    icType: 'CodeCell',
    icLang: 'Haskell',
    icSource: ex.exCode,
  });
  const nb = await api('GET', 'notebook');
  render(nb);
  setStatus('Inserted cell: ' + ex.exTitle, '');
}

function buildExampleCard(ex) {
  const card = document.createElement('div');
  card.className = 'example-card';

  const header = document.createElement('div');
  header.className = 'example-card-header';
  header.title = 'Click to preview code';
  header.innerHTML =
    `<div class="example-card-text">` +
    `<span class="title">${esc(ex.exTitle)}</span>` +
    (ex.exDesc ? `<span class="desc">${esc(ex.exDesc)}</span>` : '') +
    `</div>` +
    `<span class="example-card-meta">` +
    `<button type="button" class="example-quick-insert" title="Insert as a new code cell at the end of the notebook">+ Insert</button>` +
    `<span class="example-chev" aria-hidden="true">▸</span>` +
    `</span>`;

  const quickBtn = header.querySelector('.example-quick-insert');
  quickBtn.addEventListener('click', (e) => {
    e.stopPropagation();
    insertExampleCell(ex);
  });
  header.addEventListener('click', () => card.classList.toggle('expanded'));

  const body = document.createElement('div');
  body.className = 'example-card-body';

  const code = document.createElement('div');
  code.className = 'example-code';
  code.textContent = ex.exCode;

  const actions = document.createElement('div');
  actions.className = 'example-actions';
  const insertBtn = document.createElement('button');
  insertBtn.type = 'button';
  insertBtn.className = 'insert-btn';
  insertBtn.textContent = '+ Insert cell';
  insertBtn.addEventListener('click', (e) => {
    e.stopPropagation();
    insertExampleCell(ex);
  });

  const copyBtn = document.createElement('button');
  copyBtn.type = 'button';
  copyBtn.textContent = 'Copy code';
  const copiedSpan = document.createElement('span');
  copiedSpan.className = 'copied';
  copiedSpan.textContent = 'Copied';
  copyBtn.addEventListener('click', (e) => {
    e.stopPropagation();
    navigator.clipboard.writeText(ex.exCode);
    copiedSpan.classList.add('show');
    setTimeout(() => copiedSpan.classList.remove('show'), 1500);
  });

  actions.appendChild(insertBtn);
  actions.appendChild(copyBtn);
  actions.appendChild(copiedSpan);
  body.appendChild(code);
  body.appendChild(actions);
  card.appendChild(header);
  card.appendChild(body);
  return card;
}

function renderExamplesList(listHost) {
  listHost.innerHTML = '';
  const q = examplesFilter.trim().toLowerCase();
  const categories = {};
  const combined = [...ANALYTICAL_EXAMPLES, ...(examples || [])];
  for (const ex of combined) {
    const cat = EXAMPLE_CATEGORY_MAP[ex.exCategory] || ex.exCategory;
    if (q) {
      const hay = `${cat} ${ex.exTitle} ${ex.exDesc || ''} ${ex.exCode || ''}`.toLowerCase();
      if (!hay.includes(q)) continue;
    }
    if (!categories[cat]) categories[cat] = [];
    categories[cat].push(ex);
  }

  const entries = Object.entries(categories).sort(([a], [b]) => {
    const ia = EXAMPLE_CATEGORY_ORDER.indexOf(a);
    const ib = EXAMPLE_CATEGORY_ORDER.indexOf(b);
    return (ia < 0 ? 99 : ia) - (ib < 0 ? 99 : ib);
  });
  if (!entries.length) {
    const empty = document.createElement('div');
    empty.className = 'example-empty';
    empty.textContent = q ? 'No matching examples.' : 'No examples available.';
    listHost.appendChild(empty);
    return;
  }

  for (const [cat, exs] of entries) {
    const isCollapsed = !q && collapsedExampleCats.has(cat);
    const catDiv = document.createElement('div');
    catDiv.className = 'example-category' + (isCollapsed ? ' collapsed' : '');

    const title = document.createElement('button');
    title.type = 'button';
    title.className = 'example-category-title';
    title.setAttribute('aria-expanded', isCollapsed ? 'false' : 'true');
    title.innerHTML =
      `<span class="example-cat-chev" aria-hidden="true">${isCollapsed ? '▸' : '▾'}</span>` +
      `<span class="example-cat-name">${esc(cat)}</span>` +
      `<span class="example-cat-count">${exs.length}</span>`;
    title.addEventListener('click', () => {
      if (collapsedExampleCats.has(cat)) collapsedExampleCats.delete(cat);
      else collapsedExampleCats.add(cat);
      renderExamplesList(listHost);
    });
    catDiv.appendChild(title);

    const items = document.createElement('div');
    items.className = 'example-category-items';
    for (const ex of exs) items.appendChild(buildExampleCard(ex));
    catDiv.appendChild(items);
    listHost.appendChild(catDiv);
  }
}

function renderExamples() {
  const container = document.getElementById('panel-examples');
  if (!container) return;
  container.innerHTML = '';

  const searchWrap = document.createElement('div');
  searchWrap.className = 'example-search';
  const input = document.createElement('input');
  input.type = 'search';
  input.placeholder = 'Filter examples…';
  input.value = examplesFilter;
  input.setAttribute('aria-label', 'Filter examples');
  searchWrap.appendChild(input);

  const hint = document.createElement('div');
  hint.className = 'example-hint';
  hint.textContent = 'Click an item to preview code, or + Insert to add a cell.';

  const listHost = document.createElement('div');
  listHost.className = 'example-list';

  input.addEventListener('input', () => {
    examplesFilter = input.value;
    renderExamplesList(listHost);
  });

  container.appendChild(searchWrap);
  container.appendChild(hint);
  container.appendChild(listHost);
  renderExamplesList(listHost);
}

function esc(s) {
  const d = document.createElement('div');
  d.textContent = s;
  return d.innerHTML;
}

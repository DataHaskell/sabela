// ── File explorer ────────────────────────────────────────────────
// Which folders are open in the explorer. Persisted to localStorage so the
// tree comes back the way it was left after a reload. '' is the root.
const EXPANDED_DIRS_KEY = 'sabela:expandedDirs';
function loadExpandedDirs() {
  try {
    const raw = localStorage.getItem(EXPANDED_DIRS_KEY);
    if (raw) return new Set(['', ...JSON.parse(raw)]);
  } catch (e) {}
  return new Set(['']);
}
function persistExpandedDirs() {
  try {
    localStorage.setItem(
      EXPANDED_DIRS_KEY,
      JSON.stringify([...expandedDirs].filter((p) => p !== ''))
    );
  } catch (e) {}
}
const expandedDirs = loadExpandedDirs();

function collapseAllDirs() {
  expandedDirs.clear();
  expandedDirs.add('');
  persistExpandedDirs();
  refreshFiles();
}

// Live-filter the rendered tree by filename. Limitation: only the
// currently loaded (expanded) rows are filtered; collapsed folders aren't
// fetched just to search them.
function applyFileFilter() {
  const q = (document.getElementById('file-filter').value || '').trim().toLowerCase();
  const rows = document.getElementById('file-tree').querySelectorAll('.file-entry');
  rows.forEach((row) => {
    const name = (row.dataset.name || '').toLowerCase();
    let show = !q || name.includes(q);
    if (q && !show && row.dataset.isDir === '1') {
      const child = row.nextElementSibling;
      show = !!(
        child &&
        Array.from(child.querySelectorAll('.file-entry')).some((r) =>
          (r.dataset.name || '').toLowerCase().includes(q)
        )
      );
    }
    row.style.display = show ? '' : 'none';
  });
}

// A folder row's glyph pair: the expand chevron, then the folder.
function treeGlyph(open) {
  const chev = open ? 'i-chev-down' : 'i-chev-right';
  return `<svg class="icon-svg chev"><use href="#${chev}"/></svg><svg class="icon-svg"><use href="#i-folder"/></svg>`;
}

// The sidebar folds to nothing and remembers the choice; the top-bar button
// reflects it.
function toggleSidebar(show) {
  const sb = document.getElementById('sidebar');
  const collapsed = show == null ? !sb.classList.contains('collapsed') : !show;
  sb.classList.toggle('collapsed', collapsed);
  const btn = document.getElementById('btn-sidebar-toggle');
  if (btn) btn.setAttribute('aria-pressed', collapsed ? 'false' : 'true');
  try {
    if (!window.matchMedia('(max-width: 40em)').matches) {
      localStorage.setItem('sabela-sidebar', collapsed ? 'closed' : 'open');
    }
  } catch (_e) {}
  if (typeof syncWorkspaceChrome === 'function') syncWorkspaceChrome();
}

const FILE_INTERNAL_NAMES = new Set([
  'dist-newstyle',
  'node_modules',
  '.stack-work',
  '_build',
  '.venv',
  'src',
  'src-contract',
  'src-contract-ghc94',
  'src-contract-ghc96',
  'src-ai-core',
  'app',
  'test',
  'tools',
  'infra',
  'spike',
  'eval',
  'cli-skill',
  'display',
  'prelude',
  'static',
  'scripts',
  'sabela-hub',
  'sabela-notebook',
  'siza-client',
  'Dockerfile',
  'Makefile',
  'sabela.cabal',
  'cabal.project',
  'cabal.project.local',
  'fourmolu.yaml',
  'CHANGELOG.md',
  'LICENSE',
  'ARCHITECTURE.md',
  'AGENTS.md',
  'CLAUDE.md',
  'test_examples.sh',
]);

let showAllWorkspaceFiles = (() => {
  try {
    return localStorage.getItem('sabela-show-all-files') === '1';
  } catch (_e) {
    return false;
  }
})();

function toggleShowAllFiles() {
  showAllWorkspaceFiles = !showAllWorkspaceFiles;
  try {
    localStorage.setItem('sabela-show-all-files', showAllWorkspaceFiles ? '1' : '0');
  } catch (_e) {}
  syncShowAllFilesButton();
  refreshFiles();
}

function syncShowAllFilesButton() {
  const btn = document.getElementById('btn-show-all-files');
  if (!btn) return;
  btn.setAttribute('aria-pressed', showAllWorkspaceFiles ? 'true' : 'false');
  btn.classList.toggle('active', showAllWorkspaceFiles);
  btn.title = showAllWorkspaceFiles
    ? 'Showing all workspace files — click to hide internal project directories'
    : 'Hiding internal project directories — click to show all files';
}

async function loadFileTree(path, container, depth) {
  syncShowAllFilesButton();
  try {
    const entries = await api('GET', 'files?path=' + encodeURIComponent(path || '.'));
    container.innerHTML = '';
    for (const entry of entries) {
      // Skip hidden files and, unless toggled on, internal repo/build entries at root
      if (entry.feName.startsWith('.')) continue;
      if (depth === 0 && !showAllWorkspaceFiles && FILE_INTERNAL_NAMES.has(entry.feName)) continue;
      const row = document.createElement('div');
      row.className = 'file-entry';
      row.dataset.path = entry.fePath;
      row.dataset.name = entry.feName;
      row.dataset.isDir = entry.feIsDir ? '1' : '';
      if (notebook && notebook.nbTitle === entry.fePath) row.classList.add('active');
      if (!entry.feIsDir) makeFileDraggable(row, entry.fePath);

      const indent = document.createElement('span');
      indent.className = 'file-indent';
      indent.style.width = depth * 14 + 'px';
      row.appendChild(indent);

      const icon = document.createElement('span');
      icon.className = 'icon' + (entry.feIsDir ? ' dir' : ' file');
      icon.innerHTML = entry.feIsDir
        ? treeGlyph(expandedDirs.has(entry.fePath))
        : '<svg class="icon-svg"><use href="#i-file-text"/></svg>';
      row.appendChild(icon);

      const name = document.createElement('span');
      name.className = 'name';
      name.textContent = entry.feName;
      row.appendChild(name);

      if (entry.feIsDir) {
        const childContainer = document.createElement('div');
        row.onclick = async (e) => {
          e.stopPropagation();
          if (expandedDirs.has(entry.fePath)) {
            expandedDirs.delete(entry.fePath);
            childContainer.innerHTML = '';
            icon.innerHTML = treeGlyph(false);
          } else {
            expandedDirs.add(entry.fePath);
            icon.innerHTML = treeGlyph(true);
            await loadFileTree(entry.fePath, childContainer, depth + 1);
          }
          persistExpandedDirs();
        };
        container.appendChild(row);
        container.appendChild(childContainer);
        if (expandedDirs.has(entry.fePath)) loadFileTree(entry.fePath, childContainer, depth + 1);
      } else {
        row.onclick = () => openFile(entry);
        container.appendChild(row);
      }
    }
    applyFileFilter();
  } catch (e) {
    container.textContent = 'Error loading files';
    console.error(e);
  }
}

async function openFile(entry) {
  const ext = entry.feName.split('.').pop();
  if (ext === 'md') {
    setStatus('Loading ' + entry.fePath + '...', 'running');
    await saveBeforeLeaving();
    activePreviewCm = null;
    try {
      // The notebook that is already open is shown as it stands, with its
      // results; only another notebook is read from disk.
      const same = notebook && notebook.nbTitle === entry.fePath;
      const nb = same
        ? await api('GET', 'notebook')
        : await api('POST', 'load', { lrPath: entry.fePath });
      if (!same) {
        if (typeof resetNotebookView === 'function') resetNotebookView();
        noteNotebookLoaded(nb);
      }
      syncNotebookUrl(nb.nbTitle, !same);
      render(nb);
      setStatus((same ? 'Back to ' : 'Loaded ') + entry.fePath, '');
      refreshFiles();
    } catch (e) {
      setStatus('Load failed: ' + e.message, 'error');
    }
  } else {
    showFilePreview(entry.feName, entry.fePath);
  }
}

// The active non-notebook editor, tracked so periodic autosave can flush
// it. Only set once the file is fully loaded and therefore editable.

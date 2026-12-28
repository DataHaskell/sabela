// ── Workspace layout: resizable sidebars, focus mode, wide view, mobile backdrop ──

const SIDEBAR_MIN_PX = 176;
const SIDEBAR_MAX_PX = 440;
const PANEL_MIN_PX = 240;
const PANEL_MAX_PX = 620;

function applySavedWorkspacePrefs() {
  try {
    const sw = parseInt(localStorage.getItem('sabela-sidebar-w') || '', 10);
    if (sw >= SIDEBAR_MIN_PX && sw <= SIDEBAR_MAX_PX) {
      document.documentElement.style.setProperty('--sidebar-w', sw + 'px');
    }
    const pw = parseInt(localStorage.getItem('sabela-panel-w') || '', 10);
    if (pw >= PANEL_MIN_PX && pw <= PANEL_MAX_PX) {
      document.documentElement.style.setProperty('--panel-w', pw + 'px');
    }
    if (localStorage.getItem('sabela-wide-nb') === '1') {
      document.body.classList.add('wide-notebook');
    }
  } catch (_e) {}
}

function syncWorkspaceChrome() {
  const panel = document.getElementById('right-panel');
  const rightHandle = document.getElementById('panel-resize');
  if (panel && rightHandle) {
    rightHandle.classList.toggle('is-hidden', panel.classList.contains('collapsed'));
  }
  syncMobileBackdrop();
}

function syncMobileBackdrop() {
  const backdrop = document.getElementById('mobile-backdrop');
  if (!backdrop) return;
  const isNarrow = window.matchMedia('(max-width: 56.25em)').matches;
  if (!isNarrow) {
    backdrop.classList.remove('show');
    return;
  }
  const sb = document.getElementById('sidebar');
  const rp = document.getElementById('right-panel');
  const sbOpen = window.matchMedia('(max-width: 40em)').matches && sb && !sb.classList.contains('collapsed');
  const rpOpen = rp && !rp.classList.contains('collapsed');
  backdrop.classList.toggle('show', !!(sbOpen || rpOpen));
}

function closeMobileDrawers() {
  if (window.matchMedia('(max-width: 40em)').matches) {
    const sb = document.getElementById('sidebar');
    if (sb && !sb.classList.contains('collapsed')) toggleSidebar(false);
  }
  const rp = document.getElementById('right-panel');
  if (rp && !rp.classList.contains('collapsed')) closePanel();
  syncMobileBackdrop();
}

function bindResizeHandle(handleId, cssVar, storageKey, minPx, maxPx, calcWidth) {
  const handle = document.getElementById(handleId);
  if (!handle) return;
  handle.addEventListener('pointerdown', (e) => {
    if (e.button !== 0 && e.pointerType === 'mouse') return;
    e.preventDefault();
    handle.setPointerCapture(e.pointerId);
    handle.classList.add('dragging');
    document.body.classList.add('resizing-panels');
    let lastW = null;

    const onMove = (ev) => {
      const w = Math.max(minPx, Math.min(maxPx, Math.round(calcWidth(ev))));
      lastW = w;
      document.documentElement.style.setProperty(cssVar, w + 'px');
    };
    const onUp = () => {
      handle.classList.remove('dragging');
      document.body.classList.remove('resizing-panels');
      handle.removeEventListener('pointermove', onMove);
      handle.removeEventListener('pointerup', onUp);
      handle.removeEventListener('pointercancel', onUp);
      if (lastW != null) {
        try {
          localStorage.setItem(storageKey, String(lastW));
        } catch (_e) {}
      }
    };
    handle.addEventListener('pointermove', onMove);
    handle.addEventListener('pointerup', onUp);
    handle.addEventListener('pointercancel', onUp);
  });

  handle.addEventListener('dblclick', () => {
    document.documentElement.style.removeProperty(cssVar);
    try {
      localStorage.removeItem(storageKey);
    } catch (_e) {}
  });
}

let _sabelaDocView = 'notebook';
let _zenIdleTimer = 0;

const DOC_VIEW_MODES = [
  { id: 'notebook', label: 'Notebook', desc: 'Edit code and content', icon: 'i-view-notebook', hint: '' },
  { id: 'dashboard', label: 'Dashboard', desc: 'Interact with widgets and outputs', icon: 'i-view-dashboard', hint: 'Ctrl+Shift+D' },
  { id: 'slides', label: 'Slides', desc: 'Present as a slide deck', icon: 'i-view-slides', hint: 'Ctrl+Shift+P' },
];

function _syncViewSwitcherButton(iconId, labelId) {
  const mode = DOC_VIEW_MODES.find((m) => m.id === _sabelaDocView) || DOC_VIEW_MODES[0];
  const iconEl = document.getElementById(iconId);
  if (iconEl) iconEl.innerHTML = `<use href="#${mode.icon}" />`;
  const labelEl = document.getElementById(labelId);
  if (labelEl) labelEl.textContent = mode.label;
}

function _buildViewModeItemsHTML() {
  return (
    '<div class="vs-heading">View as</div>' +
    DOC_VIEW_MODES.map((m) => {
      const active = m.id === _sabelaDocView;
      const right = active
        ? '<svg class="icon-svg vs-check"><use href="#i-check" /></svg>'
        : m.hint
          ? `<span class="vs-hint">${m.hint}</span>`
          : '';
      return (
        `<button type="button" class="vs-mode-item${active ? ' active' : ''}" role="menuitemradio" ` +
        `aria-checked="${active ? 'true' : 'false'}" data-action="set-doc-view" data-view="${m.id}">` +
        `<svg class="icon-svg vs-mode-icon"><use href="#${m.icon}" /></svg>` +
        `<span class="vs-mode-text"><span class="vs-mode-title">${m.label}</span>` +
        `<span class="vs-mode-desc">${m.desc}</span></span>` +
        `<span class="vs-mode-right">${right}</span></button>`
      );
    }).join('')
  );
}

function renderViewSwitcherMenus() {
  const modesHtml = _buildViewModeItemsHTML();
  const mainList = document.getElementById('view-menu-list');
  if (mainList) {
    const extraEntries = (typeof TOOLBAR_MENUS !== 'undefined' && TOOLBAR_MENUS['view-menu-list']) || [];
    const extraHtml = extraEntries
      .map((e) =>
        e === '---'
          ? '<div class="dd-sep"></div>'
          : typeof e === 'string'
            ? ddLeafHTML(_cmdById(e))
            : ddSubmenuHTML(e)
      )
      .join('');
    mainList.innerHTML = modesHtml + (extraHtml ? '<div class="dd-sep"></div>' + extraHtml : '');
  }
  const zenList = document.getElementById('zen-view-menu-list');
  if (zenList) zenList.innerHTML = modesHtml;
  _syncViewSwitcherButton('view-switcher-icon', 'view-switcher-label');
  _syncViewSwitcherButton('zen-view-switcher-icon', 'zen-view-switcher-label');
}

function setDocumentView(mode) {
  dismissViewTip();
  if (mode === 'slides') {
    closeDropdowns();
    window.open('/slideshow', '_blank');
    return;
  }
  const next = mode === 'dashboard' ? 'dashboard' : 'notebook';
  _sabelaDocView = next;
  document.body.classList.toggle('view-dashboard', next === 'dashboard');
  renderViewSwitcherMenus();
  closeDropdowns();
  if (next === 'notebook' && typeof editors !== 'undefined') {
    requestAnimationFrame(() => {
      Object.values(editors).forEach((cm) => {
        if (cm && typeof cm.refresh === 'function') cm.refresh();
      });
    });
  }
}

function toggleDashboardView() {
  setDocumentView(_sabelaDocView === 'dashboard' ? 'notebook' : 'dashboard');
}

function _bumpZenBarActivity() {
  const bar = document.getElementById('focus-floating-bar');
  if (!bar) return;
  bar.classList.remove('is-idle');
  clearTimeout(_zenIdleTimer);
  if (!document.body.classList.contains('focus-mode')) return;
  _zenIdleTimer = setTimeout(() => {
    if (document.body.classList.contains('focus-mode')) bar.classList.add('is-idle');
  }, 2400);
}

function maybeShowViewTip() {
  const tip = document.getElementById('view-discovery-tip');
  if (!tip) return;
  try {
    if (localStorage.getItem('sabela-view-tip-seen') === '1') return;
  } catch (_e) {}
  tip.hidden = false;
}

function dismissViewTip() {
  const tip = document.getElementById('view-discovery-tip');
  if (tip) tip.hidden = true;
  try {
    localStorage.setItem('sabela-view-tip-seen', '1');
  } catch (_e) {}
}

function toggleFocusMode(force) {
  const on = force == null ? !document.body.classList.contains('focus-mode') : !!force;
  document.body.classList.toggle('focus-mode', on);
  const btn = document.getElementById('btn-focus-mode');
  if (btn) {
    btn.textContent = on ? 'Exit focus' : 'Focus mode';
    btn.title = on ? 'Exit Focus mode (Ctrl+Shift+Z or Esc)' : 'Enter Focus mode (Ctrl+Shift+Z)';
    btn.setAttribute('aria-pressed', on ? 'true' : 'false');
  }
  if (on) {
    closeDropdowns();
    dismissViewTip();
    _bumpZenBarActivity();
  } else {
    clearTimeout(_zenIdleTimer);
    const bar = document.getElementById('focus-floating-bar');
    if (bar) bar.classList.remove('is-idle');
  }
  syncWorkspaceChrome();
}

function toggleWideNotebook(force) {
  const on = force == null ? !document.body.classList.contains('wide-notebook') : !!force;
  document.body.classList.toggle('wide-notebook', on);
  try {
    localStorage.setItem('sabela-wide-nb', on ? '1' : '0');
  } catch (_e) {}
  closeDropdowns();
}

function initWorkspaceLayout() {
  applySavedWorkspacePrefs();
  bindResizeHandle(
    'sidebar-resize',
    '--sidebar-w',
    'sabela-sidebar-w',
    SIDEBAR_MIN_PX,
    SIDEBAR_MAX_PX,
    (ev) => ev.clientX
  );
  bindResizeHandle(
    'panel-resize',
    '--panel-w',
    'sabela-panel-w',
    PANEL_MIN_PX,
    PANEL_MAX_PX,
    (ev) => window.innerWidth - ev.clientX
  );
  document.addEventListener('pointermove', () => {
    if (document.body.classList.contains('focus-mode')) _bumpZenBarActivity();
  });
  document.addEventListener('keydown', () => {
    if (document.body.classList.contains('focus-mode')) _bumpZenBarActivity();
  });
  window.addEventListener('resize', syncMobileBackdrop);
  renderViewSwitcherMenus();
  maybeShowViewTip();
  syncWorkspaceChrome();
}

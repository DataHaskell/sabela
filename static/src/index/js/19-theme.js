// ── Theme handling ───────────────────────────────────────────────
const THEMES = [
  { id: 'default', name: 'Light', mode: 'light', bg: '#f9fbfc', accent: '#509ee3' },
  { id: 'dark', name: 'Dark', mode: 'dark', bg: '#2e353b', accent: '#6cb0ec' },
];
function currentTheme() {
  const t = document.documentElement.dataset.theme;
  return THEMES.some((x) => x.id === t) ? t : 'default';
}
function themeMode(id) {
  return (THEMES.find((x) => x.id === id) || THEMES[0]).mode;
}
// One CodeMirror theme serves every scheme: its colours are CSS variables
// that the active [data-theme] block supplies.
function cmTheme() {
  return 'sabela';
}
function applyTheme(theme, { persist = true } = {}) {
  document.documentElement.dataset.theme = theme;
  if (persist) {
    localStorage.setItem('sabela-theme', theme);
    window.__sabelaThemePinned = true;
  }
  const cm = cmTheme();
  for (const id in editors) {
    try {
      editors[id].setOption('theme', cm);
    } catch {}
  }
  document.querySelectorAll('.cell-output.mime-html iframe').forEach((f) => {
    if (f.dataset.lastContent) {
      loadOutputFrame(f, f.dataset.lastContent);
    }
  });
  markActiveTheme();
}
function markActiveTheme() {
  const cur = currentTheme();
  document
    .querySelectorAll('.theme-menu-item')
    .forEach((el) => el.classList.toggle('active', el.dataset.theme === cur));
}
function buildThemeMenu() {
  let menu = document.getElementById('theme-menu');
  if (menu) return menu;
  menu = document.createElement('div');
  menu.id = 'theme-menu';
  menu.className = 'theme-menu';
  THEMES.forEach((t) => {
    const item = document.createElement('button');
    item.className = 'theme-menu-item';
    item.dataset.theme = t.id;
    item.innerHTML =
      `<span class="sw" style="background:${t.bg}"><i style="background:${t.accent}"></i></span>` +
      `<span class="nm">${t.name}</span>`;
    item.onclick = () => {
      applyTheme(t.id);
      menu.classList.remove('open');
    };
    menu.appendChild(item);
  });
  document.body.appendChild(menu);
  return menu;
}
function openThemePicker() {
  const menu = buildThemeMenu();
  const btn = document.getElementById('theme-toggle') || document.getElementById('view-menu');
  if (btn) {
    const r = btn.getBoundingClientRect();
    menu.style.top = r.bottom + 6 + 'px';
    menu.style.right = Math.max(8, window.innerWidth - r.right) + 'px';
  }
  const open = menu.classList.toggle('open');
  markActiveTheme();
  if (open) {
    setTimeout(() => {
      document.addEventListener(
        'click',
        (e) => {
          if (!menu.contains(e.target) && e.target !== btn && !btn?.contains(e.target))
            menu.classList.remove('open');
        },
        { once: true }
      );
    }, 0);
  }
}
// Kept for the command palette + any keybinding: open the palette picker.
function toggleTheme() {
  openThemePicker();
}
// The vendored face, so an output frame types like the notebook around it.
const IFRAME_FONT_FACE =
  "@font-face{font-family:'Nordwand Mono';font-weight:400;font-display:swap;src:url('/vendor/fonts/NordwandMono-Regular.woff2') format('woff2')}" +
  "@font-face{font-family:'Nordwand Mono';font-weight:500;font-display:swap;src:url('/vendor/fonts/NordwandMono-Medium.woff2') format('woff2')}";
const IFRAME_CONTROL_CSS =
  'input[type=text],input[type=number],select{background:var(--sabela-raised,#fff);color:var(--sabela-fg-bright,#4c5773);border:1px solid var(--sabela-input-border,#dde2e7);border-radius:6px;padding:5px 10px;font-family:inherit;font-size:13px;line-height:1.4;outline:none;transition:border-color .15s,box-shadow .15s}' +
  'input[type=text]:focus,input[type=number]:focus,select:focus{border-color:var(--sabela-accent,#509ee3);box-shadow:0 0 0 3px rgba(var(--sabela-accent-rgb,80,158,227),.16)}' +
  'select{cursor:pointer;padding-right:24px}' +
  'button{background:var(--sabela-raised,#fff);color:var(--sabela-fg-bright,#4c5773);border:1px solid var(--sabela-input-border,#dde2e7);border-radius:6px;padding:6px 14px;font-family:inherit;font-size:13px;font-weight:700;line-height:1.35;cursor:pointer;transition:background .15s,border-color .15s,color .15s}' +
  'button:hover:not(:disabled){border-color:var(--sabela-accent,#509ee3);color:var(--sabela-accent,#509ee3);background:var(--sabela-accent-dim,#eef6fc)}' +
  'input[type=checkbox]{width:16px;height:16px;accent-color:var(--sabela-accent,#509ee3);cursor:pointer;vertical-align:middle}' +
  'input[type=range]{-webkit-appearance:none;appearance:none;height:4px;border-radius:999px;background:var(--sabela-input-border,#dde2e7);accent-color:var(--sabela-accent,#509ee3);cursor:pointer;vertical-align:middle;min-width:140px}' +
  'input[type=range]::-webkit-slider-thumb{-webkit-appearance:none;width:16px;height:16px;border-radius:50%;background:var(--sabela-accent,#509ee3);border:2px solid var(--sabela-raised,#fff);box-shadow:0 1px 3px rgba(76,87,115,.3);cursor:pointer}' +
  'input[type=range]::-moz-range-thumb{width:16px;height:16px;border-radius:50%;background:var(--sabela-accent,#509ee3);border:2px solid var(--sabela-raised,#fff);box-shadow:0 1px 3px rgba(76,87,115,.3);cursor:pointer}' +
  'code{font-family:var(--sabela-font-mono);font-size:12px;background:var(--sabela-surface,#f4f7f9);color:var(--sabela-fg-bright,#4c5773);padding:1px 5px;border-radius:4px}';
function iframeBaseStyle() {
  const cs = getComputedStyle(document.documentElement);
  const v = (n, d) => (cs.getPropertyValue(n) || d).trim();
  const bg = v('--bg-cell', v('--output-html-bg', '#ffffff'));
  const fg = v('--fg-bright', v('--output-html-fg', '#4c5773'));
  const accent = v('--accent', '#509ee3');
  return `<style>${IFRAME_FONT_FACE}:root{${notebookPaletteVars(v, bg, fg, accent)}}*{box-sizing:border-box}body{background:${bg};color:${fg};font-family:var(--sabela-font-sans);font-size:13.5px;line-height:1.5;margin:0;padding:4px 2px}${IFRAME_CONTROL_CSS}</style>`;
}

// The notebook's own palette, handed to an output iframe so a rendered widget
// can look like part of the notebook rather than a white card.
function notebookPaletteVars(v, bg, fg, accent) {
  const dark = currentTheme() === 'dark';
  return [
    `--sabela-surface:${v('--bg-output', dark ? '#22282d' : '#f4f7f9')}`,
    `--sabela-raised:${v('--bg-cell', bg)}`,
    `--sabela-fg:${v('--fg', fg)}`,
    `--sabela-fg-bright:${v('--fg-bright', fg)}`,
    `--sabela-dim:${v('--fg-dim', dark ? '#7d8891' : '#949aab')}`,
    `--sabela-border:${v('--border', dark ? '#3b444c' : '#eeecec')}`,
    `--sabela-input-border:${dark ? '#48525b' : '#dde2e7'}`,
    `--sabela-accent:${accent}`,
    `--sabela-accent-soft:${v('--accent-soft', dark ? '#93c6f2' : '#2d86d4')}`,
    `--sabela-accent-dim:${v('--accent-dim', dark ? '#2f4357' : '#eef6fc')}`,
    `--sabela-accent-rgb:${v('--accent-rgb', dark ? '108,176,236' : '80,158,227')}`,
    `--sabela-danger:${v('--red', dark ? '#ef8c8c' : '#ed6e6e')}`,
    `--sabela-shadow:${v('--shadow-soft', dark ? '0 1px 3px rgba(0,0,0,0.3)' : '0 1px 3px rgba(76,87,115,0.09)')}`,
    "--sabela-font-sans:'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif",
    "--sabela-font-mono:'Nordwand Mono','JetBrains Mono',ui-monospace,SFMono-Regular,monospace",
    '--sabela-live:1',
  ].join(';');
}
// Initial sync (CodeMirror theme will be set once editors mount).
applyTheme(currentTheme(), { persist: false });

// ── Modified indicator: the tab's dot and the status bar's file icon ──
function updateDirtyDot() {
  const dot = document.getElementById('dirty-dot');
  if (dot) dot.classList.toggle('show', !!unsavedChanges);
  const sb = document.getElementById('sb-file');
  if (sb) sb.classList.toggle('dirty', !!unsavedChanges);
}
setInterval(updateDirtyDot, 600);

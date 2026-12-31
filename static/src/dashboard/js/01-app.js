const isStatic = !!window.__SABELA_STATIC__;
const _query = new URLSearchParams(location.search);
// 'notebook' (tutorial) mode shows each code cell's source; 'dashboard'
// (default) shows only prose + outputs. Static shares pin the mode via the
// injected flag; the live editor can request notebook mode with ?mode=notebook.
const renderMode =
  window.__SABELA_RENDER_MODE__ || (_query.get('mode') === 'notebook' ? 'notebook' : 'dashboard');
// ?print=1 — open straight into the browser print dialog (used by the editor's
// "Save as PDF" menu items, which open this page in a new tab).
const autoPrint = _query.get('print') === '1';
const HLJS_LANG = { Haskell: 'haskell', Python: 'python', R: 'r' };
let notebookData = null;

// ── Theme handling (the same picker as the editor; 'sabela-theme' key) ──
const THEMES = [
  { id: 'default', name: 'Light', mode: 'light', bg: '#f9fbfc', accent: '#509ee3' },
  { id: 'dark', name: 'Dark', mode: 'dark', bg: '#2e353b', accent: '#6cb0ec' },
];
function currentTheme() {
  const t = document.documentElement.dataset.theme;
  return THEMES.some((x) => x.id === t) ? t : 'default';
}
function cssVar(name, fallback) {
  return (getComputedStyle(document.documentElement).getPropertyValue(name) || fallback).trim();
}
function applyTheme(theme, { persist = true } = {}) {
  document.documentElement.dataset.theme = theme;
  if (persist) {
    localStorage.setItem('sabela-theme', theme);
    window.__sabelaThemePinned = true;
  }
  // Re-render iframes with the current theme colors.
  document.querySelectorAll('iframe[data-last-content]').forEach((f) => {
    if (!f.dataset.lastContent) return;
    if (f.dataset.staticFrame) {
      f.srcdoc = staticSrcdoc(f.dataset.lastContent, f.dataset.iframeKind || 'content', f.id);
      return;
    }
    try {
      const doc = f.contentDocument || f.contentWindow?.document;
      if (!doc) return;
      doc.open();
      const style = f.dataset.iframeKind === 'widget' ? widgetIframeStyle() : iframeContentStyle();
      doc.write(style + f.dataset.lastContent);
      doc.close();
    } catch {}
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
  const btn = document.getElementById('theme-toggle');
  if (btn) {
    const r = btn.getBoundingClientRect();
    menu.style.top = r.bottom + 6 + 'px';
    menu.style.right = window.innerWidth - r.right + 'px';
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
// The header button's onclick is toggleTheme(); keep the name, open the picker.
function toggleTheme() {
  openThemePicker();
}
const IFRAME_CONTROL_CSS =
  'input[type=text],input[type=number],select{background:var(--sabela-raised,#fff);color:var(--sabela-fg-bright,#4c5773);border:1px solid var(--sabela-input-border,#dde2e7);border-radius:6px;padding:5px 10px;font-family:inherit;font-size:13.5px;line-height:1.4;outline:none;transition:border-color .15s,box-shadow .15s}' +
  'input[type=text]:focus,input[type=number]:focus,select:focus{border-color:var(--sabela-accent,#509ee3);box-shadow:0 0 0 3px rgba(var(--sabela-accent-rgb,80,158,227),.16)}' +
  'select{cursor:pointer;padding-right:24px}' +
  'button{background:var(--sabela-raised,#fff);color:var(--sabela-fg-bright,#4c5773);border:1px solid var(--sabela-input-border,#dde2e7);border-radius:6px;padding:6px 14px;font-family:inherit;font-size:13.5px;font-weight:700;line-height:1.35;cursor:pointer;transition:background .15s,border-color .15s,color .15s}' +
  'button:hover:not(:disabled){border-color:var(--sabela-accent,#509ee3);color:var(--sabela-accent,#509ee3);background:var(--sabela-accent-dim,#eef6fc)}' +
  'input[type=checkbox]{width:16px;height:16px;accent-color:var(--sabela-accent,#509ee3);cursor:pointer;vertical-align:middle}' +
  'input[type=range]{-webkit-appearance:none;appearance:none;height:4px;border-radius:999px;background:var(--sabela-input-border,#dde2e7);accent-color:var(--sabela-accent,#509ee3);cursor:pointer;vertical-align:middle;min-width:140px}' +
  'input[type=range]::-webkit-slider-thumb{-webkit-appearance:none;width:16px;height:16px;border-radius:50%;background:var(--sabela-accent,#509ee3);border:2px solid var(--sabela-raised,#fff);box-shadow:0 1px 3px rgba(76,87,115,.3);cursor:pointer}' +
  'input[type=range]::-moz-range-thumb{width:16px;height:16px;border-radius:50%;background:var(--sabela-accent,#509ee3);border:2px solid var(--sabela-raised,#fff);box-shadow:0 1px 3px rgba(76,87,115,.3);cursor:pointer}' +
  'code{font-family:var(--sabela-font-mono);font-size:12.5px;background:var(--sabela-surface,#f4f7f9);color:var(--sabela-fg-bright,#4c5773);padding:1px 5px;border-radius:4px}';
function iframeContentStyle() {
  const bg = cssVar('--bg-card', '#ffffff');
  const fg = cssVar('--fg', '#4c5773');
  const fgHead = cssVar('--fg-heading', '#4c5773');
  const muted = cssVar('--bg-muted', '#f4f7f9');
  const border = cssVar('--border', '#eeecec');
  const accent = cssVar('--accent', '#509ee3');
  const altRow = `rgba(${cssVar('--accent-rgb', '80,158,227')},0.05)`;
  return `<style>:root{${gridPaletteVars(muted, bg, fg, border, accent)}}*{box-sizing:border-box}body{background:${bg};color:${fg};font-family:var(--sabela-font-sans);font-size:14px;margin:0;padding:12px 16px;line-height:1.55}img{max-width:100%}a{color:${accent}}table{border-collapse:collapse;width:100%;border:1px solid ${border};margin:14px 0;font-size:14px}th,td{padding:10px 14px;text-align:left;border-bottom:1px solid ${border}}tr:last-child td{border-bottom:none}th{background:${muted};color:${fgHead};font-weight:700}tr:nth-child(even) td{background:${altRow}}${IFRAME_CONTROL_CSS}</style>`;
}
// The palette the embedded grid runtime reads (--sabela-*), so a table in an
// export carries this page's theme rather than one derived from its background.
function gridPaletteVars(surface, raised, fg, border, accent) {
  const dark = currentTheme() === 'dark';
  return [
    `--sabela-surface:${surface}`,
    `--sabela-raised:${raised}`,
    `--sabela-fg:${fg}`,
    `--sabela-fg-bright:${cssVar('--fg-heading', fg)}`,
    `--sabela-dim:${cssVar('--fg-dim', dark ? '#8b959e' : '#949aab')}`,
    `--sabela-border:${border}`,
    `--sabela-input-border:${dark ? '#48525b' : '#dde2e7'}`,
    `--sabela-accent:${accent}`,
    `--sabela-accent-soft:${cssVar('--accent-hover', dark ? '#93c6f2' : '#2d86d4')}`,
    `--sabela-accent-dim:${dark ? '#2f4357' : '#eef6fc'}`,
    `--sabela-accent-rgb:${cssVar('--accent-rgb', dark ? '108,176,236' : '80,158,227')}`,
    `--sabela-danger:${cssVar('--err-border', dark ? '#ef8c8c' : '#ed6e6e')}`,
    `--sabela-shadow:${cssVar('--shadow', dark ? '0 1px 3px rgba(0,0,0,0.3)' : '0 1px 3px rgba(76,87,115,0.09)')}`,
    "--sabela-font-sans:'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif",
    "--sabela-font-mono:'Nordwand Mono','JetBrains Mono',ui-monospace,SFMono-Regular,monospace",
  ].join(';');
}

function widgetIframeStyle() {
  const bg = cssVar('--bg-card', '#ffffff');
  const fg = cssVar('--fg', '#4c5773');
  const fgDim = cssVar('--fg-dim', '#949aab');
  const muted = cssVar('--bg-muted', '#f4f7f9');
  const border = cssVar('--border', '#eeecec');
  const accent = cssVar('--accent', '#509ee3');
  return `<style>:root{${gridPaletteVars(muted, bg, fg, border, accent)}}*{box-sizing:border-box}body{background:transparent;color:${fg};font-family:var(--sabela-font-sans);font-size:13.5px;margin:0;padding:8px 12px;line-height:1.45}${IFRAME_CONTROL_CSS}label{font-weight:700;font-size:12.5px;color:${fgDim};display:inline-flex;align-items:center;gap:8px;vertical-align:middle}</style>`;
}

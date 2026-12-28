// ── Shims for the shared MIME renderer (mime-render.js) ───────────────────
//
// The shared renderer calls a few globals that, in the editor, live in other
// partials (19-theme.js, 17-render-prose.js). The export page does not load
// those, so we provide minimal stand-ins with the same names. `_activeTextInput`
// is editor-only state; here it stays a permanently-null global so the
// renderer's focus-restore branch is simply skipped.
var _activeTextInput = null;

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

// Base style injected into every text/html output iframe — mirrors the editor's
// iframeBaseStyle so HTML/SVG widgets look the same in a share. Reads theme
// CSS vars when present, with editor-matching fallbacks.
function iframeBaseStyle() {
  const cs = getComputedStyle(document.documentElement);
  const v = (n, d) => (cs.getPropertyValue(n) || d).trim();
  const bg = v('--bg-cell', v('--output-html-bg', '#ffffff'));
  const fg = v('--fg-bright', v('--output-html-fg', '#4c5773'));
  const accent = v('--accent', '#509ee3');
  return (
    `<style>:root{${notebookPaletteVars(v, bg, fg, accent)}}*{box-sizing:border-box}` +
    `body{background:${bg};color:${fg};` +
    `font-family:var(--sabela-font-sans);font-size:13.5px;line-height:1.5;` +
    `margin:0;padding:8px 10px}` +
    `${IFRAME_CONTROL_CSS}</style>`
  );
}

// The page's palette, handed to the iframe so a grid renders in the share's
// theme rather than as a white card — the editor's notebookPaletteVars.
function notebookPaletteVars(v, bg, fg, accent) {
  const dark = document.documentElement.dataset.theme === 'dark';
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
  ].join(';');
}

// KaTeX-before-marked pass for text/markdown output. The export page loads
// marked + katex from CDN; if katex is absent this is a safe no-op that returns
// the source unchanged for marked to handle.
function renderMathInMarkdown(src) {
  let s = src || '';
  if (typeof katex === 'undefined') return s;
  s = s.replace(/\$\$([\s\S]+?)\$\$/g, (m, tex) => {
    try {
      return katex.renderToString(tex.trim(), { displayMode: true, throwOnError: false });
    } catch (_e) {
      return m;
    }
  });
  s = s.replace(/(^|[^\\$])\$([^\$\n]+?)\$(?!\d)/g, (m, pre, tex) => {
    try {
      return pre + katex.renderToString(tex, { displayMode: false, throwOnError: false });
    } catch (_e) {
      return m;
    }
  });
  return s;
}

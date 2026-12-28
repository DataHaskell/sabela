// ── Static-export iframe: opaque-origin sandbox + in-document CSP ──
// In a shared/offline export we still run a script-drawn widget so its plot
// renders, but sandbox='allow-scripts' (NO allow-same-origin) gives the frame an
// opaque origin that cannot read this page (the embedded notebook JSON), cookies,
// or storage; the meta-CSP allows charting libs from trusted CDNs (cdnjs,
// jsdelivr) but keeps connect-src closed, so a plot can draw yet can't
// exfiltrate the page. 'unsafe-eval' is required because Vega compiles its
// dataflow expressions at runtime via the Function() constructor; it adds
// little risk here since 'unsafe-inline' already runs arbitrary script and the
// opaque origin + closed connect-src block any reads or exfiltration. Because
// the frame is cross-origin we cannot read its height, so it reports its own
// via postMessage.
const STATIC_CSP =
  "<meta http-equiv=\"Content-Security-Policy\" content=\"default-src 'none'; script-src 'unsafe-inline' 'unsafe-eval' blob: https://cdnjs.cloudflare.com https://cdn.jsdelivr.net https://esm.sh; style-src 'unsafe-inline'; img-src data:; base-uri 'none'; form-action 'none'; frame-src 'none'\">";
let __staticFrameSeq = 0;
function staticSrcdoc(content, kind, id) {
  const style = kind === 'widget' ? widgetIframeStyle() : iframeContentStyle();
  const reporter =
    '<scr' +
    "ipt>(function(){function r(){try{parent.postMessage({__sabelaH:document.documentElement.scrollHeight,__sabelaId:'" +
    id +
    "'},'*')}catch(e){}}window.__sabelaReportHeight=r;requestAnimationFrame(function(){r();setTimeout(r,60);setTimeout(r,200)});if(typeof ResizeObserver==='function'&&document.body){new ResizeObserver(r).observe(document.body);}})();</scr" +
    'ipt>';
  return STATIC_CSP + style + vegaPreamble(content) + content + reporter;
}
// A chart in a static export loads Vega from the page's own copy, written in
// by the exporter, rather than from the network.
function vegaPreamble(content) {
  if (!content.includes('class="sabela-viz"') || typeof window.__SABELA_VEGA__ !== 'string')
    return '';
  return '<scr' + 'ipt>' + window.__SABELA_VEGA__ + '</scr' + 'ipt>';
}
function mountStaticFrame(container, content, kind) {
  const id = 'sframe' + __staticFrameSeq++;
  const iframe = document.createElement('iframe');
  iframe.id = id;
  iframe.setAttribute('sandbox', 'allow-scripts');
  if (kind === 'widget' && isStatic) iframe.style.pointerEvents = 'none';
  iframe.style.height = (kind === 'widget' ? 60 : 80) + 'px';
  iframe.dataset.iframeKind = kind;
  iframe.dataset.lastContent = content;
  iframe.dataset.staticFrame = '1';
  iframe.srcdoc = staticSrcdoc(content, kind, id);
  container.appendChild(iframe);
}

function sanitizeSafeHtml(html) {
  const tpl = document.createElement('template');
  tpl.innerHTML = html || '';
  tpl.content
    .querySelectorAll('script,iframe,object,embed,meta,link,base,form')
    .forEach((n) => n.remove());
  tpl.content.querySelectorAll('*').forEach((el) => {
    for (const attr of [...el.attributes]) {
      const name = attr.name.toLowerCase();
      const val = (attr.value || '').trim().toLowerCase();
      if (name.startsWith('on')) {
        el.removeAttribute(attr.name);
      } else if (
        (name === 'href' || name === 'src' || name === 'xlink:href' || name === 'formaction') &&
        (val.startsWith('javascript:') || val.startsWith('vbscript:') || val.startsWith('data:text/html'))
      ) {
        el.removeAttribute(attr.name);
      }
    }
  });
  return tpl.innerHTML;
}

function isTrustedChildFrame(e) {
  if (!e.source) return false;
  if (e.origin !== 'null' && e.origin !== window.location.origin) return false;
  const frames = document.querySelectorAll('iframe');
  for (let i = 0; i < frames.length; i++) {
    if (frames[i].contentWindow === e.source) return true;
  }
  return false;
}

window.addEventListener('message', (e) => {
  if (!isTrustedChildFrame(e)) return;
  const d = e.data;
  if (d && typeof d.__sabelaH === 'number' && d.__sabelaId) {
    const el = document.getElementById(d.__sabelaId);
    if (el && el.dataset.staticFrame && el.contentWindow === e.source) {
      el.style.height = Math.max(32, d.__sabelaH) + 'px';
    }
  }
  if (d && d.type === 'sabelaResize' && typeof d.height === 'number') {
    document.querySelectorAll('iframe').forEach((f) => {
      if (f.contentWindow === e.source)
        f.style.height = Math.max(60, Math.ceil(d.height) + 8) + 'px';
    });
  }
});
const IFRAME_CONTROL_CSS =
  'input[type=text],input[type=number],select{background:var(--sabela-raised,#fff);color:var(--sabela-fg-bright,#4c5773);border:1px solid var(--sabela-input-border,#dde2e7);border-radius:6px;padding:5px 10px;font-family:inherit;font-size:14px;line-height:1.4;outline:none;transition:border-color .15s,box-shadow .15s}' +
  'input[type=text]:focus,input[type=number]:focus,select:focus{border-color:var(--sabela-accent,#509ee3);box-shadow:0 0 0 3px rgba(var(--sabela-accent-rgb,80,158,227),.16)}' +
  'select{cursor:pointer;padding-right:24px}' +
  'button{background:var(--sabela-raised,#fff);color:var(--sabela-fg-bright,#4c5773);border:1px solid var(--sabela-input-border,#dde2e7);border-radius:6px;padding:6px 14px;font-family:inherit;font-size:14px;font-weight:700;line-height:1.35;cursor:pointer;transition:background .15s,border-color .15s,color .15s}' +
  'button:hover:not(:disabled){border-color:var(--sabela-accent,#509ee3);color:var(--sabela-accent,#509ee3);background:var(--sabela-accent-dim,#eef6fc)}' +
  'input[type=checkbox]{width:16px;height:16px;accent-color:var(--sabela-accent,#509ee3);cursor:pointer;vertical-align:middle}' +
  'input[type=range]{-webkit-appearance:none;appearance:none;height:4px;border-radius:999px;background:var(--sabela-input-border,#dde2e7);accent-color:var(--sabela-accent,#509ee3);cursor:pointer;vertical-align:middle;min-width:140px}' +
  'input[type=range]::-webkit-slider-thumb{-webkit-appearance:none;width:16px;height:16px;border-radius:50%;background:var(--sabela-accent,#509ee3);border:2px solid var(--sabela-raised,#fff);box-shadow:0 1px 3px rgba(76,87,115,.3);cursor:pointer}' +
  'input[type=range]::-moz-range-thumb{width:16px;height:16px;border-radius:50%;background:var(--sabela-accent,#509ee3);border:2px solid var(--sabela-raised,#fff);box-shadow:0 1px 3px rgba(76,87,115,.3);cursor:pointer}' +
  'code{font-family:var(--sabela-font-mono);font-size:13px;background:var(--sabela-surface,#f4f7f9);color:var(--sabela-fg-bright,#4c5773);padding:1px 5px;border-radius:4px}';
function iframeContentStyle() {
  const isDark = currentTheme() === 'dark';
  const bg = isDark ? '#2e353b' : '#ffffff';
  const fg = isDark ? '#e8ecef' : '#4c5773';
  const fgHead = isDark ? '#e8ecef' : '#4c5773';
  const muted = isDark ? '#22282d' : '#f4f7f9';
  const border = isDark ? '#3b444c' : '#eeecec';
  const accent = isDark ? '#6cb0ec' : '#509ee3';
  const altRow = isDark ? 'rgba(108,176,236,0.06)' : 'rgba(80,158,227,0.05)';
  return `<style>:root{${gridPaletteVars(isDark, muted, bg, fg, border, accent)}}*{box-sizing:border-box}body{background:${bg};color:${fg};font-family:var(--sabela-font-sans);font-size:15px;margin:0;padding:14px 18px;line-height:1.55}img{max-width:100%}a{color:${accent}}table{border-collapse:collapse;width:100%;border:1px solid ${border};margin:14px 0;font-size:14px}th,td{padding:10px 14px;text-align:left;border-bottom:1px solid ${border}}tr:last-child td{border-bottom:none}th{background:${muted};color:${fgHead};font-weight:700}tr:nth-child(even) td{background:${altRow}}${IFRAME_CONTROL_CSS}</style>`;
}
// The palette the embedded grid runtime reads (--sabela-*), so a table in a
// slide carries the deck's theme rather than one derived from its background.
function gridPaletteVars(isDark, surface, raised, fg, border, accent) {
  return [
    `--sabela-surface:${surface}`,
    `--sabela-raised:${raised}`,
    `--sabela-fg:${fg}`,
    `--sabela-fg-bright:${isDark ? '#e8ecef' : '#4c5773'}`,
    `--sabela-dim:${isDark ? '#8b959e' : '#949aab'}`,
    `--sabela-border:${border}`,
    `--sabela-input-border:${isDark ? '#48525b' : '#dde2e7'}`,
    `--sabela-accent:${accent}`,
    `--sabela-accent-soft:${isDark ? '#93c6f2' : '#2d86d4'}`,
    `--sabela-accent-dim:${isDark ? '#2f4357' : '#eef6fc'}`,
    `--sabela-accent-rgb:${isDark ? '108,176,236' : '80,158,227'}`,
    `--sabela-danger:${isDark ? '#ef8c8c' : '#ed6e6e'}`,
    `--sabela-shadow:${isDark ? '0 1px 3px rgba(0,0,0,0.3)' : '0 1px 3px rgba(76,87,115,0.09)'}`,
    "--sabela-font-sans:'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif",
    "--sabela-font-mono:'Nordwand Mono','JetBrains Mono',ui-monospace,SFMono-Regular,monospace",
  ].join(';');
}

function widgetIframeStyle() {
  const isDark = currentTheme() === 'dark';
  const bg = isDark ? '#2e353b' : '#ffffff';
  const muted = isDark ? '#22282d' : '#f4f7f9';
  const fg = isDark ? '#e8ecef' : '#4c5773';
  const fgDim = isDark ? '#8b959e' : '#949aab';
  const border = isDark ? '#3b444c' : '#eeecec';
  const accent = isDark ? '#6cb0ec' : '#509ee3';
  return `<style>:root{${gridPaletteVars(isDark, muted, bg, fg, border, accent)}}*{box-sizing:border-box}body{background:transparent;color:${fg};font-family:var(--sabela-font-sans);font-size:14px;margin:0;padding:8px 14px;line-height:1.45}${IFRAME_CONTROL_CSS}label{font-weight:700;font-size:13px;color:${fgDim};display:inline-flex;align-items:center;gap:8px;vertical-align:middle}</style>`;
}
if (window.matchMedia) {
  window.matchMedia('(prefers-color-scheme: light)').addEventListener('change', (e) => {
    if (!window.__sabelaThemePinned) applyTheme(e.matches ? 'light' : 'dark', { persist: false });
  });
}
applyTheme(currentTheme(), { persist: false });

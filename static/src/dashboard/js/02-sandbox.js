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
function frameCspMeta() {
  const local =
    typeof isStatic !== 'undefined' && isStatic
      ? ''
      : ' http://localhost:* http://127.0.0.1:* http://[::1]:*';
  return (
    '<meta http-equiv="Content-Security-Policy" content="' +
    "default-src 'none'; " +
    "script-src 'unsafe-inline' 'unsafe-eval' blob:" + local + " https://cdnjs.cloudflare.com https://cdn.jsdelivr.net https://esm.sh; " +
    "style-src 'unsafe-inline'" + local + "; " +
    "img-src data:" + local + "; " +
    "base-uri 'none'; form-action 'none'; frame-src 'none'\">"
  );
}
let __staticFrameSeq = 0;
function staticSrcdoc(content, kind, id) {
  const style = kind === 'widget' ? widgetIframeStyle() : iframeContentStyle();
  const reporter =
    '<scr' +
    "ipt>(function(){var l=0;function r(){try{var h=Math.ceil(Math.max(document.documentElement.scrollHeight,document.body?document.body.scrollHeight:0));if(!h||h===l)return;l=h;parent.postMessage({__sabelaH:h,__sabelaId:'" +
    id +
    "'},'*')}catch(e){}}window.__sabelaReportHeight=r;requestAnimationFrame(function(){r();setTimeout(r,60)});if(window.ResizeObserver&&document.body)new ResizeObserver(r).observe(document.body)})();</scr" +
    'ipt>';
  return frameCspMeta() + style + vegaPreamble(content) + content + reporter;
}
// A chart in a static export loads Vega from the page's own copy, written in
// by the exporter, rather than from the network.
function vegaPreamble(content) {
  if (!content.includes('class="sabela-viz"') || typeof window.__SABELA_VEGA__ !== 'string')
    return '';
  return '<scr' + 'ipt>' + window.__SABELA_VEGA__ + '</scr' + 'ipt>';
}
function widgetSkeleton(html) {
  if (
    !html ||
    (!/sabela(?:Slider|Dropdown|Checkbox|TextInput|Button)\(/.test(html) &&
      !html.includes('class="sabela-anywidget"') &&
      !html.includes('sabelaUi({'))
  ) {
    return null;
  }
  if (/<canvas|<svg|class="sabela-viz"|class="sabela-grid"|class="sabela-scatter"/i.test(html)) {
    return null;
  }
  return html
    .replace(
      /(sabela(?:Slider|Dropdown|Checkbox|TextInput)\(\{[^}]*?),(?:value|checked):[^}]+(\}\);)/g,
      '$1$2'
    )
    .replace(
      /(<script type="application\/json" class="sabela-aw-(?:state|props)">)[\s\S]*?(<\/script>)/g,
      '$1$2'
    );
}
function extractDashAnyWidgetSync(html) {
  if (typeof html !== 'string' || !html.includes('class="sabela-anywidget"')) return [];
  const updates = [];
  const re =
    /data-aw-name="([^"]+)"[\s\S]*?<script type="application\/json" class="sabela-aw-state">([\s\S]*?)<\/script>\s*<script type="application\/json" class="sabela-aw-props">([\s\S]*?)<\/script>/g;
  let m;
  while ((m = re.exec(html)) !== null) {
    try {
      updates.push({ name: m[1], state: JSON.parse(m[2]), props: JSON.parse(m[3]) });
    } catch (_e) {}
  }
  return updates;
}
function mountStaticFrame(container, content, kind) {
  const frames = Array.from(container.querySelectorAll('iframe')).filter(
    (f) => f.dataset.staticFrame === '1'
  );
  const live = frames.find((f) => f.dataset.staging !== '1') || null;
  const nextGen = (container._frameGen || 0) + 1;
  container._frameGen = nextGen;
  for (const old of frames) {
    if (old.dataset.staging === '1') {
      if (old._swapTimer) clearTimeout(old._swapTimer);
      old.remove();
    }
  }
  if (!live) {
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
    return;
  }
  if (live.dataset.lastContent === content) return;
  const prevSkel = widgetSkeleton(live.dataset.lastContent);
  if (prevSkel !== null && prevSkel === widgetSkeleton(content)) {
    live.dataset.lastContent = content;
    const updates = extractDashAnyWidgetSync(content);
    if (updates.length && live.contentWindow) {
      try {
        live.contentWindow.postMessage({ type: 'sabelaModelSync', updates }, '*');
      } catch (_e) {}
    }
    return;
  }
  // Double-buffer HTML updates: render into a hidden staging iframe while the
  // live iframe stays painted at its current height, then swap atomically.
  const id = 'sframe' + __staticFrameSeq++;
  const staging = document.createElement('iframe');
  staging.id = id;
  staging.setAttribute('sandbox', 'allow-scripts');
  if (kind === 'widget' && isStatic) staging.style.pointerEvents = 'none';
  staging.dataset.iframeKind = kind;
  staging.dataset.lastContent = content;
  staging.dataset.staticFrame = '1';
  staging.dataset.staging = '1';
  const prevH = live.style.height || (live.offsetHeight ? live.offsetHeight + 'px' : '80px');
  if (!container.style.position) container.style.position = 'relative';
  Object.assign(staging.style, {
    height: prevH,
    position: 'absolute',
    top: '0',
    left: '0',
    width: '100%',
    visibility: 'hidden',
    pointerEvents: 'none',
  });
  let committed = false;
  const commit = () => {
    if (committed) return;
    committed = true;
    if (staging._swapTimer) {
      clearTimeout(staging._swapTimer);
      staging._swapTimer = null;
    }
    if (container._frameGen !== nextGen) {
      staging.remove();
      return;
    }
    delete staging.dataset.staging;
    delete staging._onReadyHeight;
    Object.assign(staging.style, {
      position: '',
      top: '',
      left: '',
      width: '',
      visibility: '',
      pointerEvents: kind === 'widget' && isStatic ? 'none' : '',
    });
    if (live.parentNode === container) live.remove();
  };
  staging._onReadyHeight = commit;
  staging.addEventListener('load', () => {
    if (staging._swapTimer) clearTimeout(staging._swapTimer);
    staging._swapTimer = setTimeout(commit, 90);
  });
  staging._swapTimer = setTimeout(commit, 1500);
  staging.srcdoc = staticSrcdoc(content, kind, id);
  container.appendChild(staging);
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
  if (!e.source) return;
  if (e.origin !== 'null' && e.origin !== window.location.origin) return;
  const d = e.data;
  if (d && typeof d.__sabelaH === 'number' && d.__sabelaId) {
    const el = document.getElementById(d.__sabelaId);
    if (el && el.dataset.staticFrame && el.contentWindow === e.source) {
      el.style.height = Math.max(32, d.__sabelaH) + 'px';
      if (typeof el._onReadyHeight === 'function') el._onReadyHeight();
    }
  }
  if (d && d.type === 'sabelaResize' && typeof d.height === 'number') {
    document.querySelectorAll('iframe').forEach((f) => {
      if (f.contentWindow === e.source) {
        f.style.height = Math.max(60, Math.ceil(d.height) + 8) + 'px';
        if (typeof f._onReadyHeight === 'function') f._onReadyHeight();
      }
    });
  }
});
// Initial sync (renders iframes with the active theme).
applyTheme(currentTheme(), { persist: false });

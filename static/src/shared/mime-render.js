// ── Shared MIME-aware output rendering ───────────────────────────
// Pure renderer shared by the editor (07-output.js) and the WASM-mode
// share runtime (sabela-wasm-run.js) so browser output matches the editor.
// Runtime globals it relies on are provided by whichever page hosts it:
//   iframeBaseStyle()        — editor: 19-theme.js; wasm-run: its own shim
//   renderMathInMarkdown()   — editor: 17-render-prose.js; wasm-run: shim
//   _activeTextInput         — editor only; wasm-run leaves it undefined
//   marked, katex            — loaded from CDN on every hosting page
function isWidgetHtml(html) {
  return (
    typeof html === 'string' &&
    (/sabela(?:Slider|Dropdown|Checkbox|TextInput|Button)\(\{/.test(html) ||
      html.includes('class="sabela-anywidget"') ||
      html.includes('sabelaUi({'))
  );
}

function mergeOutputs(outputs) {
  const merged = [];
  for (const item of outputs) {
    const last = merged[merged.length - 1];
    if (
      last &&
      last.oiMime === item.oiMime &&
      item.oiMime === 'text/html' &&
      isWidgetHtml(last.oiOutput) === isWidgetHtml(item.oiOutput)
    ) {
      merged[merged.length - 1] = {
        oiMime: item.oiMime,
        oiOutput: last.oiOutput + '\n' + item.oiOutput,
      };
    } else {
      merged.push({ ...item });
    }
  }
  return merged;
}

// Tight CSP inside rendered cell output iframes: allows chart/widget rendering
// while blocking direct fetch/EventSource/form exfiltration and <base>/plugin abuse.
const OUTPUT_IFRAME_CSP =
  '<meta http-equiv="Content-Security-Policy" content="' +
  "default-src 'self' data: blob:; " +
  "script-src 'self' 'unsafe-inline' 'unsafe-eval' blob: https://cdnjs.cloudflare.com https://cdn.jsdelivr.net https://esm.sh; " +
  "style-src 'self' 'unsafe-inline' https://cdn.jsdelivr.net https://fonts.googleapis.com; " +
  "font-src 'self' data: https://cdn.jsdelivr.net https://fonts.gstatic.com; " +
  "img-src 'self' data: blob: https:; " +
  "connect-src 'none'; form-action 'none'; base-uri 'none'; object-src 'none'" +
  '">';

const OUTPUT_MODEL_VIEWER_CSP =
  '<meta http-equiv="Content-Security-Policy" content="' +
  "default-src 'self' data: blob:; " +
  "script-src 'self' 'unsafe-inline' 'unsafe-eval' blob: https://cdnjs.cloudflare.com https://cdn.jsdelivr.net https://esm.sh https://ajax.googleapis.com; " +
  "style-src 'self' 'unsafe-inline' https://cdn.jsdelivr.net https://fonts.googleapis.com; " +
  "font-src 'self' data: https://cdn.jsdelivr.net https://fonts.gstatic.com; " +
  "img-src 'self' data: blob: https:; " +
  "connect-src data: blob: https://raw.githubusercontent.com https://ajax.googleapis.com; " +
  "form-action 'none'; base-uri 'none'; object-src 'none'" +
  '">';

const OUTPUT_HEIGHT_REPORTER =
  '<scr' +
  'ipt>(function(){var l=0;function r(){try{var b=document.body;var h=b?Math.ceil(Math.max(b.scrollHeight,b.offsetHeight)):0;if(!h||h===l)return;l=h;parent.postMessage({type:"sabelaResize",height:h},"*")}catch(e){}}window.__sabelaReportHeight=r;if(document.readyState==="loading")document.addEventListener("DOMContentLoaded",r);else r();window.addEventListener("load",r);setTimeout(r,60);if(window.ResizeObserver&&document.body)new ResizeObserver(r).observe(document.body)})();</scr' +
  'ipt>';

function buildOutputSrcdoc(content) {
  const csp =
    typeof content === 'string' && content.includes('<model-viewer')
      ? OUTPUT_MODEL_VIEWER_CSP
      : OUTPUT_IFRAME_CSP;
  return '<meta charset="utf-8">' + csp + iframeBaseStyle() + content + OUTPUT_HEIGHT_REPORTER;
}

// The editor loads output through /sandbox-frame (19b-sandbox-frame.js); hosts
// without that route (WASM playground, shared notebooks) use a plain srcdoc.
function loadOutputFrame(iframe, content, onDone) {
  const doc = buildOutputSrcdoc(content);
  if (!window.__SABELA_WASM_BACKEND__ && typeof loadSandboxFrame === 'function') {
    return loadSandboxFrame(iframe, doc, onDone);
  }
  if (onDone) iframe.addEventListener('load', onDone, { once: true });
  iframe.srcdoc = doc;
}

const SANITIZE_DROP_TAGS = new Set([
  'script',
  'iframe',
  'object',
  'embed',
  'applet',
  'base',
  'meta',
  'link',
  'form',
  'input',
  'button',
  'textarea',
  'select',
  'foreignobject',
]);
const SANITIZE_URL_ATTRS = new Set(['href', 'src', 'xlink:href', 'action', 'poster', 'background']);
const SANITIZE_DANGEROUS_CSS = /@import|url\s*\(|expression\s*\(|javascript:|vbscript:|behavior\s*:/i;

function isUnsafeUrl(val) {
  const norm = String(val || '')
    .replace(/[\u0000-\u0020]+/g, '')
    .toLowerCase();
  if (norm.startsWith('javascript:') || norm.startsWith('vbscript:')) return true;
  if (norm.startsWith('data:')) {
    return !/^data:image\/(?:png|jpe?g|gif|webp);base64,/i.test(norm);
  }
  return false;
}

function sanitizeDomTree(root) {
  const toRemove = [];
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_ELEMENT);
  let node = walker.nextNode();
  while (node) {
    const tag = node.tagName.toLowerCase();
    if (SANITIZE_DROP_TAGS.has(tag)) {
      toRemove.push(node);
    } else if (tag === 'style' && SANITIZE_DANGEROUS_CSS.test(node.textContent || '')) {
      toRemove.push(node);
    } else {
      for (const attr of Array.from(node.attributes)) {
        const name = attr.name.toLowerCase();
        if (name.startsWith('on') || name === 'srcdoc' || name === 'formaction') {
          node.removeAttribute(attr.name);
        } else if (SANITIZE_URL_ATTRS.has(name) && isUnsafeUrl(attr.value)) {
          node.removeAttribute(attr.name);
        } else if (name === 'style' && SANITIZE_DANGEROUS_CSS.test(attr.value)) {
          node.removeAttribute(attr.name);
        }
      }
    }
    node = walker.nextNode();
  }
  for (const el of toRemove) el.remove();
}

function sanitizeHtml(html) {
  const tpl = document.createElement('template');
  tpl.innerHTML = String(html == null ? '' : html);
  sanitizeDomTree(tpl.content);
  const box = document.createElement('div');
  box.appendChild(tpl.content);
  return box.innerHTML;
}

function widgetSkeleton(html) {
  if (!isWidgetHtml(html)) return null;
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

function extractAnyWidgetSync(html) {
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

function registerFrame(iframe, cellId) {
  if (typeof registerOutputFrame !== 'function') return;
  registerOutputFrame(iframe, cellId);
}

function renderHtmlOutput(container, content) {
  container.className = 'cell-output mime-html';
  const frames = Array.from(container.querySelectorAll('iframe'));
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
    const iframe = document.createElement('iframe');
    iframe.setAttribute('sandbox', 'allow-scripts');
    iframe.style.height = '80px';
    iframe.dataset.lastContent = content;
    container.appendChild(iframe);
    registerFrame(iframe, container.dataset.cellId);
    loadOutputFrame(iframe, content, () => registerFrame(iframe, container.dataset.cellId));
    return;
  }
  // A widget-only iframe whose only change is its current value keeps its live
  // DOM so dragging a slider never loses pointer capture or flashes blank.
  const prevSkel = widgetSkeleton(live.dataset.lastContent);
  if (prevSkel !== null && prevSkel === widgetSkeleton(content)) {
    live.dataset.lastContent = content;
    const updates = extractAnyWidgetSync(content);
    if (updates.length && live.contentWindow) {
      try {
        live.contentWindow.postMessage({ type: 'sabelaModelSync', updates }, '*');
      } catch (_e) {}
    }
    return;
  }
  // Double-buffer HTML updates: render into a hidden staging iframe while the
  // live iframe stays painted at its current height, then swap atomically on load.
  const staging = document.createElement('iframe');
  staging.setAttribute('sandbox', 'allow-scripts');
  staging.dataset.staging = '1';
  staging.dataset.lastContent = content;
  const prevH = live.style.height || (live.offsetHeight ? live.offsetHeight + 'px' : '80px');
  Object.assign(staging.style, {
    height: prevH, position: 'absolute', top: '0', left: '0',
    width: '100%', visibility: 'hidden', pointerEvents: 'none',
  });
  container.appendChild(staging);
  registerFrame(staging, container.dataset.cellId);
  let committed = false;
  const commit = () => {
    if (committed) return;
    committed = true;
    if (staging._swapTimer) { clearTimeout(staging._swapTimer); staging._swapTimer = null; }
    if (container._frameGen !== nextGen) { staging.remove(); return; }
    delete staging.dataset.staging;
    Object.assign(staging.style, {
      position: '', top: '', left: '', width: '', visibility: '', pointerEvents: '',
    });
    if (live.parentNode === container) live.remove();
    registerFrame(staging, container.dataset.cellId);
  };
  staging._swapTimer = setTimeout(commit, 1500);
  loadOutputFrame(staging, content, () => {
    registerFrame(staging, container.dataset.cellId);
    commit();
  });
}

function swapOutputImage(container, className, nextSrc, alt) {
  const existing = container.className === className && container.querySelector('img');
  const gen = (container._imgGen || 0) + 1;
  container._imgGen = gen;
  if (!existing) {
    container.innerHTML = '';
    container.className = className;
    const img = document.createElement('img');
    if (alt) img.alt = alt;
    img.src = nextSrc;
    container.appendChild(img);
    return;
  }
  if (existing.src === nextSrc) return;
  if (typeof Image === 'undefined') {
    existing.src = nextSrc;
    return;
  }
  const preloader = new Image();
  let applied = false;
  const apply = () => {
    if (applied || container._imgGen !== gen) return;
    applied = true;
    existing.src = nextSrc;
  };
  preloader.onload = apply;
  preloader.onerror = apply;
  preloader.src = nextSrc;
  if (typeof preloader.decode === 'function') {
    preloader.decode().then(apply, apply);
  }
}

function renderMimeOutput(container, content, mime) {
  if (mime === 'text/html') {
    renderHtmlOutput(container, content);
  } else if (mime === 'text/markdown') {
    container.innerHTML = '';
    container.className = 'cell-output mime-markdown';
    // Render KaTeX before marked so $$...$$/$...$ survive marked's
    // underscore/star handling; code spans are protected so dollar signs
    // inside them are never treated as math delimiters.
    const md = renderMathInMarkdown(content);
    container.innerHTML = sanitizeHtml(marked.parse(md));
    container.querySelectorAll('table').forEach((t) => {
      const w = document.createElement('div');
      w.className = 'table-wrapper';
      t.parentNode.insertBefore(w, t);
      w.appendChild(t);
    });
  } else if (mime === 'image/svg+xml') {
    swapOutputImage(
      container,
      'cell-output mime-svg',
      'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(content),
      'SVG output'
    );
  } else if (mime.startsWith('image/') && mime.includes('base64')) {
    const mimeClean = mime.replace(';base64', '').trim();
    if (/^image\/[a-z0-9.+-]+$/i.test(mimeClean)) {
      swapOutputImage(
        container,
        'cell-output mime-image',
        `data:${mimeClean};base64,${content.trim()}`,
        ''
      );
    } else {
      container.innerHTML = '';
      container.className = 'cell-output mime-image';
    }
  } else if (mime === 'application/json') {
    container.innerHTML = '';
    container.className = 'cell-output mime-json';
    try {
      container.textContent = JSON.stringify(JSON.parse(content), null, 2);
    } catch {
      container.textContent = content;
    }
  } else if (mime === 'text/latex') {
    container.innerHTML = '';
    container.className = 'cell-output mime-latex';
    try {
      katex.render(content, container, { displayMode: true, throwOnError: false });
    } catch (e) {
      container.textContent = content;
    }
  } else {
    container.innerHTML = '';
    container.className = 'cell-output';
    container.textContent = content;
  }
}

// ── MhsEngine: ONE persistent interactive MicroHs (mhsi) session ─────────
//
// Runs MicroHs in a dedicated Web Worker by default so WASM boot + Prelude
// warmup (~2s) never blocks the main UI thread. Automatically falls back to a
// hidden iframe when `Worker` is blocked (e.g. opaque-origin sandboxed frames).
//
// If `/_hub/assets/sabela-prelude.pkg` is present (built with native
// `mhs -Psabela-prelude-0.1.0`), mhsi preloads it via `-p` in milliseconds;
// otherwise it writes the embedded `.hs` preludes into Module.FS and compiles
// them lazily (only Sabela.Display on boot; Picture/Widgets on demand).
//
//     MhsEngine.load()                  -> Promise<void>
//     MhsEngine.available               -> boolean
//     MhsEngine.feed(lines)             -> Promise<{ out, err }>
//     MhsEngine.loadModule(name, src)   -> Promise<{ out, err }>
//     MhsEngine.mountFiles(files)       -> void
//     MhsEngine.writeFile(path, text)   -> void
//     MhsEngine.reset()                 -> Promise<{ out, err }>

const MHS_BOOT_TIMEOUT_MS = 60000;
const MHS_FEED_TIMEOUT_MS = 60000;

const MhsEngine = (function () {
  let transport = null; // { post(msg), close() }
  let bootPromise = null;
  let ready = false;
  let feedId = 0;
  let chain = Promise.resolve();
  const loadedModules = new Set();

  let soBuf = '';
  let seBuf = '';
  let memBytes = 0;
  let peakMemBytes = 0;
  let readyWaiter = null;
  const soWaiters = [];

  function notifySo() {
    for (let i = soWaiters.length - 1; i >= 0; i--) {
      if (soWaiters[i].pred()) { const w = soWaiters.splice(i, 1)[0]; clearTimeout(w.to); w.resolve(); }
    }
  }

  function handleMsg(d) {
    if (!d || typeof d !== 'object' || typeof d.sws !== 'string') return;
    if (typeof d.mem === 'number' && d.mem > 0) {
      memBytes = d.mem;
      if (d.mem > peakMemBytes) peakMemBytes = d.mem;
    }
    if (d.sws === 'out') {
      soBuf = d.v;
      notifySo();
    } else if (d.sws === 'err') {
      seBuf = d.v;
    } else if (d.sws === 'ready') {
      if (typeof d.so === 'string') soBuf = d.so;
      if (readyWaiter) { const fn = readyWaiter; readyWaiter = null; fn(); }
      notifySo();
    }
  }

  function absUrl(u) {
    try {
      return new URL(u, window.location.href).href;
    } catch (_e) {
      return u;
    }
  }

  // Shared boot body executed inside either a Web Worker (`self`) or fallback
  // iframe (`window`). Supports split `.wasm` via `locateFile` and optional
  // precompiled `sabela-prelude.pkg`.
  function runtimeBody(isWorker) {
    const embedUrl = absUrl(MHS_EMBED.url);
    const pkgUrl = MHS_EMBED.preludePkgUrl ? absUrl(MHS_EMBED.preludePkgUrl) : '';
    const post = isWorker
      ? 'function post(m){self.postMessage(m);}'
      : 'function post(m){parent.postMessage(m,"*");}';
    const listen = isWorker
      ? 'self.onmessage=function(e){onCmd(e.data);};'
      : 'window.addEventListener("message",function(e){if(e.source===window.parent)onCmd(e.data);});';
    const bootScript = isWorker
      ? 'try{importScripts(EMBED_URL);}catch(ex){se+="failed to load MicroHs embed: "+ex+"\\n";flush("err",se);}'
      : 'var s=document.createElement("script");s.src=EMBED_URL;s.onerror=function(){se+="failed to load MicroHs embed\\n";flush("err",se);};document.body.appendChild(s);';
    const isW = isWorker;
    const rootObj = isW ? 'self' : 'window';
    return [
      '(function(){',
      '  var EMBED_URL=' + JSON.stringify(embedUrl) + ';',
      '  var PKG_URL=' + JSON.stringify(pkgUrl) + ';',
      '  var HOME=' + JSON.stringify(MHS_EMBED.home) + ';',
      '  var DISPLAY_HS=' + JSON.stringify(SABELA_DISPLAY_HS) + ';',
      '  var PICTURE_HS=' + JSON.stringify(SABELA_PICTURE_HS) + ';',
      '  var WIDGETS_HS=' + JSON.stringify(SABELA_WIDGETS_HS) + ';',
      '  var NOTEBOOK_HS=' + JSON.stringify(typeof SABELA_NOTEBOOK_HS === 'string' ? SABELA_NOTEBOOK_HS : '') + ';',
      '  var SCATTER_HS=' + JSON.stringify(typeof SABELA_SCATTER_HS === 'string' ? SABELA_SCATTER_HS : '') + ';',
      '  ' + post,
      '  var so="",se="",soB=[],seB=[],soP=false,seP=false;',
      '  var tdO=typeof TextDecoder==="function"?new TextDecoder("utf-8"):null;',
      '  var tdE=typeof TextDecoder==="function"?new TextDecoder("utf-8"):null;',
      '  function dec(td,b){return td?td.decode(new Uint8Array(b),{stream:true}):b.map(function(x){return String.fromCharCode(x&255);}).join("");}',
      '  function memNow(){var M=' + rootObj + '.Module;return M&&M.HEAPU8?M.HEAPU8.byteLength:0;}',
      '  function flush(k,v){post({sws:k,v:v,mem:memNow()});}',
      '  function so_(c){if(c!==null){soB.push(c&255);' +
        'if(!soP){soP=true;setTimeout(function(){soP=false;so+=dec(tdO,soB);soB=[];flush("out",so);},0);}}}',
      '  function se_(c){if(c!==null){seB.push(c&255);' +
        'if(!seP){seP=true;setTimeout(function(){seP=false;se+=dec(tdE,seB);seB=[];flush("err",se);},0);}}}',
      '  function onCmd(d){',
      '    if(!d||typeof d!=="object")return;',
      '    var M=' + rootObj + '.Module;',
      '    if(d.sws==="writeFile"&&typeof d.path==="string"&&typeof d.content==="string"){',
      '      if(M&&M.FS){var idx=d.path.lastIndexOf("/");if(idx>0)M.FS.mkdirTree(d.path.slice(0,idx));M.FS.writeFile(d.path,d.content);}',
      '      return;',
      '    }',
      '    if(d.sws!=="input"||typeof d.s!=="string")return;',
      '    if(!(M&&M._set_input_char))return;',
      '    for(var i=0;i<d.s.length;i++)M._set_input_char(d.s.charCodeAt(i));',
      '    M._set_input_char(10);',
      '  }',
      '  ' + listen,
      '  function start(pkgBytes){',
      '    var pkgRoot="/home/mhs-0.18.4.0";',
      '    ' + rootObj + '.Module={arguments:[],locateFile:function(p){try{return new URL(p,EMBED_URL).href;}catch(_){return p;}},preRun:[function(){',
      '      var M=' + rootObj + '.Module;',
      '      M.FS.init(function(){return null;},so_,se_);',
      '      M.FS.chdir(HOME);',
      '      if(pkgBytes){',
      '        M.FS.mkdirTree(pkgRoot+"/packages");M.FS.mkdirTree(pkgRoot+"/Sabela");',
      '        M.FS.writeFile(pkgRoot+"/packages/sabela-prelude-0.1.0.pkg",pkgBytes);',
      '        ["Display","Picture","Widgets","Notebook","Scatter"].forEach(function(m){',
      '          M.FS.writeFile(pkgRoot+"/Sabela/"+m+".txt","sabela-prelude-0.1.0.pkg");});',
      '      }else{M.FS.mkdirTree(HOME+"/Sabela");M.FS.writeFile(HOME+"/Sabela/Display.hs",DISPLAY_HS);' +
        'M.FS.writeFile(HOME+"/Sabela/Picture.hs",PICTURE_HS);M.FS.writeFile(HOME+"/Sabela/Widgets.hs",WIDGETS_HS);' +
        'if(NOTEBOOK_HS)M.FS.writeFile(HOME+"/Sabela/Notebook.hs",NOTEBOOK_HS);' +
        'if(SCATTER_HS)M.FS.writeFile(HOME+"/Sabela/Scatter.hs",SCATTER_HS);}',
      '    }],print:function(){},printErr:function(){}};',
      '    var rdy=setInterval(function(){',
      '      var M=' + rootObj + '.Module;',
      '      if(M&&typeof M._set_input_char==="function"&&so.indexOf("> ")>=0){',
      '        clearInterval(rdy);post({sws:"ready",so:so,mem:memNow()});}',
      '    },15);',
      '    ' + bootScript,
      '  }',
      '  if(PKG_URL&&typeof fetch==="function"){',
      '    fetch(PKG_URL,{credentials:"same-origin"}).then(function(r){return r.ok?r.arrayBuffer():null;},function(){return null;})',
      '      .then(function(buf){start(buf?new Uint8Array(buf):null);});',
      '  }else{start(null);}',
      '})();',
    ].join('\n');
  }

  function startWorker(onError) {
    if (typeof Worker !== 'function' || typeof Blob !== 'function') return null;
    try {
      const url = URL.createObjectURL(new Blob([runtimeBody(true)], { type: 'text/javascript' }));
      const w = new Worker(url);
      w.onmessage = (e) => handleMsg(e.data);
      w.onerror = () => { URL.revokeObjectURL(url); w.terminate(); onError(); };
      return {
        post: (m) => w.postMessage(m),
        close: () => { URL.revokeObjectURL(url); w.terminate(); },
      };
    } catch (_e) {
      return null;
    }
  }

  function startIframe() {
    const f = document.createElement('iframe');
    f.style.cssText = 'position:fixed;right:0;bottom:0;width:200px;height:120px;opacity:0.01;border:0;pointer-events:none;z-index:2147483647';
    document.body.appendChild(f);
    const onMsg = (e) => { if (e.source === f.contentWindow) handleMsg(e.data); };
    window.addEventListener('message', onMsg);
    f.srcdoc = '<!DOCTYPE html><html><head><meta charset="utf-8"></head><body><script>' + runtimeBody(false) + '<' + '/script></body></html>';
    return {
      post: (m) => f.contentWindow && f.contentWindow.postMessage(m, '*'),
      close: () => { window.removeEventListener('message', onMsg); f.remove(); },
    };
  }

  function load() {
    if (bootPromise) return bootPromise;
    bootPromise = new Promise((resolve, reject) => {
      soBuf = '';
      seBuf = '';
      const to = setTimeout(() => { readyWaiter = null; reject(new Error('MicroHs session boot timed out')); }, MHS_BOOT_TIMEOUT_MS);
      readyWaiter = () => {
        clearTimeout(to);
        loadWasmBundledAssets(mountFiles, mountPkgModules)
          .then(() => feedRaw(['import Sabela.Display', 'pure () :: IO ()']))
          .then(() => { ready = true; resolve(); }, reject);
      };
      transport = startWorker(() => { if (!ready) transport = startIframe(); }) || startIframe();
    });
    return bootPromise;
  }

  function sendLine(s) {
    if (transport) transport.post({ sws: 'input', s: s });
  }

  function writeFile(path, content) {
    if (transport) transport.post({ sws: 'writeFile', path: path, content: content });
  }

  function waitFor(pred, ms) {
    if (pred()) return Promise.resolve();
    return new Promise((resolve, reject) => {
      const entry = { pred, resolve, to: null };
      entry.to = setTimeout(() => {
        const idx = soWaiters.indexOf(entry);
        if (idx >= 0) soWaiters.splice(idx, 1);
        reject(new Error('MicroHs feed timed out'));
      }, ms);
      soWaiters.push(entry);
    });
  }

  function parseRegion(region) {
    const out = [];
    const err = [];
    for (const line of region.split('\n')) {
      if (line.startsWith('> ') || line.startsWith('mhs> ') || line.length === 0) continue;
      if (/^putStrLn "@@SW[SE]\d+@@"/.test(line)) continue;
      if (/^loaded .+ \(.+\.hs\)$/.test(line)) continue;
      if (/^Loading (?:embedded )?package /.test(line)) continue;
      if (/\*\*\* Exception|(^|\s)error:|no location:|\.hs:\d+:\d+:/.test(line)) err.push(line);
      else out.push(line);
    }
    return { out: out.join('\n'), err: err.join('\n') };
  }

  function isSentinelDone(E, mark) {
    if (soBuf.indexOf(E + '\n', mark) >= 0) return true;
    const echo = 'putStrLn "' + E + '"';
    const echoIdx = soBuf.indexOf(echo, mark);
    if (echoIdx < 0) return false;
    return /\n(?:mhs)?> $/.test(soBuf.slice(echoIdx + echo.length));
  }

  function sliceRegion(buf, S, E, mark) {
    const sStart = buf.indexOf(S + '\n', mark);
    const from = sStart >= 0 ? sStart + (S + '\n').length : mark;
    let end = buf.indexOf(E + '\n', from);
    if (end < 0) {
      const echoIdx = buf.indexOf('putStrLn "' + E + '"', from);
      end = echoIdx >= 0 ? echoIdx : buf.length;
    }
    return buf.slice(from, end);
  }

  async function feedRaw(lines) {
    const id = ++feedId;
    const S = '@@SWS' + id + '@@';
    const E = '@@SWE' + id + '@@';
    const mark = soBuf.length;
    sendLine('putStrLn "' + S + '"');
    for (const l of lines) if (l.trim().length) sendLine(l);
    sendLine('putStrLn "' + E + '"');
    await waitFor(() => isSentinelDone(E, mark), MHS_FEED_TIMEOUT_MS);
    return parseRegion(sliceRegion(soBuf, S, E, mark));
  }

  // Fast path: evaluate a single IO () expression in 2 lines (putStrLn S >> expr,
  // then putStrLn E on its own line so compile/runtime errors never hang).
  async function feedIORaw(expr) {
    const id = ++feedId;
    const S = '@@SWS' + id + '@@';
    const E = '@@SWE' + id + '@@';
    const mark = soBuf.length;
    sendLine('putStrLn "' + S + '" >> (' + expr + ')');
    sendLine('putStrLn "' + E + '"');
    await waitFor(() => isSentinelDone(E, mark), MHS_FEED_TIMEOUT_MS);
    return parseRegion(sliceRegion(soBuf, S, E, mark));
  }

  function feedIO(expr) {
    const run = async () => { await load(); return feedIORaw(expr); };
    chain = chain.then(run, run);
    return chain;
  }

  function feed(lines) {
    const run = async () => { await load(); return feedRaw(lines); };
    chain = chain.then(run, run);
    return chain;
  }

  async function loadModule(name, source) {
    await load();
    writeFile(MHS_EMBED.home + '/' + name.replace(/\./g, '/') + '.hs', source);
    const res = await feed([loadedModules.has(name) ? ':reload' : 'import ' + name]);
    if (!res.err) loadedModules.add(name);
    return res;
  }

  function mountFiles(files) {
    if (!files || typeof files !== 'object') return;
    for (const [rel, content] of Object.entries(files)) {
      if (typeof content === 'string') writeFile(MHS_EMBED.home + '/' + rel.replace(/^\/+/, ''), content);
    }
  }

  function mountPkgModules(mods, pkgFile) {
    if (!Array.isArray(mods)) return;
    const pkg = typeof pkgFile === 'string' && pkgFile ? pkgFile : 'sabela-prelude-0.1.0.pkg';
    for (const mod of mods) {
      if (typeof mod === 'string' && mod) {
        writeFile('/home/mhs-0.18.4.0/' + mod.replace(/^\/+/, '').replace(/\.txt$/, '') + '.txt', pkg);
      }
    }
  }

  async function reset() {
    while (soWaiters.length) {
      const w = soWaiters.pop();
      clearTimeout(w.to);
      w.resolve();
    }
    if (transport) {
      transport.close();
      transport = null;
    }
    bootPromise = null;
    ready = false;
    readyWaiter = null;
    chain = Promise.resolve();
    loadedModules.clear();
    soBuf = '';
    seBuf = '';
    await load();
    return { out: '', err: '' };
  }

  function getMemoryStats() {
    if (!memBytes) return null;
    return { msLiveBytes: memBytes, msMaxLiveBytes: peakMemBytes || memBytes, msMemInUseBytes: memBytes, msGcs: feedId };
  }

  return {
    load, feed, feedIO, reset, writeFile, loadModule, mountFiles, getMemoryStats,
    get available() { return ready; },
  };
})();

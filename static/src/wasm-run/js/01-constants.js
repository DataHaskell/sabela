// sabela-wasm-run.js — in-browser MicroHs runtime for WASM-mode shares.
//
// Runs on a published share's static export page. The page has, right after
// <body>: an inert source island
//   <script type="application/notebook+markdown" id="sabela-nb-source"
//           data-slug="…">…HTML-escaped markdown…</script>
// a defer-loaded reference to this file, and window.SABELA_WASM_SLUG.
//
// This file is a plain (non-module) script: all partials share one global
// scope, exactly like the editor bundles. It REUSES the shared MIME renderer
// (renderMimeOutput / mergeOutputs, concatenated ahead of these partials).
//
// ── MicroHs embed: the ONE place the real artifact is named ──────────────
// The ~2.6MB emscripten/web build of MicroHs (0.16.5.0, augustss's web-mhs) is
// a single self-contained file — wasm + base library are INLINED, no .wasm/.data
// companions. It is a vendored binary (gitignored), dropped at static/mhs-embed.js
// and served by the hub at /_hub/assets/mhs-embed.js.
//
// GLOBAL-MODULE CONTRACT (not a MODULARIZE factory): the embed begins with
//   var Module = typeof Module != "undefined" ? Module : {};
// so it ADOPTS a `Module` you set up BEFORE its <script> loads. We run it as ONE
// persistent interactive `mhsi` REPL (Module.arguments=[]): base loads once, then
// each input evaluates in ~90ms (vs ~2s re-instantiating `mhs -r` per run). See
// 03-mhs-engine.js for the session + the non-obvious requirement that its iframe
// stay RENDERED (real area, not display:none) or Chrome throttles it and the
// REPL stalls.
const MHS_EMBED = {
  // URL the runtime lazy-injects to boot the session.
  url: '/_hub/assets/mhs-embed.js',
  // Optional precompiled MicroHs .pkg containing Sabela.Display/Picture/Widgets
  // (built with native `mhs -Psabela-prelude-0.1.0`). When absent, the runtime
  // compiles from the embedded .hs sources lazily.
  preludePkgUrl: '/_hub/assets/sabela-prelude.pkg',
  // Optional JSON bundle of extra MicroHs .hs packages (e.g. dataframe-mhs,
  // granite, containers) and datasets mounted into Module.FS at boot.
  packagesUrl: '/_hub/assets/mhs-packages.json',
  // CWD the base library is found relative to; preRun must chdir here.
  home: '/home/web_user',
};

// Packages currently available inside the MicroHs WASM session. Starts with the
// embedded packages and grows when mhs-packages.json or #sabela-wasm-files loads.
const WASM_BUNDLED_PACKAGES = new Set(['base', 'canvhs']);

// Signatures that mean "MicroHs cannot run this — needs full Sabela". Matched
// against REPL stderr. Kept conservative: a bare "undefined value" is a normal
// transient in a stateful REPL (a name not yet fed), NOT a reason to fork.
const UNSUPPORTED_STDERR = [
  /module .* not found/i,
  /cannot find module/i,
  /could not (find|load) module/i,
  /TemplateHaskell/i,
];
const UNSUPPORTED_IMPORTS = [
  { re: /^\s*import\s+(qualified\s+)?Data\.Map\b/m, pkg: 'containers' },
  { re: /^\s*import\s+(qualified\s+)?Data\.Set\b/m, pkg: 'containers' },
  { re: /^\s*import\s+(qualified\s+)?System\.Random\b/m, pkg: 'random' },
  { re: /^\s*import\s+(qualified\s+)?Control\.Monad\.State\b/m, pkg: 'mtl' },
  { re: /^\s*import\s+(qualified\s+)?Data\.Vector\b/m, pkg: 'vector' },
];
// A `-- cabal:` metadata header; allowed if every listed build-depends package
// is present in WASM_BUNDLED_PACKAGES.
const CABAL_META = /^\s*--\s*cabal:/m;

// Load optional mhs-packages.json + inline #sabela-wasm-files into Module.FS.
async function loadWasmBundledAssets(mountFiles, mountPkgModules) {
  const apply = (pkg) => {
    if (!pkg || typeof pkg !== 'object') return;
    if (Array.isArray(pkg.packages)) {
      for (const p of pkg.packages) WASM_BUNDLED_PACKAGES.add(String(p).toLowerCase());
    }
    if (Array.isArray(pkg.precompiledModules) && typeof mountPkgModules === 'function') {
      mountPkgModules(pkg.precompiledModules, pkg.precompiledPkg || 'sabela-prelude-0.1.0.pkg');
    }
    if (pkg.files) mountFiles(pkg.files);
    if (pkg.datasets) mountFiles(pkg.datasets);
  };
  if (typeof fetch === 'function' && MHS_EMBED.packagesUrl) {
    try {
      const resp = await fetch(MHS_EMBED.packagesUrl, { credentials: 'same-origin' });
      if (resp.ok) apply(await resp.json());
    } catch (_e) {
      // Optional asset — ignore when absent.
    }
  }
  const inline = typeof document !== 'undefined' && document.getElementById('sabela-wasm-files');
  if (inline && inline.textContent) {
    try {
      apply(JSON.parse(inline.textContent));
    } catch (_e) {
      // Ignore malformed inline island.
    }
  }
}

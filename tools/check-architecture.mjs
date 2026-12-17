#!/usr/bin/env node
// Architectural boundary steward: verifies Sabela's one-way layer DAG across
// src/{core,runtime,ai,web} and enforces purity inside src/core/.
// Runs offline in < 50ms with zero npm dependencies.
//
// Usage: node tools/check-architecture.mjs

import { readdirSync, readFileSync, statSync } from 'node:fs';
import { join, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const ROOT = resolve(fileURLToPath(new URL('..', import.meta.url)));
const LAYERS = ['core', 'runtime', 'ai', 'web'];
const LAYER_RANK = Object.fromEntries(LAYERS.map((name, i) => [name, i]));

const FORBIDDEN_IN_CORE = [
  /^Control\.Concurrent\b/,
  /^Data\.IORef\b/,
  /^Network\.HTTP\b/,
  /^Network\.Wai\b/,
  /^Servant\b/,
  /^System\.Directory\b/,
  /^System\.Environment\b/,
  /^System\.Process\b/,
];

function walkHs(dir) {
  const out = [];
  for (const entry of readdirSync(dir)) {
    const full = join(dir, entry);
    if (statSync(full).isDirectory()) out.push(...walkHs(full));
    else if (entry.endsWith('.hs')) out.push(full);
  }
  return out;
}

const moduleToLayer = new Map();
const filesByLayer = new Map();

for (const layer of LAYERS) {
  const dir = join(ROOT, 'src', layer);
  const files = walkHs(dir);
  filesByLayer.set(layer, files);
  for (const file of files) {
    const mod = relative(dir, file).replace(/\.hs$/, '').replaceAll('/', '.').replaceAll('\\', '.');
    moduleToLayer.set(mod, layer);
  }
}

const IMPORT_RE = /^import\s+(?:qualified\s+)?([A-Z][A-Za-z0-9_.]*)/gm;
const violations = [];

for (const layer of LAYERS) {
  const rank = LAYER_RANK[layer];
  for (const file of filesByLayer.get(layer)) {
    const rel = relative(ROOT, file);
    const src = readFileSync(file, 'utf8');
    let m;
    while ((m = IMPORT_RE.exec(src)) !== null) {
      const imp = m[1];
      const targetLayer = moduleToLayer.get(imp);
      if (targetLayer && LAYER_RANK[targetLayer] > rank) {
        violations.push(`${rel}: ${layer} module must not import ${targetLayer} module ${imp}`);
      }
      if (layer === 'core' && FORBIDDEN_IN_CORE.some((re) => re.test(imp))) {
        violations.push(`${rel}: pure core module must not import impure module ${imp}`);
      }
    }
  }
}

const contractFiles = walkHs(join(ROOT, 'src-contract'));
for (const file of contractFiles) {
  const rel = relative(ROOT, file);
  const src = readFileSync(file, 'utf8');
  let m;
  while ((m = IMPORT_RE.exec(src)) !== null) {
    const imp = m[1];
    if (FORBIDDEN_IN_CORE.some((re) => re.test(imp))) {
      violations.push(`${rel}: pure sabela-contract module must not import impure module ${imp}`);
    }
  }
}

// Phase 3 web & network-budget static stewards:
// 1. No positional Servant `:<|>` chains in src/web/ (use NamedRoutes records).
// 2. No refreshKernelState() calls inside 04-sse.js (push-only kernelSnapshot).
// 3. At most 1 `api('GET', 'kernel')` fallback across static/src/index/js/.
// 4. No sequential `/source` PUT loop or `api('GET', 'notebook')` in 18-actions.js.
for (const file of filesByLayer.get('web')) {
  const rel = relative(ROOT, file);
  const src = readFileSync(file, 'utf8');
  if (/:\<\|\>/.test(src)) {
    violations.push(`${rel}: positional Servant ':<|>' is forbidden; use NamedRoutes records`);
  }
  if (/Access-Control-Allow-Origin[^"\n]*\*/.test(src)) {
    violations.push(`${rel}: wildcard Access-Control-Allow-Origin '*' is forbidden (MDN CORS)`);
  }
}

const sseJs = readFileSync(join(ROOT, 'static/src/index/js/04-sse.js'), 'utf8');
if (/\brefreshKernelState\s*\(/.test(sseJs)) {
  violations.push('static/src/index/js/04-sse.js: must use pushed kernelSnapshot, not refreshKernelState()');
}

const actionsJs = readFileSync(join(ROOT, 'static/src/index/js/18-actions.js'), 'utf8');
if (/cell\/\$\{[^}]+\}\/source/.test(actionsJs)) {
  violations.push('static/src/index/js/18-actions.js: must batch dirty drafts, not loop PUT /source');
}
if (/api\(\s*['"]GET['"]\s*,\s*['"]notebook['"]\s*\)/.test(actionsJs)) {
  violations.push('static/src/index/js/18-actions.js: must not re-fetch GET /api/notebook after mutation');
}

const indexJsDir = join(ROOT, 'static/src/index/js');
let getKernelCalls = 0;
for (const entry of readdirSync(indexJsDir)) {
  const full = join(indexJsDir, entry);
  if (statSync(full).isFile() && entry.endsWith('.js')) {
    const txt = readFileSync(full, 'utf8');
    const matches = txt.match(/api\(\s*['"]GET['"]\s*,\s*['"]kernel['"]\s*\)/g);
    if (matches) getKernelCalls += matches.length;
    // Phase 4 zero-polling steward (P5): ban timer polling loops in frontend JS.
    if (/await\s+new\s+Promise\s*\([^)]*setTimeout/.test(txt)) {
      violations.push(`static/src/index/js/${entry}: timer polling loop (await setTimeout) is forbidden; drive via SSE`);
    }
    if (
      entry.startsWith('26') &&
      /setTimeout\s*\([^)]*(?:reuseLoadColumns|designerAwaitColumns|fetchBindingColumns)/.test(txt)
    ) {
      violations.push(`static/src/index/js/${entry}: recursive setTimeout column polling is forbidden; drive via SSE`);
    }
  }
}
if (getKernelCalls > 1) {
  violations.push(`static/src/index/js/: expected <= 1 fallback GET /api/kernel call, found ${getKernelCalls}`);
}

if (violations.length) {
  console.error(`✗ ${violations.length} architecture boundary violation(s):\n`);
  for (const v of violations) console.error(`  - ${v}`);
  process.exit(1);
}

const summary = LAYERS.map((l) => `${l}:${filesByLayer.get(l).length}`).join(', ');
console.log(`✓ Architecture layers clean (${summary})`);

#!/usr/bin/env node
// Frontend TEA architecture steward (Phase 5):
//   1. Zero DOM/network/timer globals inside js/model/ and js/update/
//   2. Zero top-level mutable let/var bindings inside js/model/, js/update/, js/view/
//   3. Zero container.innerHTML wipes in 16-render.js and js/view/reconcile-cells.js
//   4. Zero inline on(click|input|change|keydown)= handlers in index HTML & cell renderers
//
// Usage: node tools/check-frontend-arch.mjs

import { existsSync, readdirSync, readFileSync, statSync } from 'node:fs';
import { join, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const ROOT = resolve(fileURLToPath(new URL('..', import.meta.url)));
const JS_ROOT = join(ROOT, 'static/src/index/js');
const violations = [];

const FORBIDDEN_PURE_GLOBALS = [
  /\bdocument\b/,
  /\bwindow\b/,
  /\bfetch\s*\(/,
  /\bEventSource\b/,
  /\blocalStorage\b/,
  /\bsessionStorage\b/,
  /\bsetTimeout\s*\(/,
  /\bsetInterval\s*\(/,
  /\bXMLHttpRequest\b/,
];

function stripComments(src) {
  return src.replace(/\/\*[\s\S]*?\*\//g, '').replace(/\/\/[^\n]*/g, '');
}

function listJs(dir) {
  if (!existsSync(dir)) return [];
  const out = [];
  for (const entry of readdirSync(dir)) {
    const full = join(dir, entry);
    if (statSync(full).isFile() && entry.endsWith('.js')) out.push(full);
  }
  return out;
}

// 1. Pure TEA layers (model/, update/) must never touch DOM, network, or timers.
for (const sub of ['model', 'update']) {
  for (const file of listJs(join(JS_ROOT, sub))) {
    const rel = relative(ROOT, file);
    const code = stripComments(readFileSync(file, 'utf8'));
    for (const re of FORBIDDEN_PURE_GLOBALS) {
      if (re.test(code)) {
        violations.push(`${rel}: pure ${sub}/ module must not reference ${re}`);
      }
    }
  }
}

// 2. model/, update/, and view/ must not declare top-level mutable let/var state.
for (const sub of ['model', 'update', 'view']) {
  for (const file of listJs(join(JS_ROOT, sub))) {
    const rel = relative(ROOT, file);
    const lines = stripComments(readFileSync(file, 'utf8')).split('\n');
    for (let i = 0; i < lines.length; i++) {
      if (/^(?:let|var)\s+/.test(lines[i])) {
        violations.push(`${rel}:${i + 1}: top-level mutable state is forbidden outside runtime/store.js`);
      }
    }
  }
}

// 3. No whole-notebook innerHTML wipe in 16-render.js or view/reconcile-cells.js.
for (const rel of ['static/src/index/js/16-render.js', 'static/src/index/js/view/reconcile-cells.js']) {
  const code = stripComments(readFileSync(join(ROOT, rel), 'utf8'));
  if (/container\.innerHTML\s*=/.test(code)) {
    violations.push(`${rel}: container.innerHTML wipe is forbidden; use reconcileNotebookCells`);
  }
}

// 4. Zero inline on(click|input|change|keydown)= attributes in index HTML & ALL index JS.
const indexAllJs = [];
for (const entry of readdirSync(JS_ROOT)) {
  const full = join(JS_ROOT, entry);
  if (statSync(full).isFile() && entry.endsWith('.js')) indexAllJs.push(relative(ROOT, full));
  else if (statSync(full).isDirectory()) {
    for (const f of listJs(full)) indexAllJs.push(relative(ROOT, f));
  }
}
for (const rel of ['static/src/index/index.html', 'static/src/index/html/modals.html', ...indexAllJs]) {
  const txt = stripComments(readFileSync(join(ROOT, rel), 'utf8'));
  // Allow JS property assignments (el.onclick = fn), forbid HTML inline on*= attributes.
  if (/(?:^|[\s"'`<])on(?:click|input|change|keydown)\s*=/im.test(txt)) {
    violations.push(`${rel}: inline on*= HTML attribute is forbidden (breaks strict CSP); use data-action`);
  }
}

// 5. postMessage bridge must validate both origin and source window (MDN Web Security).
const bridgeSrc = readFileSync(join(JS_ROOT, '22-widget-bridge.js'), 'utf8');
if (!/function\s+isTrustedMessage\b/.test(bridgeSrc) || !/if\s*\(\s*!isTrustedMessage\(e\)\s*\)/.test(bridgeSrc)) {
  violations.push('static/src/index/js/22-widget-bridge.js: message listener must guard with isTrustedMessage(e)');
}

// 6. Output iframes must remain opaque-origin sandboxed (never allow-same-origin).
const mimeRenderSrc = stripComments(readFileSync(join(ROOT, 'static/src/shared/mime-render.js'), 'utf8'));
if (/allow-same-origin/.test(mimeRenderSrc)) {
  violations.push('static/src/shared/mime-render.js: allow-same-origin is forbidden on output iframes');
}

if (violations.length) {
  console.error(`✗ ${violations.length} frontend architecture violation(s):\n`);
  for (const v of violations) console.error(`  - ${v}`);
  process.exit(1);
}

console.log('✓ Frontend TEA architecture clean (model/update purity, O(1) reconciler, delegated actions)');

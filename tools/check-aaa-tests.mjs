#!/usr/bin/env node
// Arrange-Act-Assert (AAA) test-quality steward (Phase 6):
//   1. Zero `threadDelay` inside pure domain test suites (test/Test/{Core,Viz}/)
//   2. Zero `Assert -> Act` multi-phase ping-pong inside mirrored AAA suites
//      (test/Test/{Core,Viz,Runtime,Web,AI}/)
//   3. All `tools/*-test.mjs` suites must use built-in `node:test` + `node:assert/strict`
//      (no hand-rolled failure arrays).
//
// Usage: node tools/check-aaa-tests.mjs

import { existsSync, readdirSync, readFileSync, statSync } from 'node:fs';
import { join, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const ROOT = resolve(fileURLToPath(new URL('..', import.meta.url)));
const violations = [];

function walkHs(dir) {
  if (!existsSync(dir)) return [];
  const out = [];
  for (const entry of readdirSync(dir)) {
    const full = join(dir, entry);
    if (statSync(full).isDirectory()) out.push(...walkHs(full));
    else if (entry.endsWith('.hs')) out.push(full);
  }
  return out;
}

// 1. Pure domain suites (Core, Viz) must never use threadDelay.
for (const layer of ['Core', 'Viz']) {
  for (const file of walkHs(join(ROOT, 'test/Test', layer))) {
    const rel = relative(ROOT, file);
    const src = readFileSync(file, 'utf8');
    if (/\bthreadDelay\b/.test(src)) {
      violations.push(`${rel}: pure ${layer} spec must not call threadDelay`);
    }
  }
}

// 2. Detect Assert -> Act ping-pong inside `it` blocks of mirrored AAA suites.
const ASSERT_RE = /\b(?:shouldBe|shouldNotBe|shouldSatisfy|shouldContain|shouldReturn)\b/;
const STATEFUL_ACT_RE =
  /\b(?:rnCellEdit|rnRunAll|rnWidgetCell|applyRunMode|setRunMode|commitAction|beginAction|markUndone|callWai|callWaiWith|modifyNotebook|handleReset|commitAcceptedEdit)\b/;

for (const layer of ['Core', 'Viz', 'Runtime', 'Web', 'AI']) {
  for (const file of walkHs(join(ROOT, 'test/Test', layer))) {
    const rel = relative(ROOT, file);
    const lines = readFileSync(file, 'utf8').split('\n');
    let inIt = false;
    let itIndent = 0;
    let itLine = 0;
    let seenAssert = false;

    for (let i = 0; i < lines.length; i++) {
      const line = lines[i];
      const trimmed = line.trim();
      if (!trimmed || trimmed.startsWith('--')) continue;
      const indent = line.length - line.trimStart().length;

      if (/^it\b/.test(trimmed)) {
        inIt = true;
        itIndent = indent;
        itLine = i + 1;
        seenAssert = false;
        continue;
      }
      if (inIt && indent <= itIndent && !trimmed.startsWith('"') && !trimmed.startsWith('$')) {
        inIt = false;
        seenAssert = false;
      }
      if (!inIt) continue;

      if (seenAssert && STATEFUL_ACT_RE.test(trimmed)) {
        violations.push(
          `${rel}:${i + 1}: Assert -> Act ping-pong inside 'it' block starting at line ${itLine} (split into separate AAA tests)`
        );
        seenAssert = false;
      }
      if (ASSERT_RE.test(trimmed)) {
        seenAssert = true;
      }
    }
  }
}

// 3. Every tools/*-test.mjs must use built-in node:test and node:assert/strict.
const toolsDir = join(ROOT, 'tools');
let jsSuites = 0;
for (const entry of readdirSync(toolsDir)) {
  if (!entry.endsWith('-test.mjs')) continue;
  jsSuites++;
  const rel = `tools/${entry}`;
  const src = readFileSync(join(toolsDir, entry), 'utf8');
  if (!/from\s+['"]node:test['"]/.test(src)) {
    violations.push(`${rel}: must import { describe, it } from 'node:test'`);
  }
  if (!/from\s+['"]node:assert\/strict['"]/.test(src)) {
    violations.push(`${rel}: must import assert from 'node:assert/strict'`);
  }
  if (!/\bdescribe\s*\(/.test(src) || !/\bit\s*\(/.test(src)) {
    violations.push(`${rel}: must organize tests with describe() and it() AAA blocks`);
  }
  if (/\bconst\s+failures\s*=\s*\[\]/.test(src)) {
    violations.push(`${rel}: hand-rolled failures array is forbidden; use node:test assertions`);
  }
}

if (violations.length) {
  console.error(`✗ ${violations.length} AAA test steward violation(s):\n`);
  for (const v of violations) console.error(`  - ${v}`);
  process.exit(1);
}

console.log(`✓ AAA test stewards clean (Core/Viz zero-delay, mirrored single-Act AAA, ${jsSuites} node:test suites)`);

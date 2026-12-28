#!/usr/bin/env node
// Build a MicroHs WASM package + dataset bundle (`mhs-packages.json`) from
// local Haskell package directories (e.g. dataframe-mhs, granite, containers)
// and optional CSV/JSON dataset files.
//
// Because `mhs-embed.js` compiles `.hs` modules directly from Emscripten's
// `Module.FS`, mounting this bundle at `/home/web_user/` unlocks extra packages
// and datasets in the browser with zero Emscripten rebuild.
//
// Usage:
//   node tools/build-mhs-packages.mjs \
//     --pkg ../dataframe-mhs \
//     --pkg ../granite \
//     --data examples/Iris.csv \
//     --out static/mhs-packages.json

import { execFileSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, readdirSync, readFileSync, rmSync, statSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, dirname, join, relative, resolve } from 'node:path';
import { generateUnifiedPrelude } from './mhs-prelude-gen.mjs';

function parseArgs(argv) {
  const pkgs = [];
  const aliases = [];
  const data = [];
  let precompiled = false;
  let precompileWith = null;
  let pkgOut = 'static/sabela-prelude.pkg';
  let out = 'static/mhs-packages.json';
  for (let i = 0; i < argv.length; i++) {
    const a = argv[i];
    if (a === '--pkg' && argv[i + 1]) pkgs.push(argv[++i]);
    else if (a === '--alias' && argv[i + 1]) aliases.push(argv[++i].toLowerCase());
    else if (a === '--data' && argv[i + 1]) data.push(argv[++i]);
    else if (a === '--precompiled') precompiled = true;
    else if (a === '--precompile-with' && argv[i + 1]) {
      precompileWith = argv[++i];
      precompiled = true;
    } else if (a === '--pkg-out' && argv[i + 1]) pkgOut = argv[++i];
    else if (a === '--out' && argv[i + 1]) out = argv[++i];
    else if (a === '-h' || a === '--help') {
      console.log(
        'Usage: node tools/build-mhs-packages.mjs [--pkg <dir>]... [--alias <name>]... [--data <file>]... [--precompiled] [--precompile-with <mhs-bin>] [--pkg-out <path>] [--out <path>]'
      );
      process.exit(0);
    }
  }
  return { pkgs, aliases, data, precompiled, precompileWith, pkgOut, out };
}

function walkHs(dir, acc = []) {
  for (const entry of readdirSync(dir)) {
    if (entry.startsWith('.') || entry === 'dist-newstyle') continue;
    const full = join(dir, entry);
    const st = statSync(full);
    if (st.isDirectory()) walkHs(full, acc);
    else if (entry.endsWith('.hs')) acc.push(full);
  }
  return acc;
}

function readCabalMeta(pkgDir) {
  const cabalFile = readdirSync(pkgDir).find((f) => f.endsWith('.cabal'));
  if (!cabalFile) {
    return { name: basename(pkgDir).toLowerCase(), srcDirs: [join(pkgDir, 'src')] };
  }
  const text = readFileSync(join(pkgDir, cabalFile), 'utf8');
  const nameMatch = text.match(/^\s*name\s*:\s*(\S+)/im);
  const name = (nameMatch ? nameMatch[1] : basename(pkgDir)).toLowerCase();
  const libSection = text.split(/^\s*(?:executable|test-suite|benchmark)\b/im)[0];
  const dirMatches = [...libSection.matchAll(/^\s*hs-source-dirs\s*:\s*(.+)$/gim)];
  const srcDirs = dirMatches.length
    ? dirMatches.flatMap((m) =>
        m[1]
          .split(/[,\s]+/)
          .map((d) => d.trim())
          .filter(Boolean)
          .map((d) => join(pkgDir, d))
      )
    : [join(pkgDir, 'src')];
  return { name, srcDirs };
}

const { pkgs, aliases, data, precompiled, precompileWith, pkgOut, out } = parseArgs(process.argv.slice(2));
const packages = [];
const files = {};
const datasets = {};

// Resolve `#ifdef __MHS__` / `#ifndef __MHS__` blocks at bundle time and strip
// `{-# LANGUAGE CPP #-}` so MicroHs WASM never tries to spawn external `cpphs`.
function preprocessMhsCpp(src) {
  if (!/LANGUAGE\s+[^#]*\bCPP\b/.test(src)) return src;
  const out = [];
  const stack = [];
  const active = () => stack.every((f) => f.keep);
  for (const line of src.split('\n')) {
    const trimmed = line.trim();
    if (/^\{-\#\s*LANGUAGE\s+CPP\s*\#-\}$/.test(trimmed)) {
      out.push('');
    } else if (/^\{-\#\s*LANGUAGE\b/.test(trimmed) && /\bCPP\b/.test(trimmed)) {
      out.push(line.replace(/,\s*CPP\b|\bCPP\s*,\s*/g, ''));
    } else if (/^#ifdef\s+__MHS__\b/.test(trimmed)) {
      stack.push({ keep: true, seenElse: false });
      out.push('');
    } else if (/^#ifndef\s+__MHS__\b/.test(trimmed)) {
      stack.push({ keep: false, seenElse: false });
      out.push('');
    } else if (/^#else\b/.test(trimmed) && stack.length > 0) {
      const top = stack[stack.length - 1];
      top.keep = !top.keep;
      top.seenElse = true;
      out.push('');
    } else if (/^#endif\b/.test(trimmed) && stack.length > 0) {
      stack.pop();
      out.push('');
    } else {
      out.push(active() ? line : '');
    }
  }
  return out.join('\n');
}

// Minimal O(1) Data.Array backed by MicroHs's primitive IOArray, injected only
// when a bundled package imports Data.Array (the embedded web-mhs base omits array).
const MHS_DATA_ARRAY_SHIM = `module Data.Array (
    Array,
    listArray,
    array,
    (!),
    bounds,
    indices,
    elems,
    assocs,
) where

import Data.Ix (Ix (..))
import Primitives (IOArray, primArrAlloc, primArrRead, primArrWrite)
import System.IO.Unsafe (unsafePerformIO)

data Array i e = Array !(i, i) !(IOArray e)

bounds :: Array i e -> (i, i)
bounds (Array b _) = b

listArray :: Ix i => (i, i) -> [e] -> Array i e
listArray b xs = unsafePerformIO $ do
    let n = rangeSize b
    arr <- primArrAlloc n (error "Data.Array: uninitialized element")
    let go i _ | i >= n = return ()
        go _ [] = return ()
        go i (v : vs) = primArrWrite arr i v >> go (i + 1) vs
    go 0 xs
    return (Array b arr)

array :: Ix i => (i, i) -> [(i, e)] -> Array i e
array b ivs = unsafePerformIO $ do
    let n = rangeSize b
    arr <- primArrAlloc n (error "Data.Array: uninitialized element")
    let go [] = return ()
        go ((i, v) : rest) = primArrWrite arr (index b i) v >> go rest
    go ivs
    return (Array b arr)

(!) :: Ix i => Array i e -> i -> e
(!) (Array b arr) i = unsafePerformIO (primArrRead arr (index b i))

indices :: Ix i => Array i e -> [i]
indices (Array b _) = range b

elems :: Ix i => Array i e -> [e]
elems a@(Array b _) = [a ! i | i <- range b]

assocs :: Ix i => Array i e -> [(i, e)]
assocs a@(Array b _) = [(i, a ! i) | i <- range b]
`;

const MHS_DATA_ARRAY_ST_SHIM = `module Data.Array.ST (
    STArray,
    newArray,
    readArray,
    writeArray,
    getBounds,
) where

import Control.Monad.ST (ST)
import Control.Monad.ST.Unsafe (unsafeIOToST)
import Data.Ix (Ix (..))
import Primitives (IOArray, primArrAlloc, primArrRead, primArrWrite)

data STArray s i e = STArray !(i, i) !(IOArray e)

getBounds :: STArray s i e -> ST s (i, i)
getBounds (STArray b _) = return b

newArray :: Ix i => (i, i) -> e -> ST s (STArray s i e)
newArray b e = unsafeIOToST $ do
    arr <- primArrAlloc (rangeSize b) e
    return (STArray b arr)

readArray :: Ix i => STArray s i e -> i -> ST s e
readArray (STArray b arr) i = unsafeIOToST (primArrRead arr (index b i))

writeArray :: Ix i => STArray s i e -> i -> e -> ST s ()
writeArray (STArray b arr) i e = unsafeIOToST (primArrWrite arr (index b i) e)
`;

for (const dir of pkgs) {
  const abs = resolve(dir);
  const { name, srcDirs } = readCabalMeta(abs);
  if (!packages.includes(name)) packages.push(name);
  for (const sd of srcDirs) {
    for (const hs of walkHs(sd)) {
      const rel = relative(sd, hs).replace(/\\/g, '/');
      files[rel] = preprocessMhsCpp(readFileSync(hs, 'utf8'));
    }
  }
}

if (!files['Data/Array.hs'] && Object.values(files).some((s) => /\bimport\s+(?:qualified\s+)?Data\.Array\b/.test(s))) {
  files['Data/Array.hs'] = MHS_DATA_ARRAY_SHIM;
  if (!packages.includes('array')) packages.push('array');
}
if (!files['Data/Array/ST.hs'] && Object.values(files).some((s) => /\bimport\s+(?:qualified\s+)?Data\.Array\.ST\b/.test(s))) {
  files['Data/Array/ST.hs'] = MHS_DATA_ARRAY_ST_SHIM;
  if (!packages.includes('array')) packages.push('array');
}

for (const al of aliases) {
  if (!packages.includes(al)) packages.push(al);
}

for (const df of data) {
  const abs = resolve(df);
  datasets[basename(abs)] = readFileSync(abs, 'utf8');
}

const precompiledModules = precompiled
  ? Object.keys(files)
      .filter((rel) => rel !== 'DataFrame/Display.hs')
      .map((rel) => rel.replace(/\.hs$/, ''))
  : undefined;

if (precompileWith) {
  const work = mkdtempSync(join(tmpdir(), 'sabela-mhs-pkg-'));
  try {
    const preludeMods = generateUnifiedPrelude(work, preprocessMhsCpp);
    const mods = [...preludeMods];
    for (const rel of precompiledModules) {
      const hsRel = rel + '.hs';
      const dest = join(work, hsRel);
      mkdirSync(dirname(dest), { recursive: true });
      writeFileSync(dest, files[hsRel]);
      mods.push(rel.replace(/\//g, '.'));
    }
    execFileSync(precompileWith, ['-Psabela-prelude-0.1.0', `-i${work}`, `-o${resolve(pkgOut)}`, ...mods], {
      stdio: 'inherit',
    });
    console.log(`✓ precompiled ${pkgOut} (${mods.length} modules)`);
    for (const m of preludeMods) {
      const relPath = m.replace(/\./g, '/');
      if (!precompiledModules.includes(relPath)) precompiledModules.push(relPath);
    }
  } finally {
    rmSync(work, { recursive: true, force: true });
  }
}

const payload = precompiled
  ? { packages, precompiledPkg: 'sabela-prelude-0.1.0.pkg', precompiledModules, files: {}, datasets }
  : { packages, files, datasets };
writeFileSync(resolve(out), JSON.stringify(payload));
console.log(
  precompiled
    ? `✓ wrote ${out} (${packages.length} packages, ${precompiledModules.length} precompiled modules, ${Object.keys(datasets).length} datasets)`
    : `✓ wrote ${out} (${packages.length} packages, ${Object.keys(files).length} .hs modules, ${Object.keys(datasets).length} datasets)`
);

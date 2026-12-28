// ── Cell → REPL input + dependency tracking ──────────────────────────────
//
// The runner drives ONE persistent `mhsi` REPL (see 03-mhs-engine.js). Each cell
// is fed as REPL input — definitions accumulate, expressions print. Dependency
// tracking decides which cells to (re)feed so an edit only re-runs its dependents.

// A cell is a declaration if it binds/imports/declares rather than being a bare
// expression. (Kept for classification by other partials.)
function isDeclarationCell(code) {
  const lines = code.split('\n').filter((l) => l.trim() && !/^\s*--/.test(l));
  if (lines.length === 0) return true; // empty → nothing to print
  if (/^\s*import\b/m.test(code)) return true;
  if (/^(data|newtype|type|class|instance|infix|infixl|infixr)\b/m.test(code)) return true;
  if (/^\s*(let|if|case|do)\b/.test(lines[0])) return false;
  // A binding, top-level IO bind (`df <- ...`), or type signature at column 0,
  // ignoring `::` inside parens (`(65 :: Int)`), strings, and `==`.
  if (!/^\s/.test(lines[0])) {
    const firstNoStr = lines[0].replace(/"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'/g, '');
    if (/^[a-z_][\w']*(?:\s*,\s*[a-z_][\w']*)*\s*::/.test(firstNoStr)) return true;
    if (/^(?:[a-z_][\w']*|\([^)]+\))\s*<-/.test(firstNoStr)) return true;
    if (/^(?:[a-z_][\w']*|\([^)]+\))[^=]*(?<![><\/=!:@#$%^&*+\-.])=(?![=><])/.test(firstNoStr))
      return true;
  }
  return false;
}

// A ghci-style `let x = e` (no `in`): goes into main's do-block, not module
// scope (`let x = e` is illegal at the top level), and stays in scope for every
// later cell's statement.
function isLetCell(code) {
  return /^\s*let\b/.test(code) && !/\bin\b/.test(code);
}

// ── Dependency tracking (mirrors src/Sabela/Topo.hs) ─────────────────────────
// A cell depends on whichever cell first defines a name it uses; editing a cell
// only re-runs its transitive dependents, not the whole notebook.

// Top-level names a cell defines: bindings/signatures at column 0, data/newtype
// (+ their constructors), type/class names, and ghci `let x = …`.
function cellDefs(code) {
  const defs = new Set();
  for (const raw of code.split('\n')) {
    const line = raw.replace(/--.*$/, '');
    let m;
    if ((m = line.match(/^\s*(?:data|newtype)\s+([A-Z][\w']*)/))) {
      defs.add(m[1]);
      const rhs = line.slice(line.indexOf('=') + 1);
      if (line.includes('=')) for (const c of rhs.matchAll(/\b([A-Z][\w']*)\b/g)) defs.add(c[1]);
    } else if ((m = line.match(/^\s*(?:type|class)\s+([A-Z][\w']*)/))) {
      defs.add(m[1]);
    } else if ((m = line.match(/^\s*let\s+([a-z_][\w']*)\s*=/))) {
      defs.add(m[1]);
    } else if ((m = line.match(/^([a-z_][\w']*)\s*<-/))) {
      if (m[1] !== '_') defs.add(m[1]);
    } else if ((m = line.match(/^\(([^)]+)\)\s*<-/))) {
      for (const id of m[1].matchAll(/\b([a-z_][\w']*)\b/g)) {
        if (id[1] !== '_') defs.add(id[1]);
      }
    } else if ((m = line.match(/^([a-z_][\w']*)\s*(?:::|[^=]*=(?!=))/))) {
      defs.add(m[1]);
    }
  }
  return defs;
}

// Every identifier a cell references (comments stripped).
function cellUses(code) {
  const uses = new Set();
  for (const m of code.replace(/--.*$/gm, '').matchAll(/[A-Za-z_][\w']*/g)) uses.add(m[0]);
  return uses;
}

// Dependency graph in BOTH directions. First cell to define a name owns it
// (first-wins, like Topo's defMap). revDeps: definer → its dependents (downstream,
// for "what to re-run on edit"); fwdDeps: cell → cells it depends on (upstream,
// for "what must be fed first" in the stateful REPL).
function buildDeps(cells) {
  const defMap = new Map();
  cells.forEach((c, i) => {
    for (const name of cellDefs(c.code)) if (!defMap.has(name)) defMap.set(name, i);
  });
  const revDeps = new Map();
  const fwdDeps = new Map();
  cells.forEach((c, i) => {
    for (const name of cellUses(c.code)) {
      const dk = defMap.get(name);
      if (dk !== undefined && dk !== i) {
        if (!revDeps.has(dk)) revDeps.set(dk, new Set());
        revDeps.get(dk).add(i);
        if (!fwdDeps.has(i)) fwdDeps.set(i, new Set());
        fwdDeps.get(i).add(dk);
      }
    }
  });
  return { revDeps, fwdDeps };
}

// Transitive dependents of `root` (including root itself).
function affectedFrom(root, revDeps) {
  const seen = new Set([root]);
  const queue = [root];
  while (queue.length) {
    for (const d of revDeps.get(queue.shift()) || []) {
      if (!seen.has(d)) {
        seen.add(d);
        queue.push(d);
      }
    }
  }
  return seen;
}

// Turn a cell's source into REPL input lines (kept for compatibility/tests).
function cellToReplLines(code) {
  const units = [];
  for (const raw of code.split('\n')) {
    const line = raw.replace(/\s+$/, '');
    if (!line.trim() || /^\s*--/.test(line)) continue;
    if (/^\s/.test(line) && units.length) units[units.length - 1] += ' ' + line.trim();
    else units.push(line.trim());
  }
  return units.map((u) => {
    const m = u.match(/^let\s+(.+)$/);
    return m && !/\bin\b/.test(u) ? m[1] : u;
  });
}

// Assemble the ordered cell closure into a single Haskell module (`SabelaCells`)
// written to Module.FS so MicroHs parses full multi-line layout (`do`, `case`,
// `where`, multi-clause defs). Returns `{ source, evalCells, lineMap }`.
// Detect whether any cell in the closure uses Sabela.Picture or Sabela.Widgets
// so plain Haskell notebooks skip compiling unused preludes on cold start.
const PICTURE_RE =
  /\b(Sabela\.Picture|Picture|circle|rectangle|polyline|polygon|fromSvg|defaultCanvas|renderSvg|svgBody|pictureOn|strokeWidth|translate|rotate|group)\b/;
const WIDGETS_RE =
  /\b(Sabela\.Widgets|Sabela\.Scatter|Widget|showWidget|mkWidget|currentValue|constWidget|widgetGet|widgetRead|htmlWidget|slider|dropdown|checkbox|textInput|button|labeled|hstack|vstack|grid|panel|collapsible|collapsibleOpen|tab|tabs|form|widgetList|inputList|heading|caption|divider|editTable|buildWidget|buildAnyWidget|anyWidget|anyWidgetBuilder|scatterSelect|scatterSelectWith|defScatter|ScatterOpts)\b/;

// Split a line into `[code, comment]` where `--` starts outside string literals.
function splitLineComment(line) {
  let inStr = false;
  for (let i = 0; i < line.length; i++) {
    const ch = line[i];
    if (ch === '"' && line[i - 1] !== '\\') inStr = !inStr;
    else if (!inStr && ch === '-' && line[i + 1] === '-') {
      return [line.slice(0, i), line.slice(i)];
    }
  }
  return [line, ''];
}

// Desugar GHCi-style top-level `pat <- ioExpr` binds (preserving line count for
// error attribution) into `pat = SabelaUnsafe.unsafePerformIO (ioExpr)`.
function desugarTopBinds(codeLines) {
  const out = codeLines.slice();
  let usedUnsafe = false;
  for (let i = 0; i < out.length; i++) {
    const line = out[i];
    if (/^\s/.test(line) || /^\s*--/.test(line)) continue;
    const [codePart] = splitLineComment(line);
    const noStr = codePart.replace(/"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'/g, '');
    const m = noStr.match(/^([a-z_][\w']*|\([^)]+\))\s*<-/);
    if (!m) continue;
    const arrowIdx = codePart.indexOf('<-');
    if (arrowIdx < 0) continue;
    usedUnsafe = true;
    const pat = codePart.slice(0, arrowIdx).trimEnd();
    const rhsRest = line.slice(arrowIdx + 2);
    // Find the last indented continuation line belonging to this bind.
    let end = i;
    while (end + 1 < out.length) {
      const next = out[end + 1];
      if (next.trim() === '' || /^\s/.test(next)) end++;
      else break;
    }
    while (end > i && (out[end].trim() === '' || /^\s*--/.test(out[end]))) end--;
    if (end === i) {
      const [rhsCode, rhsComment] = splitLineComment(rhsRest);
      out[i] = pat + ' = SabelaUnsafe.unsafePerformIO (' + rhsCode.trim() + ')' + (rhsComment ? ' ' + rhsComment : '');
    } else {
      out[i] = pat + ' = SabelaUnsafe.unsafePerformIO (' + rhsRest;
      const [endCode, endComment] = splitLineComment(out[end]);
      out[end] = endCode.trimEnd() + ')' + (endComment ? ' ' + endComment : '');
    }
    i = end;
  }
  return { lines: out, usedUnsafe };
}

// Split a declaration cell into `{ decls, trailingExpr }` when its final
// top-level block is a bare expression (e.g. `fibs = ...\ntake n fibs`).
function splitTrailingExpr(codeLines) {
  let lastTop = -1;
  for (let idx = codeLines.length - 1; idx >= 0; idx--) {
    const l = codeLines[idx];
    if (!l.trim() || /^\s*--/.test(l)) continue;
    if (!/^\s/.test(l)) {
      lastTop = idx;
      break;
    }
  }
  if (lastTop <= 0) return { decls: codeLines, trailingExpr: null };
  const head = splitLineComment(codeLines[lastTop])[0].trim();
  const isDeclHead =
    /^(?:data|newtype|type|class|instance|infix[lr]?|default|foreign)\b/.test(head) ||
    /^[a-z_(][\w',\s()]*\s*::/.test(head) ||
    /^(?:[a-z_][\w']*|\([^)]+\))(?:\s+[^=<-]+)*\s*(?:=(?!=)|<-|\|)/.test(head);
  if (isDeclHead) return { decls: codeLines, trailingExpr: null };
  return {
    decls: codeLines.slice(0, lastTop),
    trailingExpr: codeLines.slice(lastTop),
  };
}

function assembleModule(live, order, affected) {
  const combined = order.map((i) => live[i].code).join('\n');
  const imports = ['import Sabela.Display'];
  if (PICTURE_RE.test(combined)) imports.push('import Sabela.Picture');
  if (WIDGETS_RE.test(combined)) imports.push('import Sabela.Widgets');
  if (/\b(scatterSelect|scatterSelectWith|defScatter|ScatterOpts)\b/.test(combined)) {
    imports.push('import Sabela.Scatter');
  }
  const seenImports = new Set(imports);
  const bodyLines = [];
  const evalCells = [];
  const lineMap = [];

  for (const i of order) {
    const rawLines = live[i].code.split('\n');
    const codeLines = [];
    for (const line of rawLines) {
      if (/^\s*--\s*(hide|cabal:)/i.test(line)) continue;
      if (/^\s*import\b/.test(line)) {
        const imp = line.trim();
        if (!seenImports.has(imp)) {
          seenImports.add(imp);
          imports.push(imp);
        }
      } else {
        codeLines.push(line);
      }
    }
    const body = codeLines.join('\n').trim();
    if (!body) continue;

    const startOffset = bodyLines.length;
    if (isLetCell(body)) {
      const stripped = body.replace(/^\s*let\s+/, '');
      for (const l of stripped.split('\n')) bodyLines.push(l);
    } else if (isDeclarationCell(body)) {
      const { decls, trailingExpr } = splitTrailingExpr(codeLines);
      const desugared = desugarTopBinds(decls);
      if (desugared.usedUnsafe) {
        const imp = 'import qualified System.IO.Unsafe as SabelaUnsafe';
        if (!seenImports.has(imp)) {
          seenImports.add(imp);
          imports.push(imp);
        }
      }
      for (const l of desugared.lines) bodyLines.push(l);
      if (trailingExpr) {
        bodyLines.push('_sabela_val_' + i + ' =');
        for (const l of trailingExpr) bodyLines.push('  ' + l);
        if (affected.has(i)) evalCells.push(i);
      }
    } else {
      bodyLines.push('_sabela_val_' + i + ' =');
      for (const l of codeLines) bodyLines.push('  ' + l);
      if (affected.has(i)) evalCells.push(i);
    }
    lineMap.push({ cellIndex: i, startOffset, endOffset: bodyLines.length - 1 });
    bodyLines.push('');
  }

  const header = ['module SabelaCells where', ...imports, ''];
  const headerLen = header.length;
  const adjustedMap = lineMap.map((m) => ({
    cellIndex: m.cellIndex,
    startLine: headerLen + m.startOffset + 1,
    endLine: headerLen + m.endOffset + 1,
  }));
  return {
    source: [...header, ...bodyLines].join('\n'),
    evalCells,
    lineMap: adjustedMap,
  };
}

// Attribute `SabelaCells.hs:LINE:COL:` compile errors back to the cell that
// owns that line. Returns a Map<cellIndex, string[]>; unmapped errors fall back
// to key -1.
function mapModuleErrors(errText, lineMap) {
  const byCell = new Map();
  if (!errText || !errText.trim()) return byCell;
  const push = (idx, line) => {
    if (!byCell.has(idx)) byCell.set(idx, []);
    byCell.get(idx).push(line);
  };
  let lastCell = -1;
  for (const line of errText.split('\n')) {
    const m = line.match(/SabelaCells\.hs(?::(\d+):|":\s*line\s*(\d+))/);
    if (m) {
      const ln = parseInt(m[1] || m[2], 10);
      const hit = lineMap.find((r) => ln >= r.startLine && ln <= r.endLine);
      lastCell = hit ? hit.cellIndex : -1;
    }
    push(lastCell, line);
  }
  return byCell;
}

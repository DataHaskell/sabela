// ── MicroHs Sabela.Display prelude + MIME output parser ──────────────────
//
// Preloaded into the MicroHs WASM virtual FS at /home/web_user/Sabela/Display.hs
// and imported into the persistent mhsi session on boot and after :clear.
//
// `Rich` implements `Show` by emitting Sabela's `<!-- MIME:... -->` envelope,
// so bare expression cells like `svg "<svg ...>"` or `table hs rows` render
// richly in mhsi (which lacks GHCi's `-interactive-print`) without needing an
// explicit `display` call.

const SABELA_DISPLAY_HS = [
  'module Sabela.Display (',
  '  Display(..), Rich(..),',
  '  md, html, svg, latex, json, png, jpeg, table, tableOf',
  ') where',
  '',
  'class Display a where',
  '  display :: a -> IO ()',
  '',
  'instance Display Int where display = print',
  'instance Display Integer where display = print',
  'instance Display Double where display = print',
  'instance Display Bool where display = print',
  'instance Display [Char] where display = print',
  '',
  'data Rich = Rich String String',
  '',
  'formatMime_ :: String -> String -> String',
  'formatMime_ t c = "<!-- MIME:" ++ t ++ " -->\\n" ++ c ++ "\\n<!-- MIME:text/plain -->"',
  '',
  'instance Show Rich where',
  '  show (Rich mime content) = formatMime_ mime content',
  '',
  'instance Display Rich where',
  '  display (Rich mime content) = putStrLn (formatMime_ mime content)',
  '',
  'md, html, svg, latex, json :: String -> Rich',
  'md = Rich "text/markdown"',
  'html = Rich "text/html"',
  'svg = Rich "image/svg+xml"',
  'latex = Rich "text/latex"',
  'json = Rich "application/json"',
  '',
  'png, jpeg :: String -> Rich',
  'png = Rich "image/png;base64"',
  'jpeg = Rich "image/jpeg;base64"',
  '',
  'escHtml_ :: String -> String',
  'escHtml_ = concatMap esc',
  '  where',
  "    esc '<' = \"&lt;\"",
  "    esc '>' = \"&gt;\"",
  "    esc '&' = \"&amp;\"",
  "    esc '\"' = \"&quot;\"",
  '    esc c = [c]',
  '',
  'table :: [String] -> [[String]] -> Rich',
  'table hs rs = tableOf hs (take 1000 rs) (length rs)',
  '',
  'tableOf :: [String] -> [[String]] -> Int -> Rich',
  'tableOf hs rows total = html $',
  '  "<style>table.st{border-collapse:collapse;width:100%;font-size:12px}" ++',
  '  "table.st th,table.st td{border:1px solid var(--sabela-border,#e2e2ea);padding:4px 8px;text-align:left}" ++',
  '  "table.st th{background:var(--sabela-raised,#f4f7f9);font-weight:600}" ++',
  '  ".st-meta{font-size:11px;color:var(--sabela-dim,#949aab);margin-top:4px}</style>" ++',
  '  "<table class=\\"st\\"><thead><tr>" ++ concatMap (\\h -> "<th>" ++ escHtml_ h ++ "</th>") hs ++',
  '  "</tr></thead><tbody>" ++',
  '  concatMap (\\r -> "<tr>" ++ concatMap (\\c -> "<td>" ++ escHtml_ c ++ "</td>") r ++ "</tr>") rows ++',
  '  "</tbody></table>" ++',
  '  (if total > length rows then "<div class=\\"st-meta\\">Showing " ++ show (length rows) ++ " of " ++ show total ++ " rows</div>" else "")',
].join('\n');

// Match Sabela.Output.parseMarker: `<!-- MIME:type -->` or `---MIME:type---`.
function parseMimeMarker(line) {
  const s = line.trim();
  if (s.startsWith('<!-- MIME:') && s.endsWith(' -->')) {
    const m = s.slice('<!-- MIME:'.length, -' -->'.length).trim();
    return m || null;
  }
  if (s.startsWith('---MIME:') && s.endsWith('---')) {
    const m = s.slice('---MIME:'.length, -'---'.length).trim();
    return m || null;
  }
  return null;
}

// Split raw stdout into [{ oiMime, oiOutput }] blocks, mirroring
// Sabela.Output.parseMimeOutputs. Empty/whitespace-only blocks are dropped.
function parseMimeOutputs(raw) {
  if (!raw) return [];
  const lines = raw.replace(/\r\n/g, '\n').split('\n');
  const out = [];
  let curMime = 'text/plain';
  let curLines = [];
  const flush = () => {
    const block = curLines.join('\n');
    if (block.trim()) out.push({ oiMime: curMime, oiOutput: block });
    curLines = [];
  };
  for (const line of lines) {
    const m = parseMimeMarker(line);
    if (m) {
      flush();
      curMime = m;
    } else {
      curLines.push(line);
    }
  }
  flush();
  return out;
}

// ── In-browser Sabela WASM backend: notebook state & Iris/FRP examples ───
const WASM_EXAMPLES = {
  "iris-wasm.md": {"nbTitle":"iris-wasm.md","nbCells":[{"cellId":1,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"# Exploring the Iris dataset\n\nA quick walkthrough of the Iris dataset using `dataframe-mhs` and Sabela's widgets.\n\n## Loading the data","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":2,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"-- cabal: build-depends: dataframe-mhs\nimport qualified DataFrame as D\nimport DataFrame ((.<=.), (.=), (|>))\nimport qualified DataFrame.Column as C\nimport qualified DataFrame.Functions as F\n\ndf <- D.readCsv \"iris.csv\"\n\ngetDbls nm = maybe [] id (lookup nm (D.columns df) >>= C.columnToDoubles)\n\ngetStrs nm = maybe [] (map snd . C.columnToDisplayPairs) (lookup nm (D.columns df))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":3,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"md (D.toMarkdown' (D.take 5 df))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":4,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"## Scatter plot and lasso selection\n\nPick petal or sepal measurements from the dropdown, then drag a loop around a group of points to inspect those rows in the table below.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":5,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"do\n  feature <- mkWidget (dropdown \"feature\" [\"petal\", \"sepal\"] \"petal\")\n  let cap = if feature == \"petal\" then \"Petal\" else \"Sepal\"\n  let lCol = feature ++ \".length\"\n  let wCol = feature ++ \".width\"\n  let pts = zip (getDbls lCol) (getDbls wCol)\n  let colorBy = map (\\v -> case v of { \"Setosa\" -> 0.0; \"Versicolor\" -> 1.0; _ -> 2.0 }) (getStrs \"variety\")\n  let opts = defScatter { soAlpha = 0.85, soRadius = 5, soTitle = cap ++ \" length vs. width\", soXLabel = cap ++ \" length (cm)\", soYLabel = cap ++ \" width (cm)\", soColorBy = colorBy }\n  _ <- mkWidget (scatterSelectWith \"iris-petal-lasso\" opts pts)\n  pure ()","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":6,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"do\n  sel <- widgetRead \"iris-petal-lasso\" ([] :: [Int])\n  let chosen = D.selectRows sel df\n  let n = fst (D.dimensions chosen)\n  display $ md (\"**\" ++ show n ++ \"** of \" ++ show (fst (D.dimensions df)) ++ \" flowers selected\" ++ (if n == 0 then \" — draw a lasso on the plot above to begin.\" else \":\"))\n  if n == 0 then pure () else display $ md (D.toMarkdown' chosen)","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":7,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"## Averages by species\n\nWe can group by `variety` and compute the mean petal length and width for each species.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":8,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"let summary =\n      df\n        |> D.groupBy [\"variety\"]\n        |> D.aggregate\n          [ \"avg_petal_length\" .= F.mean (D.double \"petal.length\")\n          , \"avg_petal_width\"  .= F.mean (D.double \"petal.width\")\n          ]\nin md (D.toMarkdown' summary)","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":9,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"## A simple threshold classifier\n\nSetosa separates cleanly on petal length, while versicolor and virginica mostly split on petal width. Move the `petal_cut_x10` slider to see how accuracy changes across all 150 rows.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":10,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"do\n  cutTenths <- mkWidget (slider \"petal_cut_x10\" 26 10 65)\n  let cutVal = fromIntegral cutTenths / 10.0 :: Double\n  let predExpr =\n        D.ifThenElse (D.double \"petal.length\" .<=. D.lit cutVal) (D.lit \"Setosa\")\n          (D.ifThenElse (D.double \"petal.width\" .<=. D.lit 1.65) (D.lit \"Versicolor\") (D.lit \"Virginica\"))\n  let scored = df |> D.derive \"predicted\" predExpr\n  let actuals = getStrs \"variety\"\n  let preds = maybe [] (map snd . C.columnToDisplayPairs) (lookup \"predicted\" (D.columns scored))\n  let correct = length [ () | (a, p) <- zip actuals preds, a == p ]\n  let acc = fromIntegral correct / fromIntegral (max 1 (length actuals)) * 100 :: Double\n  display $ md (\"With `petal.length <= \" ++ show cutVal ++ \"`: **\" ++ show correct ++ \"/\" ++ show (length actuals) ++ \"** correct (**\" ++ show (fromIntegral (round (acc * 10) :: Int) / 10 :: Double) ++ \"%** accuracy)\")","cellOutputs":[],"cellError":null,"cellDirty":false}]},
  "frp-tutorial.md": {"nbTitle":"frp-tutorial.md","nbCells":[{"cellId":1,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"# Functional Reactive Programming in Sabela\n\nCreating programs that use and produce multimedia requires reasoning about\nwhen things happen and why they happen. For example, a game is a series of\nintricate rules that govern what happens when a character moves forward,\ncollects a valuable item, or interacts with another character.\nWriting this kind of code gets complicated quickly since we think of programming\nas the process of writing sequential computer instructions. All the logic\nin a game is typically written into a large loop that, at every iteration,\nchecks if conditions of interest are met.\n\nFunctional reactive programming (FRP) is an alternative way to structure this.\nInstead of writing the update loop yourself, you describe how values change\nover time and let the runtime sample them. The idea comes from Conal Elliott\nand Paul Hudak's *Functional Reactive Animation* paper, which introduced two\nabstractions:\n\n- A *behaviour* is a value that varies continuously over time.\n- An *event* is something that happens at a specific point in time.\n\nLibraries like Yampa and reactive-banana (and more loosely, React and Elm) grew\nout of this model. Sabela includes a small implementation of it in\n`Sabela.Notebook` so we can play with it directly.\n\n## Getting started\n\nFirst we import `Sabela.Notebook`:","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":2,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"import Sabela.Notebook","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":3,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"Here is a small example of what we're working towards: a blue circle moving up\nand down over 3 seconds.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":4,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"animate 3 (\\t -> fill blue (circle (150, 150 + 80 * sin t) 30))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":5,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"This uses `animate`, `time`, and a `Picture`. Below we'll look at each of those\npieces in turn.\n\n## 1. Behaviours\n\nUnderneath, a behaviour is just a function from time to a value. Rather than\nwriting those functions by hand, we start from two primitives: `time` (the\ncurrent time) and `always x` (a constant value `x`). We combine them with\nregular arithmetic and sample them at a specific time with `at`.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":6,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"(at time 2.5, at (always 7) 99, at (2 * time + 1) 5)","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":7,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"Because `Behavior` has `Num` and `Floating` instances, `2 * time + 1` or\n`sin time` are themselves behaviours. Nothing is evaluated until you sample\nthem at a timestamp.\n\n## 2. Pictures and animation\n\nA `Picture` is a description of shapes and attributes. Calling `display`\nrenders it as SVG.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":8,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"display (fill red (circle (150, 150) 80))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":9,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"display (fill blue (rectangle (40, 60) 220 120) <> translate (150, 120) (fill white (circle (0, 0) 30)))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":10,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"animate 3 (\\t -> fill blue (circle (150, 150 + 80 * sin t) 30))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":11,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"`animate` samples 30 frames per second and plays them back in the browser. Since\nHaskell isn't running during playback, the animation stays smooth.\n\nIf you already have a `Behavior Picture`, you can pass it directly to\n`animateB`. Below, the circle's radius oscillates using `sin (2 * time)`.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":12,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"animateB 3 (fmap (\\r -> fill orange (circle (150, 150) r)) (40 + 20 * sin (2 * time)))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":13,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"## 3. Integration\n\n`integral` accumulates a behaviour over time. If a behaviour represents\nvelocity, its integral gives position. Below, upward velocity starts at 180 and\ndecreases linearly with time, so the ball rises and falls under gravity.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":14,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"animateB 2 (fmap (\\h -> fill green (circle (150, 250 - h) 20)) (integral (180 - 180 * time)))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":15,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"There is no manual simulation loop here. We state the relationship between\nvelocity and height, and `animateB` handles the sampling.\n\n## 4. Events\n\nWhile behaviours are continuous, an `Event` represents discrete occurrences\n(timestamps paired with values), built with `eventFromList`. `switcher` follows\nan initial behaviour and switches to a new one when an event fires. Below, the\nblue circle on the left switches to a red circle on the right at `t = 2`.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":16,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"animateB 4 (switcher (always (fill blue (circle (80, 150) 30))) (eventFromList [(2, always (fill red (circle (220, 150) 30)))]))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":17,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"This `Event` and `Behavior` implementation is a small teaching model rather than\na production push-based engine, but it covers the usual combinators: `merge`,\n`filterE`, `stepper`, `snapshot`, and `tag`.\n\n## 5. Widgets\n\nYou can also drive values from UI controls. Calling `display` on a `slider`\nrenders the control in the cell output.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":18,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"display (slider \"size\" 50 10 120)","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":19,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"Using `mkWidget` binds the widget's current value so downstream code re-runs\nwhenever you move it. Here the slider controls the radius of a circle.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":20,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"mkWidget (slider \"size\" 50 10 120) >>= \\s -> display (fill purple (circle (150, 150) (fromIntegral s)))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":21,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"`dropdown`, `checkbox`, `textInput`, and `button` work the same way.\n\n## 6. Plotting data\n\n`lineChart` plots a list of `(x, y)` pairs directly as SVG.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":22,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"-- display (lineChart defaultCanvas (occurrencesOf (scanlE (+) 0 (eventFromList (zip [1, 2, 3, 4, 5, 6] [3, 1, 4, 1, 5, 9])))))\ndisplay (lineChart (zip [1, 2, 3, 4, 5, 6] [3, 1, 4, 1, 5, 9]))","cellOutputs":[],"cellError":null,"cellDirty":false}]},
  "reactive-basics.md": {"nbTitle":"reactive-basics.md","nbCells":[{"cellId":1,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"# Reactive basics\n\nChange `n` below and run the cell. Any cell that depends on `n` will re-run automatically.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":2,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"n = 10 :: Int","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":3,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"fibs = 0 : 1 : zipWith (+) fibs (tail fibs)\ntake n fibs","cellOutputs":[],"cellError":null,"cellDirty":false}]},
  "best-football.striker.md": {"nbTitle":"best-football.striker.md","nbCells":[{"cellId":1,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"# Comparing top-5 league attackers by z-score\n\nThis notebook looks at goals + assists per 90 minutes for attackers across\nEurope's top-5 leagues (2018-19 season) and computes how many standard\ndeviations each player sits above the mean.\n\n## Loading the data","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":2,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"-- cabal: build-depends: dataframe-mhs, granite, text\n\nimport Data.List (isInfixOf)\nimport qualified Data.Text as T\nimport qualified DataFrame as D\nimport DataFrame ((.>=.), (|>))\nimport qualified DataFrame.Column as C\nimport qualified Granite.Svg as G\n\ndf <- D.readCsv \"top5_attackers.csv\"\n\ngetDbls nm frame = maybe [] id (lookup nm (D.columns frame) >>= C.columnToDoubles)\n\ngetStrs nm frame = maybe [] (map snd . C.columnToDisplayPairs) (lookup nm (D.columns frame))\n\ncomputeZ minM =\n  let q = df |> D.filter (D.double \"minutes_90s\" .>=. D.lit (fromIntegral minM))\n      ga = getDbls \"goals_assists_per90\" q\n      n = fromIntegral (length ga) :: Double\n      mu = if n > 0 then sum ga / n else 0\n      sd = if n > 1 then sqrt (sum [ (x - mu) ^ (2 :: Int) | x <- ga ] / (n - 1)) else 1\n      wz = q |> D.derive \"z\" ((D.double \"goals_assists_per90\" - D.lit mu) / D.lit sd)\n   in (q, ga, mu, sd, wz)\n\nD.dimensions df","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":3,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"First 5 rows:","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":4,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"md (D.toMarkdown' (df |> D.select [\"player\", \"team\", \"minutes_90s\", \"goals_assists_per90\"] |> D.take 5))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":5,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"## Filtering by minutes played\n\nPer-90 stats get noisy for players with only a handful of appearances. Use the\nslider to set a minimum number of full 90-minute matches and recompute the\nsample mean, standard deviation, and leaderboard.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":6,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"do\n  minMatches <- mkWidget (slider \"min_matches\" (10 :: Int) 1 25)\n  let (q, _, mu, sd, _) = computeZ minMatches\n  let r3 x = fromIntegral (round (x * 1000) :: Int) / 1000 :: Double\n  display $ md (\"Qualified attackers (>= **\" ++ show minMatches ++ \"** full matches): **\" ++ show (fst (D.dimensions q)) ++ \"**  |  **Average G+A/90:** \" ++ show (r3 mu) ++ \"  |  **Std Dev:** \" ++ show (r3 sd))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":7,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"## Top 10 by z-score","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":8,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"do\n  minMatches <- widgetRead \"min_matches\" (10 :: Int)\n  let (_, _, _, _, withZ) = computeZ minMatches\n  let leaders = withZ |> D.sortBy [D.Desc (D.double \"z\")] |> D.take 10\n  display $ md (D.toMarkdown' (leaders |> D.select [\"player\", \"team\", \"goals_assists_per90\", \"z\"]))","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":9,"cellType":"ProseCell","cellLang":"Haskell","cellSource":"## Distribution\n\n`Granite.Svg.gauss` plots the distribution in standard deviations and marks a\nfew well-known attackers along the curve.","cellOutputs":[],"cellError":null,"cellDirty":false},{"cellId":10,"cellType":"CodeCell","cellLang":"Haskell","cellSource":"do\n  minMatches <- widgetRead \"min_matches\" (10 :: Int)\n  let (_, ga90, _, _, withZ) = computeZ minMatches\n  let marquee = [\"Messi\", \"Ronaldo\", \"Mbappé\", \"Neymar\", \"Lewandowski\", \"Salah\"]\n  let isMarquee p = any (`isInfixOf` p) marquee\n  let sorted = withZ |> D.sortBy [D.Desc (D.double \"z\")]\n  let markers = [ (T.pack nm, v) | (nm, v) <- zip (getStrs \"player\" sorted) (getDbls \"goals_assists_per90\" sorted), isMarquee nm ]\n  display $ svg (T.unpack (G.gauss ga90 markers G.defPlot))","cellOutputs":[],"cellError":null,"cellDirty":false}]},
};

const WASM_SNIPPET_EXAMPLES = [
  { exCategory: "DataFrame", exTitle: "Preview rows", exDesc: "Show first 5 rows as Markdown", exCode: "md (D.toMarkdown' (D.take 5 df))" },
  { exCategory: "DataFrame", exTitle: "Group & aggregate", exDesc: "Mean petal size by species", exCode: "md (D.toMarkdown' (df |> D.groupBy [\"variety\"] |> D.aggregate [\"avg_petal_length\" .= F.mean (D.double \"petal.length\")]))" },
  { exCategory: "FRP & Animation", exTitle: "Bouncing circle", exDesc: "Animate a sine-wave circle", exCode: "animate 3 (\\t -> fill blue (circle (150, 150 + 80 * sin t) 30))" },
  { exCategory: "Widgets", exTitle: "Lasso scatter", exDesc: "Interactive point selection", exCode: "mkWidget (scatterSelect \"pts\" [(1,2),(3,4),(2,5)])" },
  { exCategory: "Charts", exTitle: "Line chart", exDesc: "Plot (x, y) series", exCode: "display (lineChart (zip [1, 2, 3, 4, 5, 6] [3, 1, 4, 1, 5, 9]))" },
];

const WasmNbState = {
  notebook: JSON.parse(JSON.stringify(WASM_EXAMPLES["iris-wasm.md"])),
  nextId: 100, mode: "reactive", sseListeners: new Set(), busy: false, pendingRoots: new Set(),
  slugLoaded: false,
};
function wasmParseMarkdown(title, mdText) {
  const lines = String(mdText || "").replace(/\r\n/g, "\n").split("\n");
  const cells = [];
  let nextId = 1;
  let proseBuf = [];
  const flushProse = () => {
    const text = proseBuf.join("\n").trim();
    proseBuf = [];
    if (text) {
      cells.push({
        cellId: nextId++,
        cellType: "ProseCell",
        cellLang: "Haskell",
        cellSource: text,
        cellOutputs: [],
        cellError: null,
        cellDirty: false,
      });
    }
  };
  const langMap = { haskell: "Haskell", hs: "Haskell", python: "Python", py: "Python", lean: "Lean", lean4: "Lean" };
  let i = 0;
  while (i < lines.length) {
    const line = lines[i];
    const trimmed = line.trim();
    if (/^<!--\s*sabela:cell\s*-->$/.test(trimmed)) {
      flushProse();
      i++;
      continue;
    }
    if (/^<!--\s*scripths:.*-->$/.test(trimmed)) {
      i++;
      continue;
    }
    const fence = line.match(/^```([A-Za-z0-9_-]*)\s*$/);
    if (fence) {
      flushProse();
      const langKey = (fence[1] || "").toLowerCase();
      const cellLang = langMap[langKey] || "Haskell";
      const codeLines = [];
      i++;
      while (i < lines.length && !/^```\s*$/.test(lines[i])) {
        codeLines.push(lines[i]);
        i++;
      }
      if (i < lines.length) i++;
      const cell = {
        cellId: nextId++,
        cellType: "CodeCell",
        cellLang,
        cellSource: codeLines.join("\n"),
        cellOutputs: [],
        cellError: null,
        cellDirty: false,
      };
      // Consume any saved blockquote output blocks immediately following the code cell.
      let j = i;
      while (j < lines.length && lines[j].trim() === "") j++;
      while (j < lines.length && lines[j].startsWith(">")) {
        const qLines = [];
        while (j < lines.length && lines[j].startsWith(">")) {
          const rest = lines[j].slice(1);
          qLines.push(rest.startsWith(" ") ? rest.slice(1) : rest);
          j++;
        }
        let mime = "text/plain";
        const bodyLines = [];
        for (const ql of qLines) {
          const mm = ql.trim().match(/^<!--\s*(?:scripths:mime\s+|MIME:)([^\s>]+)\s*-->$/);
          if (mm) {
            if (bodyLines.length) {
              cell.cellOutputs.push({ oiMime: mime, oiOutput: bodyLines.join("\n") });
              bodyLines.length = 0;
            }
            mime = mm[1];
          } else {
            bodyLines.push(ql);
          }
        }
        if (bodyLines.length) {
          cell.cellOutputs.push({ oiMime: mime, oiOutput: bodyLines.join("\n") });
        }
        i = j;
        while (j < lines.length && lines[j].trim() === "") j++;
      }
      cells.push(cell);
      continue;
    }
    proseBuf.push(line);
    i++;
  }
  flushProse();
  return { nbTitle: title || "notebook.md", nbCells: cells };
}
function wasmEmitSSE(ev) {
  const payload = JSON.stringify(ev);
  for (const es of WasmNbState.sseListeners) {
    if (typeof es.onmessage === "function") { try { es.onmessage({ data: payload }); } catch (_e) {} }
  }
}
function wasmCloneNb() { return JSON.parse(JSON.stringify(WasmNbState.notebook)); }
function wasmCodeCells() { return WasmNbState.notebook.nbCells.filter((c) => c.cellType === "CodeCell"); }
function wasmFindCell(id) { return WasmNbState.notebook.nbCells.find((c) => c.cellId === id) || null; }

# Two ways to reach Python: the bridge and inline-python

Sabela already lets a notebook mix Haskell and Python. A Python cell runs in its
own interpreter, and values move between the languages over a string bridge
(`exportBridge` on one side, `_bridge_name` on the other).

[inline-python](https://hackage.haskell.org/package/inline-python) takes the
opposite approach. It links the Python interpreter into the Haskell process and
lets you write Python as a quasiquote inside a Haskell expression. Values are
converted by type class instead of by parsing strings.

This notebook does the same handful of jobs both ways, so the differences show up
in the code rather than in a feature list. Each section has a **bridge** half and
an **inline-python** half.

You need `python3` on the path for the bridge, and the Python development files
(`python3-dev` on Debian and Ubuntu, so that `pkg-config python3-embed` resolves)
for inline-python.

## Setup

The bridge needs no setup: a cell whose language is **py** is a Python cell.

inline-python is an ordinary Haskell dependency. Declaring it is enough: Sabela
turns on `QuasiQuotes` and starts the embedded interpreter for any notebook that
asks for the package.

```haskell
-- cabal: build-depends: inline-python, containers, unix, time
import Python.Inline
import Python.Inline.QQ
import qualified Data.Map as Map
```

One thing to know is layout. Sabela splits a cell into statements wherever a
line starts in column 0, so Python inside a multi-line quasiquote has to be
indented. inline-python strips the common indentation as long as the first line
of the quote is empty.

## 1. Send a list, get a number back

The job: Haskell owns a list of readings, Python computes their mean and standard
deviation with the `statistics` module, and Haskell uses the result.

### Bridge

Three cells and two hand-written encodings. Haskell prints the list with `show`,
Python parses that text, and the answer comes back as JSON text that Haskell has
to parse again.

```haskell
let readings = [12.5, 14.1, 9.8, 15.2, 13.3, 11.7] :: [Double]
exportBridge "readings" (show readings)
```

```python
import ast, json, statistics

readings = ast.literal_eval(_bridge_readings)
exportBridge("stats", json.dumps([statistics.mean(readings), statistics.stdev(readings)]))
```

```haskell
let (bridgeMean, bridgeSd) = case read _bridge_stats :: [Double] of
      [m, s] -> (m, s)
      other -> error ("unexpected shape: " ++ show other)
putStrLn ("mean " ++ show bridgeMean ++ ", sd " ++ show bridgeSd)
```

The Haskell side only parses because a JSON list of numbers happens to look like
a Haskell list. Anything richer needs a JSON library on the Haskell side too.

### inline-python

One cell. A Haskell variable is captured by writing its name with an `_hs`
suffix, and `fromPy'` converts the result to the type you ask for.

```haskell
(inlineMean, inlineSd) <- runPy $ do
  [pymain|
    import statistics
    |]
  fromPy' @(Double, Double)
    =<< [pye| (statistics.mean(readings_hs), statistics.stdev(readings_hs)) |]

putStrLn ("mean " ++ show inlineMean ++ ", sd " ++ show inlineSd)
```

`readings` is the same Haskell list as in the bridge half. Nothing was printed or
parsed; the list became a Python `list` of `float` and the tuple came back as a
Haskell `(Double, Double)`.

## 2. Structured data

The job: send a table of scores keyed by name, get back the people above average.

### Bridge

Strings only, so structure means JSON on both sides.

```haskell
-- cabal: build-depends: aeson, bytestring
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as BL

let scores = Map.fromList [("Tariro", 82), ("Farai", 67), ("Chipo", 91), ("Kuda", 74)] :: Map.Map String Int
exportBridge "scores" (BL.unpack (Aeson.encode scores))
```

```python
scores = json.loads(_bridge_scores)
avg = sum(scores.values()) / len(scores)
exportBridge("above", json.dumps(sorted(n for n, s in scores.items() if s > avg)))
```

```haskell
let bridgeAbove = Aeson.decode (BL.pack _bridge_above) :: Maybe [String]
print bridgeAbove
```

The decode returns a `Maybe`, because from Haskell's point of view the string
could contain anything.

### inline-python

`Map` has `ToPy` and `FromPy` instances, as do lists, tuples, `Maybe`, `Text`,
`ByteString`, `Set` and `Vector`. The map arrives in Python as a `dict`.

```haskell
inlineAbove <- runPy $ fromPy' @[String] =<< [pyf|
    scores = scores_hs
    avg = sum(scores.values()) / len(scores)
    return sorted(n for n, s in scores.items() if s > avg)
    |]
print inlineAbove
```

`pyf` treats the quote as a function body, so a multi-line computation can
`return` a value. `pye` is for a single expression and `pymain` for statements
that should leave their variables in Python's `__main__`.

## 3. Calling Haskell from Python

The job: Python drives a loop, but the function it applies is written in Haskell.

### Bridge

There is no way to do this. The bridge moves finished values between two
processes; a function is not a value it can carry. The closest you can get is to
compute every result in Haskell first and ship the table across.

```haskell
collatzSteps :: Int -> Int
collatzSteps = go 0
  where
    go acc 1 = acc
    go acc n = go (acc + 1) (if even n then n `div` 2 else 3 * n + 1)

exportBridge "collatz" (show [(n, collatzSteps n) | n <- [1 .. 30 :: Int]])
```

```python
table = dict(ast.literal_eval(_bridge_collatz))
longest = max(table, key=table.get)
print("longest chain under 31 starts at", longest, "with", table[longest], "steps")
```

That works only because the inputs were known in advance.

### inline-python

A Haskell function of type `a -> Py b` has a `ToPy` instance, so it can be
captured like any other value and Python calls it directly.

```haskell
collatzPy :: Int -> Py Int
collatzPy = pure . collatzSteps

(start, steps) <- runPy $ fromPy' @(Int, Int) =<< [pyf|
    longest = max(range(1, 31), key=collatzPy_hs)
    return (longest, collatzPy_hs(longest))
    |]
putStrLn ("longest chain under 31 starts at " ++ show start ++ " with " ++ show steps ++ " steps")
```

Python chose which inputs to ask about, and each call ran the compiled Haskell
function.

## 4. When Python fails

The job: divide by zero in Python and see what the Haskell side learns.

### Bridge

The error belongs to the Python cell. It shows there as a traceback, the export
never happens, and a Haskell cell that reads the value has nothing to read. The
cell below catches its own error so the notebook keeps running.

```python
try:
    exportBridge("ratio", str(1 / 0))
except ZeroDivisionError as e:
    print("Python cell failed:", e)
```

### inline-python

A Python exception becomes a Haskell exception of type `PyError`, which can be
caught and inspected like any other.

```haskell
import Control.Exception (try)

outcome <- try (runPy (fromPy' @Double =<< [pye| 1 / 0 |])) :: IO (Either PyError Double)
case outcome of
  Left err -> putStrLn ("caught in Haskell: " ++ take 120 (show err))
  Right v -> print v
```

A value of the wrong type is a separate, also recoverable, case.
`fromPyEither` reports it without throwing.

```haskell
wrong <- runPy (fromPyEither @Int =<< [pye| "forty-two" |])
print wrong
```

Python syntax is also checked earlier. A quasiquote that does not parse is
rejected when the cell is compiled, before any Python runs.

## 5. Are they the same Python?

No, and this matters when you mix the two. The bridge's Python cells run in a
subprocess that Sabela starts. inline-python runs inside the Haskell kernel's own
process. They share no variables and can even be different Python versions.

```python
import os, sys
session_marker = "set in a Python cell"
print("Python cell   pid", os.getpid(), "version", sys.version.split()[0])
```

```haskell
import System.Posix.Process (getProcessID)

hsPid <- getProcessID
(pyPid, pyVersion, seesMarker) <- runPy $ fromPy' @(Int, String, Bool) =<< [pyf|
    import os, sys
    return (os.getpid(), sys.version.split()[0], "session_marker" in globals())
    |]
putStrLn ("inline-python pid " ++ show pyPid ++ " version " ++ pyVersion)
putStrLn ("Haskell kernel pid " ++ show hsPid)
putStrLn ("sees the Python cell's variable: " ++ show seesMarker)
```

The inline interpreter's pid is the Haskell kernel's pid, and the variable set in
the Python cell is not visible to it.

Two practical consequences follow.

**Packages.** A Python cell can declare `# pip: numpy` and Sabela installs it into
a private virtual environment. inline-python uses the Python it was linked
against when it was built, normally the system one, and that interpreter's own
`site-packages`. To give it a virtual environment, start Sabela with
`PYTHONPATH` pointing at the venv's `site-packages`, or call
`site.addsitedir("/absolute/path/to/site-packages")` in a `pymain` quote. The
venv must come from the same Python version. The README has the steps.

**Printing.** `print` works in both: in a Python cell it is the cell's output,
and inside a quasiquote it is written to the Haskell cell's output.

## 6. Rich output

The job: draw a small chart in Python and show it in the notebook.

### Bridge

Python cells have the same `displaySvg`, `displayHtml` and `displayImage` helpers
as Haskell cells, so the picture is displayed where it is made.

```python
def bars(values, colour):
    w = 36
    rects = "".join(
        f'<rect x="{i * (w + 6)}" y="{100 - v * 5:.1f}" width="{w}" height="{v * 5:.1f}" fill="{colour}"/>'
        for i, v in enumerate(values)
    )
    return f'<svg xmlns="http://www.w3.org/2000/svg" width="{len(values) * (w + 6)}" height="100">{rects}</svg>'

displaySvg(bars(readings, "#6083b0"))
```

### inline-python

Python builds the picture, Haskell receives it as a `String` and displays it. The
function defined in the Python cell above is not available here, so it is defined
again in the inline interpreter.

```haskell
svg <- runPy $ fromPy' @String =<< [pyf|
    w = 36
    rects = "".join(
        f'<rect x="{i * (w + 6)}" y="{100 - v * 5:.1f}" width="{w}" height="{v * 5:.1f}" fill="#c2674a"/>'
        for i, v in enumerate(readings_hs)
    )
    return f'<svg xmlns="http://www.w3.org/2000/svg" width="{len(readings_hs) * (w + 6)}" height="100">{rects}</svg>'
    |]
displaySvg svg
```

## 7. What a crossing costs

On the bridge a crossing is a cell boundary: the value is printed, stored by
Sabela, and pasted into the other session as a string literal before its next
cell runs. That is not something a cell can time from the inside, but it is
proportional to the printed size and it happens once per run.

inline-python converts in memory, and the conversion is a full copy each way.
This cell times a round trip of 200,000 doubles.

```haskell
import Data.Time.Clock (diffUTCTime, getCurrentTime)

let big = [0, 0.5 .. 99999.5] :: [Double]
t0 <- length big `seq` getCurrentTime
total <- runPy (fromPy' @Double =<< [pye| sum(big_hs) |])
t1 <- getCurrentTime
back <- runPy (fromPy' @[Double] =<< [pye| [x * 2 for x in big_hs] |])
t2 <- length back `seq` getCurrentTime

putStrLn ("send " ++ show (length big) ++ " doubles and sum them: " ++ show (diffUTCTime t1 t0))
putStrLn ("send them and get a doubled list back:   " ++ show (diffUTCTime t2 t1))
putStrLn ("sum = " ++ show total)
```

## Summary

| | Sabela bridge | inline-python |
|---|---|---|
| Where Python runs | separate subprocess | inside the Haskell kernel |
| Python code lives in | Python cells, with Python highlighting | quasiquotes in Haskell cells |
| What crosses | strings, parsed by hand | typed values via `ToPy` / `FromPy` |
| Crossing happens | between cells | inside an expression |
| Python calls Haskell | no | yes, functions are values |
| Python errors | shown in the Python cell | catchable `PyError` in Haskell |
| Python syntax errors | when the cell runs | when the cell compiles |
| Packages | `# pip:` lines, private venv | the linked interpreter's environment |
| Rich output | `display*` helpers in Python | return data, display from Haskell |
| Setup | `python3` on the path | Python headers, a build of inline-python |
| A Python crash | loses the Python session | takes the Haskell kernel with it |

The bridge suits notebooks where Python is a neighbour: a plotting section, a
model fitted with scikit-learn, a few values handed over at clear points. It
keeps Python code readable as Python and keeps the two runtimes isolated.

inline-python suits notebooks where Python is a library: many small calls, typed
results used straight away in Haskell, or Python code that needs to call back
into Haskell. The price is a heavier build and a shared process.

Nothing stops a notebook from using both, as this one does. Just remember they
are two separate interpreters.

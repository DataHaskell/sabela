// Generates the unified MicroHs WASM prelude directory directly from the
// canonical GHC sources (`sabela-notebook/src/`, `prelude/input_layout.hs`,
// `static/src/widgets/*.js`) so GHC and WASM never drift.

import { mkdirSync, readdirSync, readFileSync, statSync, writeFileSync } from 'node:fs';
import { dirname, join, relative, resolve } from 'node:path';

const DATA_MAP_STRICT_SHIM = `module Data.Map.Strict (
    Map, empty, singleton, insert, lookup, fromList, toList, toAscList,
) where
import Prelude hiding (lookup)

newtype Map k v = Map [(k, v)] deriving (Eq, Show)

empty :: Map k v
empty = Map []

singleton :: k -> v -> Map k v
singleton k v = Map [(k, v)]

insert :: Ord k => k -> v -> Map k v -> Map k v
insert k v (Map xs) = Map (go xs)
  where
    go [] = [(k, v)]
    go ((k', v') : rest)
      | k == k' = (k, v) : rest
      | k < k' = (k, v) : (k', v') : rest
      | otherwise = (k', v') : go rest

lookup :: Ord k => k -> Map k v -> Maybe v
lookup _ (Map []) = Nothing
lookup k (Map ((k', v) : rest))
  | k == k' = Just v
  | k < k' = Nothing
  | otherwise = lookup k (Map rest)

fromList :: Ord k => [(k, v)] -> Map k v
fromList = foldl (\\m (k, v) -> insert k v m) empty

toList :: Map k v -> [(k, v)]
toList (Map xs) = xs

toAscList :: Map k v -> [(k, v)]
toAscList (Map xs) = xs
`;

function hsStrLit(s) {
  let out = '"';
  for (let i = 0; i < s.length; i++) {
    const c = s.charCodeAt(i);
    if (c === 92) out += '\\\\';
    else if (c === 34) out += '\\"';
    else if (c === 10) out += '\\n';
    else if (c === 13) out += '\\r';
    else if (c === 9) out += '\\t';
    else if (c < 32 || c >= 127) out += '\\' + c + '\\&';
    else out += s[i];
  }
  return out + '"';
}

function hsStr(s) {
  // Chunk large JS/CSS payloads so MicroHs's lexer never hits a huge single literal.
  const CHUNK = 1500;
  if (s.length <= CHUNK) return hsStrLit(s);
  const parts = [];
  for (let i = 0; i < s.length; i += CHUNK) parts.push(hsStrLit(s.slice(i, i + CHUNK)));
  return 'SabelaBase.concat [\n    ' + parts.join('\n  , ') + '\n  ]';
}

function readWidgetsJs(names) {
  return names.map((n) => readFileSync(resolve('static/src/widgets', n), 'utf8')).join('\n');
}

function walkHs(dir, acc = []) {
  for (const entry of readdirSync(dir)) {
    if (entry.startsWith('.')) continue;
    const full = join(dir, entry);
    if (statSync(full).isDirectory()) walkHs(full, acc);
    else if (entry.endsWith('.hs')) acc.push(full);
  }
  return acc;
}

export function generateUnifiedPrelude(workDir, preprocessMhsCpp) {
  const mods = [];
  const writeMod = (rel, content) => {
    const dest = join(workDir, rel);
    mkdirSync(dirname(dest), { recursive: true });
    writeFileSync(dest, content);
    mods.push(rel.replace(/\.hs$/, '').replace(/\//g, '.'));
  };

  // 1. Minimal Data.Map.Strict shim for sabela-notebook Markup/AnyWidget.
  writeMod('Data/Map/Strict.hs', DATA_MAP_STRICT_SHIM);

  // 2. Copy all pure sabela-notebook modules verbatim (excluding TH Quote, Cache, Check).
  const nbRoot = resolve('sabela-notebook/src');
  const skipPrefixes = ['Sabela/Notebook/Quote', 'Sabela/Notebook/Cache.hs', 'Sabela/Notebook/Check.hs'];
  for (const abs of walkHs(nbRoot)) {
    const rel = relative(nbRoot, abs).replace(/\\/g, '/');
    if (rel === 'Sabela/Notebook.hs') continue;
    if (skipPrefixes.some((p) => rel.startsWith(p))) continue;
    writeMod(rel, preprocessMhsCpp(readFileSync(abs, 'utf8')));
  }

  // 3. Sabela.Display (from 02b-display.js + Display instances for sabela-notebook types).
  const displayJs = readFileSync(resolve('static/src/wasm-run/js/02b-display.js'), 'utf8');
  const { SABELA_DISPLAY_HS } = new Function(`${displayJs}\nreturn { SABELA_DISPLAY_HS };`)();
  const displayExtra = `
import qualified Sabela.Notebook.Picture as SabelaPicture
import qualified Sabela.Notebook.Markup as SabelaMarkup

instance Display SabelaPicture.Picture where
    display p = display (svg (SabelaMarkup.unSvg (SabelaPicture.renderSvg SabelaPicture.defaultCanvas p)))

instance Display SabelaMarkup.Svg where
    display v = display (svg (SabelaMarkup.unSvg v))

instance Display SabelaMarkup.Html where
    display v = display (html (SabelaMarkup.unHtml v))
`;
  writeMod('Sabela/Display.hs', SABELA_DISPLAY_HS + '\n' + displayExtra);

  // 4. Sabela.Widgets: single source of truth from prelude/input_layout.hs +
  //    static/src/widgets/*.js + Sabela.Notebook.{Widget,AnyWidget}.
  const widgetsJs = readWidgetsJs(['sabela-widgets.js']);
  const anyWidgetJs = readWidgetsJs(['sabela-anywidget.js']);
  const gridJs = readWidgetsJs([
    'grid-model.js',
    'grid-edit-model.js',
    'grid-view.js',
    'grid-query.js',
    'grid-drawer.js',
    'grid-edit.js',
    'grid-pager.js',
    'grid-explore.js',
    'grid-body.js',
  ]);
  const scatterJs = readWidgetsJs(['scatter-view.js', 'scatter-draw.js', 'scatter.js', 'scatter-mount.js']);
  const layoutHs = readFileSync(resolve('prelude/input_layout.hs'), 'utf8');
  const gridEditHs = readFileSync(resolve('prelude/grid_edit.hs'), 'utf8');
  const gridJsonParser = gridEditHs.slice(gridEditHs.indexOf('_sgSkipWs ::'));

  const sabelaWidgetsHs = `module Sabela.Widgets (
    Widget (..), Input,
    showWidget, mkWidget, currentValue, constWidget,
    widgetGet, widgetRead, htmlWidget,
    slider, dropdown, checkbox, textInput, button,
    labeled, hstack, vstack, grid, panel, collapsible, collapsibleOpen,
    tab, tabs, form, widgetList, inputList, heading, caption, divider,
    buildWidget, buildAnyWidget, anyWidget, editTable,
    ScatterOpts (..), defScatter, scatterSelect, scatterSelectWith,
    _sabelaWidgetRef, _sabelaCellIdRef
) where

import qualified Control.Applicative as SabelaBase
import qualified Control.Monad as SabelaBase
import qualified Data.Bool as SabelaBase
import qualified Data.Char as SabelaBase
import qualified Data.Eq as SabelaBase
import qualified Data.Function as SabelaBase
import qualified Data.Functor as SabelaBase
import qualified Data.Int as SabelaBase
import qualified Data.List as SabelaBase
import qualified Data.Maybe as SabelaBase
import qualified Data.Ord as SabelaBase
import qualified Data.Traversable as SabelaBase
import qualified Data.Tuple as SabelaBase
import qualified Data.IORef as SabelaIORef
import qualified System.IO as SabelaBase
import qualified System.IO.Unsafe as SabelaUnsafe
import qualified Text.Read as SabelaBase
import qualified Text.Show as SabelaBase
import qualified Prelude as SabelaBase
import Prelude
import qualified Sabela.Display as SabelaDisp
import qualified Sabela.Notebook.AnyWidget as SabelaAnyWidget
import qualified Sabela.Notebook.Markup as SabelaMarkup
import qualified Sabela.Notebook.Widget as SabelaWidget

data Widget a = Widget
    { widgetValue :: IO a
    , widgetHtml :: IO String
    , widgetSlots :: [String]
    }

type Input = Widget

instance SabelaBase.Functor Widget where
    fmap f w = w { widgetValue = fmap f (widgetValue w) }

instance SabelaBase.Applicative Widget where
    pure x = Widget { widgetValue = pure x, widgetHtml = pure "", widgetSlots = [] }
    wf <*> wa = Widget
        { widgetValue = widgetValue wf <*> widgetValue wa
        , widgetHtml = widgetHtml wf >>= \\h1 -> widgetHtml wa >>= \\h2 -> pure (h1 ++ h2)
        , widgetSlots = widgetSlots wf ++ widgetSlots wa
        }

instance SabelaDisp.Display (Widget a) where
    display = showWidget

_sabelaWidgetRef :: SabelaIORef.IORef [(String, String)]
_sabelaWidgetRef = SabelaUnsafe.unsafePerformIO (SabelaIORef.newIORef [])

_sabelaCellIdRef :: SabelaIORef.IORef String
_sabelaCellIdRef = SabelaUnsafe.unsafePerformIO (SabelaIORef.newIORef "0")

_sabelaRowCap :: Int
_sabelaRowCap = 10000

_sabelaHtmlAttr :: String -> String
_sabelaHtmlAttr = SabelaBase.concatMap esc
  where
    esc '&' = "&amp;"
    esc '"' = "&quot;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc c = [c]

_sabelaWidgetsJs :: String
_sabelaWidgetsJs = ${hsStr(widgetsJs)}

_sabelaAnyWidgetJs :: String
_sabelaAnyWidgetJs = ${hsStr(anyWidgetJs)}

_sabelaGridJs :: String
_sabelaGridJs = ${hsStr(gridJs)}

_sabelaScatterJs :: String
_sabelaScatterJs = ${hsStr(scatterJs)}

widgetGet :: String -> IO (Maybe String)
widgetGet name = fmap (SabelaBase.lookup name) (SabelaIORef.readIORef _sabelaWidgetRef)

_sabelaUnwrapValueJson :: String -> Maybe String
_sabelaUnwrapValueJson raw = case SabelaBase.dropWhile (== ' ') raw of
    ('{':rest) -> case SabelaBase.dropWhile (== ' ') rest of
        ('"':'v':'a':'l':'u':'e':'"':afterKey) -> case SabelaBase.dropWhile (== ' ') afterKey of
            (':':afterColon) ->
                let trimmed = SabelaBase.reverse (SabelaBase.dropWhile (== ' ') (SabelaBase.reverse afterColon))
                 in case SabelaBase.reverse trimmed of
                        ('}':revVal) -> Just (SabelaBase.reverse (SabelaBase.dropWhile (== ' ') revVal))
                        _ -> Nothing
            _ -> Nothing
        _ -> Nothing
    _ -> Nothing

widgetRead :: Read a => String -> a -> IO a
widgetRead name def = widgetGet name >>= \\mv -> pure (case mv of
    Nothing -> def
    Just s -> case reads s of
        [(v, "")] -> v
        _ -> case _sabelaUnwrapValueJson s of
            Just inner -> case reads inner of { [(v, "")] -> v; _ -> def }
            Nothing -> def)

showWidget :: Widget a -> IO ()
showWidget w = widgetHtml w >>= SabelaDisp.display . SabelaDisp.html

mkWidget :: Widget a -> IO a
mkWidget w = showWidget w >> widgetValue w

currentValue :: Widget a -> IO a
currentValue = widgetValue

constWidget :: a -> Widget a
constWidget x = Widget { widgetValue = pure x, widgetHtml = pure "", widgetSlots = [] }

_sabelaWidgetElId :: String -> String -> String
_sabelaWidgetElId cid name = "sw_" ++ cid ++ "_" ++ name

_sabelaWidgetBlock :: String -> String -> String
_sabelaWidgetBlock elId call = "<div id='" ++ elId ++ "'></div><script>" ++ _sabelaWidgetsJs ++ "\\n" ++ call ++ "</script>"

_sabelaWidgetSlots :: IO (String, [(String, String)])
_sabelaWidgetSlots = SabelaIORef.readIORef _sabelaCellIdRef >>= \\cid -> SabelaIORef.readIORef _sabelaWidgetRef >>= \\slots -> pure (cid, slots)

htmlWidget :: String -> (String -> String -> [(String, String)] -> (String, a)) -> Widget a
htmlWidget name build = Widget
    { widgetValue = _sabelaWidgetSlots >>= \\(cid, slots) -> pure (SabelaBase.snd (build name cid slots))
    , widgetHtml = _sabelaWidgetSlots >>= \\(cid, slots) -> pure (SabelaBase.fst (build name cid slots))
    , widgetSlots = [name]
    }

slider :: (Show a, Read a, Integral a) => String -> a -> a -> a -> Widget a
slider name def lo hi = Widget
    { widgetValue = widgetRead name def
    , widgetHtml = widgetRead name def >>= \\val -> SabelaIORef.readIORef _sabelaCellIdRef >>= \\cid ->
        let elId = _sabelaWidgetElId cid name
         in pure (_sabelaWidgetBlock elId ("sabelaSlider({elId:" ++ show elId ++ ",cid:" ++ cid ++ ",name:" ++ show name ++ ",min:" ++ show lo ++ ",max:" ++ show hi ++ ",value:" ++ show val ++ "});"))
    , widgetSlots = [name]
    }

dropdown :: String -> [String] -> String -> Widget String
dropdown name opts def = Widget
    { widgetValue = fmap (SabelaBase.maybe def SabelaBase.id) (widgetGet name)
    , widgetHtml = fmap (SabelaBase.maybe def SabelaBase.id) (widgetGet name) >>= \\val -> SabelaIORef.readIORef _sabelaCellIdRef >>= \\cid ->
        let elId = _sabelaWidgetElId cid name
         in pure (_sabelaWidgetBlock elId ("sabelaDropdown({elId:" ++ show elId ++ ",cid:" ++ cid ++ ",name:" ++ show name ++ ",options:" ++ show opts ++ ",value:" ++ show val ++ "});"))
    , widgetSlots = [name]
    }

checkbox :: String -> Bool -> Widget Bool
checkbox name def = Widget
    { widgetValue = fmap (\\mv -> case mv of { Just "true" -> True; Just "false" -> False; _ -> def }) (widgetGet name)
    , widgetHtml = fmap (\\mv -> case mv of { Just "true" -> True; Just "false" -> False; _ -> def }) (widgetGet name) >>= \\val -> SabelaIORef.readIORef _sabelaCellIdRef >>= \\cid ->
        let elId = _sabelaWidgetElId cid name
         in pure (_sabelaWidgetBlock elId ("sabelaCheckbox({elId:" ++ show elId ++ ",cid:" ++ cid ++ ",name:" ++ show name ++ ",checked:" ++ (if val then "true" else "false") ++ "});"))
    , widgetSlots = [name]
    }

textInput :: String -> String -> Widget String
textInput name def = Widget
    { widgetValue = fmap (SabelaBase.maybe def SabelaBase.id) (widgetGet name)
    , widgetHtml = fmap (SabelaBase.maybe def SabelaBase.id) (widgetGet name) >>= \\val -> SabelaIORef.readIORef _sabelaCellIdRef >>= \\cid ->
        let elId = _sabelaWidgetElId cid name
         in pure (_sabelaWidgetBlock elId ("sabelaTextInput({elId:" ++ show elId ++ ",cid:" ++ cid ++ ",name:" ++ show name ++ ",value:" ++ show val ++ "});"))
    , widgetSlots = [name]
    }

button :: String -> String -> Widget (Maybe ())
button label name = Widget
    { widgetValue = fmap (\\mv -> case mv of { Just "clicked" -> Just (); _ -> Nothing }) (widgetGet name)
    , widgetHtml = SabelaIORef.readIORef _sabelaCellIdRef >>= \\cid ->
        let elId = _sabelaWidgetElId cid name
         in pure (_sabelaWidgetBlock elId ("sabelaButton({elId:" ++ show elId ++ ",cid:" ++ cid ++ ",name:" ++ show name ++ ",label:" ++ show label ++ "});"))
    , widgetSlots = [name]
    }

buildWidget :: String -> SabelaWidget.WidgetBuilder a -> Widget a
buildWidget name prog = htmlWidget name (SabelaWidget.renderWidget prog)

buildAnyWidget :: SabelaAnyWidget.WidgetCodec a => SabelaAnyWidget.AnyWidgetBuilder a -> Widget a
buildAnyWidget b = htmlWidget (SabelaAnyWidget.awbName b) (SabelaAnyWidget.renderAnyWidgetBuilder _sabelaAnyWidgetJs b)

anyWidget :: SabelaAnyWidget.WidgetCodec a => String -> a -> SabelaMarkup.Js -> Widget a
anyWidget name initial esm = buildAnyWidget (SabelaAnyWidget.anyWidgetBuilder name initial esm)

_sabelaMountDataEditor :: SabelaAnyWidget.AnyWidgetBuilder SabelaWidget.GridPatch -> Widget SabelaWidget.GridPatch
_sabelaMountDataEditor b = let w = buildAnyWidget b in w { widgetHtml = fmap (\\h -> "<script>" ++ _sabelaGridJs ++ "</script>" ++ h) (widgetHtml w) }

editTable :: String -> [String] -> [[String]] -> Widget [[String]]
editTable name hs rows = fmap (\\p -> let ops = SabelaWidget.gpOps p in if SabelaBase.null ops then rows else SabelaWidget.applyGridOps (SabelaBase.length hs) rows ops) (_sabelaMountDataEditor (SabelaWidget.dataEditorBuilder name hs [] (SabelaBase.take _sabelaRowCap rows) (SabelaBase.length rows)))

data ScatterOpts = ScatterOpts
    { soWidth :: Int
    , soHeight :: Int
    , soColor :: String
    , soAlpha :: Double
    , soRadius :: Double
    , soSelColor :: String
    , soTitle :: String
    , soXLabel :: String
    , soYLabel :: String
    , soXBounds :: Maybe (Double, Double)
    , soYBounds :: Maybe (Double, Double)
    , soColorBy :: [Double]
    , soEqualAspect :: Bool
    }

defScatter :: ScatterOpts
defScatter = ScatterOpts 560 360 "#4a9eff" 0.55 2 "#e3116c" "" "" "" Nothing Nothing [] False

_sabelaMountScatter :: SabelaAnyWidget.AnyWidgetBuilder [Int] -> Widget [Int]
_sabelaMountScatter b = let w = buildAnyWidget b in w { widgetHtml = fmap (\\h -> "<script>" ++ _sabelaScatterJs ++ "</script>" ++ h) (widgetHtml w) }

scatterSelect :: String -> [(Double, Double)] -> Widget [Int]
scatterSelect name pts = _sabelaMountScatter (SabelaWidget.scatterBuilder name SabelaWidget.defaultScatterConfig pts)

scatterSelectWith :: String -> ScatterOpts -> [(Double, Double)] -> Widget [Int]
scatterSelectWith name opts pts = _sabelaMountScatter (SabelaWidget.scatterBuilder name (SabelaWidget.ScatterConfig (soWidth opts) (soHeight opts) (soColor opts) (soAlpha opts) (soRadius opts) (soSelColor opts) (soTitle opts) (soXLabel opts) (soYLabel opts) (soXBounds opts) (soYBounds opts) (soColorBy opts) (soEqualAspect opts)) pts)

data SabelaGridJson
    = SGJStr String
    | SGJInt Int
    | SGJArr [SabelaGridJson]
    | SGJObj [(String, SabelaGridJson)]
    | SGJOther

_sgToStr :: SabelaGridJson -> String
_sgToStr (SGJStr s) = s
_sgToStr (SGJInt n) = show n
_sgToStr _ = ""

${gridJsonParser}

${layoutHs}
`;
  writeMod('Sabela/Widgets.hs', sabelaWidgetsHs);

  // 5. Thin re-export facades so Sabela.Picture / Sabela.Scatter / Sabela.Notebook
  //    expose the exact unified API as GHC Sabela.
  writeMod('Sabela/Picture.hs', 'module Sabela.Picture (module Sabela.Notebook.Picture) where\nimport Sabela.Notebook.Picture\n');
  writeMod(
    'Sabela/Scatter.hs',
    'module Sabela.Scatter (ScatterOpts (..), defScatter, scatterSelect, scatterSelectWith) where\nimport Sabela.Widgets (ScatterOpts (..), defScatter, scatterSelect, scatterSelectWith)\n'
  );
  writeMod(
    'Sabela/Notebook.hs',
    `module Sabela.Notebook (
    module Sabela.Display,
    module Sabela.Widgets,
    module Sabela.Notebook.Frp,
    module Sabela.Notebook.Picture,
    module Sabela.Notebook.Anim,
    module Sabela.Notebook.Chart,
    module Sabela.Notebook.Markup,
    module Sabela.Notebook.Widget,
    module Sabela.Notebook.AnyWidget,
) where
import Sabela.Display
import Sabela.Widgets
import Sabela.Notebook.Anim
import Sabela.Notebook.AnyWidget
import Sabela.Notebook.Chart
import Sabela.Notebook.Frp
import Sabela.Notebook.Markup
import Sabela.Notebook.Picture
import Sabela.Notebook.Widget
`
  );

  return mods;
}

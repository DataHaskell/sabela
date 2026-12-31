{-# LANGUAGE OverloadedStrings #-}

module Sabela.Output where

import Control.Applicative ((<|>))
import qualified Data.List as L
import Data.Text (Text)
import qualified Data.Text as T
import Sabela.Bridge (ioRefAlias)
import Sabela.Output.AnyWidget (anyWidgetDefs)
import Sabela.Output.Display (
    displayDefs,
    displayImports,
    displayPragmas,
    interactivePrintSetting,
 )
import Sabela.Output.Scatter (scatterDefs)
import Sabela.Output.Viz (vizDefs)
import Sabela.Output.Widgets (widgetDefs)

{- | Every name this block looks up is reached through one of its own
qualified aliases, and it imports nothing unqualified, so neither can a user's
cell make it ambiguous nor can it outrank that cell's own @hiding@ clause.
It ends by handing printing to 'Sabela.Output.Display.displayDefs', so a
cell's trailing expression renders itself.
-}

{- | A match that stopped being exhaustive is an error, not a warning the
kernel compiles past: the cell fails, so its consumers suspend instead of
running against a partial function. Armed after the prelude and the optional displays.
-}
incompletePatternsAsErrors :: Text
incompletePatternsAsErrors =
    ":set -Wincomplete-patterns -Werror=incomplete-patterns\n"

displayPrelude :: Text
displayPrelude =
    T.unlines
        ( baseAliases
            <> [ "import qualified System.IO.Unsafe as SabelaUnsafe"
               , "import qualified Control.Exception"
               , "import qualified Data.Proxy"
               , "import qualified Data.Typeable"
               , "import qualified Data.Dynamic"
               , "import qualified Foreign.Ptr"
               , "import qualified Foreign.StablePtr"
               , "import qualified System.Environment"
               ]
            <> displayImports
            <> displayPragmas
            <> [ ":{"
               , "data Widget a = Widget {widgetValue :: SabelaBase.IO a, widgetHtml :: SabelaBase.IO SabelaBase.String, widgetSlots :: [SabelaBase.String]}"
               , "showWidget :: Widget a -> SabelaBase.IO ()"
               , "showWidget w = widgetHtml w SabelaBase.>>= \\h -> if SabelaBase.null h then SabelaBase.pure () else displayMime_ \"text/html\" h"
               , "instance SabelaBase.Functor Widget where"
               , "    fmap f b = Widget{widgetValue = SabelaBase.fmap f (widgetValue b), widgetHtml = widgetHtml b, widgetSlots = widgetSlots b}"
               , "instance SabelaBase.Applicative Widget where"
               , "    pure x = Widget{widgetValue = SabelaBase.pure x, widgetHtml = SabelaBase.pure \"\", widgetSlots = []}"
               , "    bf <*> bx = Widget{widgetValue = widgetValue bf SabelaBase.<*> widgetValue bx, widgetHtml = widgetHtml bf SabelaBase.>>= \\a -> widgetHtml bx SabelaBase.>>= \\b -> SabelaBase.pure (if SabelaBase.null a then b else if SabelaBase.null b then a else a SabelaBase.++ \"\\n\" SabelaBase.++ b), widgetSlots = widgetSlots bf SabelaBase.++ widgetSlots bx}"
               , "_sabelaWidgetRef :: SabelaIORef.IORef [(SabelaBase.String, SabelaBase.String)]"
               , "_sabelaWidgetRef = SabelaUnsafe.unsafePerformIO (SabelaIORef.newIORef [])"
               , "_sabelaCellIdRef :: SabelaIORef.IORef SabelaBase.String"
               , "_sabelaCellIdRef = SabelaUnsafe.unsafePerformIO (SabelaIORef.newIORef \"0\")"
               , "displayMime_ :: SabelaBase.String -> SabelaBase.String -> SabelaBase.IO ()"
               , "displayMime_ t c = SabelaBase.putStrLn (\"<!-- MIME:\" SabelaBase.++ t SabelaBase.++ \" -->\") SabelaBase.>> SabelaBase.putStrLn c"
               , "displayHtml :: SabelaBase.String -> SabelaBase.IO ()"
               , "displayHtml = displayMime_ \"text/html\""
               , "displayMarkdown :: SabelaBase.String -> SabelaBase.IO ()"
               , "displayMarkdown = displayMime_ \"text/markdown\""
               , "displaySvg :: SabelaBase.String -> SabelaBase.IO ()"
               , "displaySvg = displayMime_ \"image/svg+xml\""
               , "displayLatex :: SabelaBase.String -> SabelaBase.IO ()"
               , "displayLatex = displayMime_ \"text/latex\""
               , "displayJson :: SabelaBase.String -> SabelaBase.IO ()"
               , "displayJson = displayMime_ \"application/json\""
               , "displayImage :: SabelaBase.String -> SabelaBase.String -> SabelaBase.IO ()"
               , "displayImage mime b64 = SabelaBase.putStrLn (\"<!-- MIME:\" SabelaBase.++ mime SabelaBase.++ \";base64 -->\") SabelaBase.>> SabelaBase.putStrLn b64"
               , "widgetGet :: SabelaBase.String -> SabelaBase.IO (SabelaBase.Maybe SabelaBase.String)"
               , "widgetGet name = SabelaBase.fmap (SabelaBase.lookup name) (SabelaIORef.readIORef _sabelaWidgetRef)"
               , "_sabelaUnwrapValueJson :: SabelaBase.String -> SabelaBase.Maybe SabelaBase.String"
               , "_sabelaUnwrapValueJson raw = case SabelaBase.dropWhile (SabelaBase.== ' ') raw of { ('{':r1) -> case SabelaBase.dropWhile (SabelaBase.== ' ') r1 of { ('\"':'v':'a':'l':'u':'e':'\"':r2) -> case SabelaBase.dropWhile (SabelaBase.== ' ') r2 of { (':':r3) -> case SabelaBase.dropWhile (SabelaBase.== ' ') (SabelaBase.reverse r3) of { ('}':rv) -> SabelaBase.Just (SabelaBase.reverse (SabelaBase.dropWhile (SabelaBase.== ' ') rv)); _ -> SabelaBase.Nothing }; _ -> SabelaBase.Nothing }; _ -> SabelaBase.Nothing }; _ -> SabelaBase.Nothing }"
               , "widgetRead :: SabelaBase.Read a => SabelaBase.String -> a -> SabelaBase.IO a"
               , "widgetRead name def = SabelaBase.fmap (SabelaBase.lookup name) (SabelaIORef.readIORef _sabelaWidgetRef) SabelaBase.>>= \\mv -> SabelaBase.pure (case mv of { SabelaBase.Nothing -> def; SabelaBase.Just s -> case SabelaBase.reads s of { [(v,\"\")] -> v; _ -> case _sabelaUnwrapValueJson s of { SabelaBase.Just inner -> case SabelaBase.reads inner of { [(v,\"\")] -> v; _ -> def }; SabelaBase.Nothing -> def } } })"
               , "mkWidget :: Widget a -> SabelaBase.IO a"
               , "mkWidget b = showWidget b SabelaBase.>> widgetValue b"
               , "currentValue :: Widget a -> SabelaBase.IO a"
               , "currentValue = widgetValue"
               , "constWidget :: a -> Widget a"
               , "constWidget x = Widget{widgetValue = SabelaBase.pure x, widgetHtml = SabelaBase.pure \"\", widgetSlots = []}"
               , "-- Deprecated aliases; prefer Widget / currentValue / showWidget / constWidget."
               , "type Input = Widget"
               , "type Behavior = Widget"
               , "iValue :: Widget a -> SabelaBase.IO a"
               , "iValue = widgetValue"
               , "iHtml :: Widget a -> SabelaBase.IO SabelaBase.String"
               , "iHtml = widgetHtml"
               , "iSlots :: Widget a -> [SabelaBase.String]"
               , "iSlots = widgetSlots"
               , "iShow :: Widget a -> SabelaBase.IO ()"
               , "iShow = showWidget"
               , "showInput :: Widget a -> SabelaBase.IO ()"
               , "showInput = showWidget"
               , "constInput :: a -> Widget a"
               , "constInput = constWidget"
               , "sample :: Widget a -> SabelaBase.IO a"
               , "sample = widgetValue"
               , "render :: Widget a -> SabelaBase.IO ()"
               , "render = showWidget"
               , "exportBridge :: SabelaBase.String -> SabelaBase.String -> SabelaBase.IO ()"
               , "exportBridge name val = SabelaBase.putStrLn (\"<!-- MIME:EXPORT:\" SabelaBase.++ name SabelaBase.++ \" -->\") SabelaBase.>> SabelaBase.putStrLn val SabelaBase.>> SabelaBase.putStrLn \"<!-- MIME:text/plain -->\""
               ]
        )
        <> anyWidgetDefs
        <> widgetDefs
        <> scatterDefs
        <> vizDefs
        <> displayDefs
        <> ":}\n"
        <> interactivePrintSetting
        <> "\n"
{-# NOINLINE displayPrelude #-}

{- | The base modules this block resolves its ambient names against, all under
one alias. Prelude is deliberately not among them: an import of it here would
sit in the session for good and outrank a user cell's own @hiding@ clause.
-}
baseAliases :: [Text]
baseAliases =
    [ "import qualified " <> m <> " as SabelaBase"
    | m <-
        [ "Control.Applicative"
        , "Control.Monad"
        , "Data.Bool"
        , "Data.Char"
        , "Data.Eq"
        , "Data.Function"
        , "Data.Functor"
        , "Data.Int"
        , "Data.List"
        , "Data.Maybe"
        , "Data.Ord"
        , "Data.String"
        , "Data.Traversable"
        , "GHC.Float"
        , "GHC.Num"
        , "GHC.Real"
        , "System.IO"
        , "Text.Read"
        , "Text.Show"
        ]
    ]
        <> ["import qualified Data.IORef as " <> ioRefAlias]

pureAdmittedMarker, pureIOMarker, pureValueMarker, pureErrorMarker :: Text
pureAdmittedMarker = "---SABELA_PURE_ADMITTED---"
pureIOMarker = "---SABELA_PURE_IO---"
pureValueMarker = "---SABELA_PURE_VALUE---"
pureErrorMarker = "---SABELA_PURE_ERROR---"

pureValueCap :: Int
pureValueCap = 4000

mimeMarkerHtmlPrefix :: Text
mimeMarkerHtmlPrefix = "<!-- MIME:"

mimeMarkerHtmlSuffix :: Text
mimeMarkerHtmlSuffix = " -->"

mimeMarkerPrefix :: Text
mimeMarkerPrefix = "---MIME:"

mimeMarkerSuffix :: Text
mimeMarkerSuffix = "---"

parseMarker :: Text -> Maybe Text
parseMarker l =
    (T.stripPrefix mimeMarkerHtmlPrefix l >>= T.stripSuffix mimeMarkerHtmlSuffix)
        <|> (T.stripPrefix mimeMarkerPrefix l >>= T.stripSuffix mimeMarkerSuffix)

parseMimeOutputs :: Text -> [(Text, Text)]
parseMimeOutputs raw =
    let ls = map (T.dropWhileEnd (== '\r')) (T.lines raw)
        (finalMime, finalLines, acc) = L.foldl' step ("text/plain", [], []) ls
        finalBlock = T.unlines (reverse finalLines)
        result =
            if T.null (T.strip finalBlock)
                then acc
                else (T.strip finalMime, finalBlock) : acc
     in reverse result
  where
    step (curMime, curLines, acc) l =
        case parseMarker l of
            Just mime
                | not (T.null (T.strip mime)) ->
                    let block = T.unlines (reverse curLines)
                        acc' =
                            if T.null (T.strip block)
                                then acc
                                else (T.strip curMime, block) : acc
                     in (mime, [], acc')
            _ -> (curMime, l : curLines, acc)

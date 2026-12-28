{-# LANGUAGE OverloadedStrings #-}

{- | Turning a stretch of notebook cells into a component module. Pragmas,
imports and package lines are hoisted to the module head; the trailing
expression of the last cell (what the notebook showed) stays behind as the
call site, so the notebook goes on calling what it used to define.
-}
module Sabela.Components.Extract (
    Extraction (..),
    extractModule,
    extractModuleIn,
    notebookOnlyNames,
    promptOnlyLines,
) where

import Data.Char (isSpace)
import Data.List (nub)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Sabela.Components.ExtractChart (
    ChartFunction (..),
    chartFunction,
    functionNameFor,
 )
import Sabela.Model (Cell (..))
import Sabela.Parse (cellNames)

data Extraction = Extraction
    { exSource :: Text
    , exExports :: [Text]
    , exWarnings :: [Text]
    , exReplacement :: Text
    }
    deriving (Eq, Show)

{- | Names that exist only at the notebook prompt. A component is a real
module, so it cannot reach them; using one is reported rather than failing
later with a confusing compile error.
-}
notebookOnlyNames :: [Text]
notebookOnlyNames =
    [ "display"
    , "displayHtml"
    , "displayMarkdown"
    , "displaySvg"
    , "displayLatex"
    , "displayJson"
    , "displayImage"
    , "table"
    , "tableOf"
    , "tableOfTyped"
    , "html"
    , "md"
    , "svg"
    , "latex"
    , "json"
    , "png"
    , "jpeg"
    , "image"
    , "video"
    , "audio"
    , "mkWidget"
    , "slider"
    , "dropdown"
    , "checkbox"
    , "textInput"
    , "button"
    , "buildWidget"
    , "buildAnyWidget"
    , "anyWidget"
    , "dataEditor"
    , "editTable"
    , "form"
    , "hstack"
    , "vstack"
    , "labeled"
    , "panel"
    , "grid"
    , "collapsible"
    , "collapsibleOpen"
    , "tab"
    , "tabs"
    , "heading"
    , "caption"
    , "divider"
    , "widgetGet"
    , "widgetRead"
    , "scatterSelect"
    , "chartInput"
    , "Tabular"
    , "Rich"
    , "Widget"
    , "showWidget"
    , "constWidget"
    , "widgetList"
    , "Input"
    ]

-- | The module text for cells under a name, with what the notebook keeps.
extractModule :: Text -> Text -> [Cell] -> Extraction
extractModule = extractModuleIn []

{- | As 'extractModule', given the whole notebook: a module is compiled on
its own, so it takes the packages and extensions the notebook declares in
any cell, not only in the ones being extracted. A chart with no definitions
of its own becomes a function of its table and columns.
-}
extractModuleIn :: [Cell] -> Text -> Text -> [Cell] -> Extraction
extractModuleIn notebookCells modName purpose cells =
    Extraction
        { exSource = moduleText
        , exExports = exports
        , exWarnings = warnings
        , exReplacement = replacement
        }
  where
    parts = map (classify . cellSource) cells
    context = map (classify . cellSource) notebookCells
    extensions = nub (concatMap (extensionsOf . cellSource) (notebookCells ++ cells))
    pragmas =
        nub
            ( [ "{-# LANGUAGE " <> T.intercalate ", " extensions <> " #-}"
              | not (null extensions)
              ]
                ++ concatMap cpPragmas parts
            )
    imports = nub (concatMap cpImports parts)
    deps = nub (concatMap cpDeps (context ++ parts))
    (lastDeclsAll, kept) = case reverse parts of
        [] -> ([], [])
        (lastPart : _) -> splitExpressions (cpBody lastPart)
    -- A note written beside a chart is about that chart in that notebook,
    -- so it stays with the notebook's call when the chart becomes a function.
    (notes, lastDecls) = case chart of
        Just _ -> (filter isNote lastDeclsAll, filter (not . isNote) lastDeclsAll)
        Nothing -> ([], lastDeclsAll)
    isNote l = "--" `T.isPrefixOf` T.stripStart l
    defs = S.toList (S.unions [fst (cellNames (cellSource c)) | c <- cells])
    uses = S.unions [snd (cellNames (cellSource c)) | c <- cells]
    ownExports = filter (not . T.isPrefixOf "_") defs
    chart
        | null ownExports && not (null kept) =
            chartFunction (functionNameFor modName) (last kept)
        | otherwise = Nothing
    exports = ownExports ++ [cfName c | Just c <- [chart]]
    bodies =
        filter
            (not . T.null . T.strip)
            ( map (T.unlines . cpBody) (initOrEmpty parts)
                ++ [T.unlines lastDecls | not (null lastDecls)]
                ++ [T.unlines (cfDefinition c) | Just c <- [chart]]
            )
    trailing = case chart of
        Just c -> concat (init kept) ++ [cfCall c] ++ notes
        Nothing -> concat kept
    binds = [l | p <- parts, l <- cpBody p, isBind l]
    promptNames = [n | n <- notebookOnlyNames, n `S.member` uses]
    warnings = extractionWarnings binds promptNames exports
    moduleText =
        (<> "\n") . T.stripEnd . T.unlines $
            ( pragmas
                ++ [ "{- | "
                        <> ( if T.null (T.strip purpose)
                                then "Extracted from the notebook."
                                else T.strip purpose
                           )
                        <> " -}"
                   ]
                ++ ["-- Sabela: kind=" <> maybe "function" (const "chart") chart]
                ++ maybe [] cfParams chart
                ++ ["-- cabal: build-depends: " <> T.intercalate ", " deps | not (null deps)]
                ++ ["module " <> modName <> " ("]
                ++ ["    " <> e <> "," | e <- exports]
                ++ [") where", ""]
                ++ imports
                ++ ["" | not (null imports)]
                ++ [T.intercalate "\n" bodies]
            )
    replacement =
        T.unlines
            ( [i | Just _ <- [chart], i <- imports]
                ++ ("import " <> modName)
                : ( if null trailing
                        then ["", "-- uses: " <> T.intercalate ", " exports]
                        else "" : trailing
                  )
            )

extractionWarnings :: [Text] -> [Text] -> [Text] -> [Text]
extractionWarnings binds promptNames exports =
    [ "These lines bind with `<-` at the top level, which only works at the notebook prompt; wrap them in a function or an IO action: "
        <> T.intercalate "; " (map T.strip binds)
    | not (null binds)
    ]
        ++ [ "These names exist only in the notebook, not in a module: "
                <> T.intercalate ", " promptNames
                <> ". Pass values in as arguments, or keep that line in the notebook."
           | not (null promptNames)
           ]
        ++ [ "No top-level definitions were found; the component would export nothing."
           | null exports
           ]

-- | The extensions a cell's @-- cabal: default-extensions:@ lines turn on.
extensionsOf :: Text -> [Text]
extensionsOf src =
    [ e
    | l <- T.lines src
    , Just r <- [T.stripPrefix "-- cabal: default-extensions:" (T.strip l)]
    , e <- map T.strip (T.splitOn "," r)
    , not (T.null e)
    ]

data CellParts = CellParts
    { cpPragmas :: [Text]
    , cpImports :: [Text]
    , cpDeps :: [Text]
    , cpBody :: [Text]
    }

initOrEmpty :: [a] -> [a]
initOrEmpty [] = []
initOrEmpty xs = init xs

-- | Sort a cell's lines into what goes to the module head and what is body.
classify :: Text -> CellParts
classify src = foldr step (CellParts [] [] [] []) (T.lines src)
  where
    step l p
        | "{-# LANGUAGE" `T.isPrefixOf` T.strip l =
            p{cpPragmas = T.strip l : cpPragmas p}
        | Just r <- T.stripPrefix "-- cabal: build-depends:" (T.strip l) =
            p{cpDeps = filter (not . T.null) (map T.strip (T.splitOn "," r)) ++ cpDeps p}
        | "-- cabal:" `T.isPrefixOf` T.strip l = p
        | "-- compile" `T.isPrefixOf` T.strip l = p
        | "import " `T.isPrefixOf` l = p{cpImports = T.stripEnd l : cpImports p}
        | otherwise = p{cpBody = l : cpBody p}

{- | A cell's lines sorted into declarations, which a module can hold, and
expressions, which only the notebook prompt runs. A piece starts at column
zero and carries the indented lines under it; an expression is a piece that
is neither a declaration nor a bind. The notebook keeps the expressions, in
order, wherever in the cell they stood.
-}
splitExpressions :: [Text] -> ([Text], [[Text]])
splitExpressions ls = (concat decls, map trim exprs)
  where
    pieces = foldr gather [] (reverse (dropWhile blank (reverse ls)))
    gather l acc = case acc of
        (p : ps) | continuesInto p -> (l : p) : ps
        _ -> [l] : acc
    continuesInto p = case p of
        (next : _) -> blank next || isSpace (T.head next)
        [] -> False
    blank = T.null . T.strip
    isExpr p = case dropWhile blank p of
        (l : _) -> not (isSpace (T.head l)) && not (isDecl l) && not (isBind l)
        [] -> False
    decls = filter (not . isExpr) pieces
    exprs = filter isExpr pieces
    trim = reverse . dropWhile blank . reverse . dropWhile blank

isDecl :: Text -> Bool
isDecl l =
    any
        (`T.isPrefixOf` l)
        ["data ", "type ", "newtype ", "class ", "instance ", "import ", "{-", "--"]
        || T.isInfixOf " :: " l
        || isDefinition l
  where
    isDefinition t = case T.words (fst (T.breakOn " = " t)) of
        (w : _)
            | not (T.null w) && " = " `T.isInfixOf` t && not (T.isPrefixOf " " t) ->
                T.all (\c -> c /= '(' && c /= '[') (T.take 1 w)
        _ -> False

isBind :: Text -> Bool
isBind l =
    not (T.isPrefixOf " " l)
        && " <- " `T.isInfixOf` l
        && not ("|" `T.isInfixOf` fst (T.breakOn " <- " l))

{- | Lines of a module's text that only the notebook prompt accepts: a bind
with @<-@ at the top level. A module holding one does not compile, and the
components package is built with every session, so one such module would
stop the kernel from starting at all.
-}
promptOnlyLines :: Text -> [Text]
promptOnlyLines src = [T.strip l | l <- T.lines src, isBind l, not ("--" `T.isPrefixOf` l)]

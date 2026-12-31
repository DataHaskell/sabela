{-# LANGUAGE OverloadedStrings #-}

{- | Pure polyglot cell analysis and lowering for in-process @inline-python@
and @inline-r@ cells hosted inside the GHCi kernel.
-}
module Sabela.Polyglot (
    isHostedPolyglot,
    hasHostedPython,
    hasHostedR,
    hostedCodeCells,
    pythonCellSymbols,
    rCellSymbols,
    cellSymbolsFor,
    polyglotImpliedDeps,
    lowerHostedCell,
    foreignBindingsPreamble,
) where

import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Sabela.Model (Cell (..), CellType (..), Notebook (..))
import Sabela.Parse (CellSymbols (..), cellSymbols)
import Sabela.Polyglot.Symbols (
    emptySymbols,
    isSafeHaskellBinder,
    pythonCellSymbols,
    rCellSymbols,
 )
import qualified Sabela.SessionTypes as ST

isCodeLang :: ST.CellLang -> Cell -> Bool
isCodeLang l c = cellType c == CodeCell && cellLang c == l

-- | True when Python/R cells should run in-process inside GHCi via inline-*.
isHostedPolyglot :: Notebook -> Bool
isHostedPolyglot nb =
    any (isCodeLang ST.R) cells
        || any hasInlinePragma cells
        || (any (isCodeLang ST.Haskell) cells && any (isCodeLang ST.Python) cells && not usesLegacyBridge)
  where
    cells = nbCells nb
    hasInlinePragma c =
        isCodeLang ST.Haskell c
            && ("inline-python" `T.isInfixOf` cellSource c || "inline-r" `T.isInfixOf` cellSource c)
    usesLegacyBridge =
        any (\c -> cellType c == CodeCell && "exportBridge" `T.isInfixOf` cellSource c) cells

hasHostedPython :: Notebook -> Bool
hasHostedPython nb = isHostedPolyglot nb && any (isCodeLang ST.Python) (nbCells nb)

hasHostedR :: Notebook -> Bool
hasHostedR nb = any (isCodeLang ST.R) (nbCells nb)

-- | All code cells executed inside the GHCi kernel for this notebook.
hostedCodeCells :: Notebook -> [Cell]
hostedCodeCells nb
    | isHostedPolyglot nb = filter ((== CodeCell) . cellType) (nbCells nb)
    | otherwise = filter (isCodeLang ST.Haskell) (nbCells nb)

-- | Packages silently added when a notebook has hosted Python or R cells.
polyglotImpliedDeps :: Notebook -> [Text]
polyglotImpliedDeps nb =
    concat
        [ if hasPy then ["inline-python >= 0.3.0.0", "text"] else []
        , if hasR then ["inline-r >= 1.0", "text"] else []
        , ["dataframe-arrow-bridge" | (hasPy || hasR) && usesDataFrame]
        ]
  where
    hasPy = hasHostedPython nb
    hasR = hasHostedR nb
    usesDataFrame =
        any
            (\c -> isCodeLang ST.Haskell c && "dataframe" `T.isInfixOf` cellSource c)
            (nbCells nb)

cellSymbolsFor :: Cell -> CellSymbols
cellSymbolsFor c = case cellLang c of
    ST.Haskell -> cellSymbols (cellSource c)
    ST.Python -> pythonCellSymbols (cellSource c)
    ST.R -> rCellSymbols (cellSource c)

-- | Lower a hosted Python or R cell into GHCi statements with auto-marshalling.
lowerHostedCell :: Notebook -> Cell -> Text
lowerHostedCell nb cell =
    let (symsById, ownerMap) = polyglotOwners nb
        mySyms = M.findWithDefault emptySymbols (cellId cell) symsById
        uses = S.toAscList (csUses mySyms)
        defsForHs =
            [ d
            | d <- S.toAscList (csDefs mySyms)
            , isSafeHaskellBinder d
            , M.lookup d ownerMap == Just (cellLang cell)
            ]
        inLines = concatMap (inboundLine (cellLang cell) ownerMap) uses
        execLine = case cellLang cell of
            ST.Python -> "_sabelaPyExec " <> tShow (cellId cell) <> " " <> hsStr (cellSource cell)
            ST.R -> "_sabelaRExec " <> tShow (cellId cell) <> " " <> hsStr (cellSource cell)
            ST.Haskell -> cellSource cell
        outLines = map (outboundLine (cellLang cell)) defsForHs
     in T.unlines (inLines <> [execLine] <> outLines)

-- | Preamble for a Haskell cell referencing variables owned by Python/R cells.
foreignBindingsPreamble :: Notebook -> Cell -> Text
foreignBindingsPreamble nb cell
    | cellLang cell /= ST.Haskell || not (isHostedPolyglot nb) = ""
    | otherwise =
        let (symsById, ownerMap) = polyglotOwners nb
            uses = S.toAscList (csUses (M.findWithDefault emptySymbols (cellId cell) symsById))
            lines' =
                [ outboundLine lang u
                | u <- uses
                , isSafeHaskellBinder u
                , Just lang <- [M.lookup u ownerMap]
                , lang /= ST.Haskell
                ]
         in T.unlines lines'

polyglotOwners :: Notebook -> (M.Map Int CellSymbols, M.Map Text ST.CellLang)
polyglotOwners nb =
    let code = hostedCodeCells nb
        symsById = M.fromList [(cellId c, cellSymbolsFor c) | c <- code]
        ownerMap =
            L.foldl'
                ( \acc c ->
                    let defs = maybe S.empty csDefs (M.lookup (cellId c) symsById)
                     in S.foldl' (\m n -> M.insertWith (\_ old -> old) n (cellLang c) m) acc defs
                )
                M.empty
                code
     in (symsById, ownerMap)

inboundLine :: ST.CellLang -> M.Map Text ST.CellLang -> Text -> [Text]
inboundLine targetLang ownerMap name = case (targetLang, M.lookup name ownerMap) of
    (ST.Python, Just ST.Haskell) -> ["_sabelaPySet " <> hsStr name <> " " <> name]
    (ST.Python, Just ST.R) -> ["_sabelaRToPy " <> hsStr name]
    (ST.R, Just ST.Haskell) -> ["_sabelaRSet " <> hsStr name <> " " <> name]
    (ST.R, Just ST.Python) -> ["_sabelaPyToR " <> hsStr name]
    _ -> []

outboundLine :: ST.CellLang -> Text -> Text
outboundLine ST.Python name =
    "let " <> name <> " = _sabelaPyRead " <> hsStr name
outboundLine ST.R name =
    "let " <> name <> " = _sabelaRRead " <> hsStr name
outboundLine ST.Haskell _ = ""

hsStr :: Text -> Text
hsStr = T.pack . show . T.unpack

tShow :: Int -> Text
tShow = T.pack . show

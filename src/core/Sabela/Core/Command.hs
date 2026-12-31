{-# LANGUAGE OverloadedStrings #-}

{- | Pure functional core for notebook state transitions.
Given the current kernel flags, run mode, generation, command, and notebook,
'stepNotebook' computes the next 'Notebook' and the 'RuntimeEffect's to run.
-}
module Sabela.Core.Command (
    NotebookCommand (..),
    RuntimeEffect (..),
    stepNotebook,
    editRequiresRun,
    updateCellSource,
    cellRunnable,
) where

import qualified Data.List as L
import Data.Text (Text)
import qualified Data.Text as T
import Sabela.Api (InsertAt (..))
import Sabela.Model (
    Cell (..),
    CellContent (..),
    CellId,
    CellType (..),
    CodeCell (..),
    Notebook (..),
    NotebookEvent (..),
    RunMode (..),
    SessionStatus (..),
    cellContent,
    cellLangOf,
    lookupCell,
    overCell,
 )
import Sabela.Parse.Change (significantCodeChange)
import Sabela.Polyglot (hostedCodeCells)
import Sabela.Reactivity (
    RestartMode (..),
    applyRestart,
    cellStale,
    markDependentsDirty,
    markRootedDirty,
    markRootsDirty,
    runAllNeedsRun,
 )
import qualified Sabela.SessionTypes as ST

data NotebookCommand
    = CmdEditCell !CellId !Text
    | CmdSaveSource !CellId !Text
    | CmdUpdateDrafts ![(CellId, Text)]
    | CmdInsertCell !InsertAt !Cell
    | CmdDeleteCell !CellId
    | CmdRunCell !Bool !CellId
    | CmdRunAll
    | CmdWidgetChange !CellId
    | CmdSetRunMode !RunMode
    | CmdRestart !RestartMode
    deriving (Eq, Show)

data RuntimeEffect
    = EffBroadcast !NotebookEvent
    | EffBroadcastNotebook
    | EffBroadcastNotebookState
    | EffRunAffected !CellId !ST.CellLang
    | EffRunSingle !CellId !ST.CellLang
    | EffRunAll
    | EffRestartKernel !RestartMode
    deriving (Show)

-- | Pure transition from a command and notebook to the next state and effects.
stepNotebook ::
    Bool ->
    Bool ->
    RunMode ->
    NotebookCommand ->
    Notebook ->
    (Notebook, [RuntimeEffect])
stepNotebook building envReady mode cmd nb = case cmd of
    CmdEditCell cid src ->
        let (changed, significant) = case lookupCell cid nb of
                Just c -> (cellSource c /= src, editRequiresRun c src)
                Nothing -> (False, False)
            nb'
                | not changed = nb
                | not significant = overCell cid (\c -> c{cellSource = src}) nb
                | otherwise = markDependentsDirty cid (overCell cid (\c -> c{cellSource = src, cellDirty = True}) nb)
            runEff =
                [ EffRunAffected cid (cellLangOf cid nb')
                | significant && mode == RunReactive
                ]
         in (nb', EffBroadcastNotebookState : runEff)
    CmdSaveSource cid src ->
        (updateCellSource cid src nb, [EffBroadcastNotebookState])
    CmdUpdateDrafts drafts ->
        let (nb1, sigRoots) = L.foldl' applyDraft (nb, []) drafts
            nb' = markRootsDirty sigRoots nb1
         in (nb', [EffBroadcastNotebookState | not (null drafts)])
    CmdInsertCell at cell ->
        (nb{nbCells = insertAt at cell (nbCells nb)}, [EffBroadcastNotebook])
    CmdDeleteCell cid ->
        let nb' = nb{nbCells = filter (\c -> cellId c /= cid) (nbCells nb)}
         in (nb', [EffBroadcastNotebook, EffRestartKernel RestartRunAll])
    CmdRunCell force cid ->
        if not (cellRunnable force (lookupCell cid nb))
            then (nb, [EffBroadcast EvExecutionDone])
            else (nb, [EffRunSingle cid (cellLangOf cid nb)])
    CmdRunAll ->
        if not (runAllNeedsRun building envReady (hostedCodeCells nb) nb)
            then (nb, [EffBroadcast EvExecutionDone])
            else (nb, [EffRunAll])
    CmdWidgetChange cid -> case mode of
        RunDeferred ->
            (markRootedDirty cid nb, [EffBroadcastNotebookState])
        RunReactive ->
            (nb, [EffRunAffected cid ST.Haskell])
    CmdSetRunMode nextMode ->
        let drainEff = [EffRunAll | mode == RunDeferred && nextMode == RunReactive]
         in (nb, EffBroadcast (EvRunMode nextMode) : drainEff)
    CmdRestart rMode ->
        let nb' = applyRestart rMode nb
         in ( nb'
            ,
                [ EffBroadcastNotebookState
                , EffBroadcast (EvSessionStatus SReset)
                , EffRestartKernel rMode
                ]
            )

{- | Whether an edit changes what the kernel would execute. Prose never runs;
Haskell checks significant tokens/directives; Python ignores @# hide@ lines.
-}
editRequiresRun :: Cell -> Text -> Bool
editRequiresRun c src = case cellContent c of
    ProseContent _ -> False
    CodeContent cc -> case ccLang cc of
        ST.Haskell -> significantCodeChange (ccSource cc) src
        ST.Python -> stripPythonHide (ccSource cc) /= stripPythonHide src
        ST.R -> stripPythonHide (ccSource cc) /= stripPythonHide src

stripPythonHide :: Text -> Text
stripPythonHide = T.unlines . filter (not . isPyHide) . T.lines
  where
    isPyHide l = maybe False ((== "hide") . T.strip) (T.stripPrefix "#" (T.stripStart l))

applyDraft :: (Notebook, [CellId]) -> (CellId, Text) -> (Notebook, [CellId])
applyDraft (acc, roots) (cid, src) = case lookupCell cid acc of
    Just c | cellSource c /= src ->
        if editRequiresRun c src
            then (overCell cid (\x -> x{cellSource = src, cellDirty = True}) acc, cid : roots)
            else (overCell cid (\x -> x{cellSource = src}) acc, roots)
    _ -> (acc, roots)

updateCellSource :: CellId -> Text -> Notebook -> Notebook
updateCellSource cid src nb
    | not changed = nb
    | not significant = overCell cid (\c -> c{cellSource = src}) nb
    | otherwise = markDependentsDirty cid (overCell cid (\c -> c{cellSource = src, cellDirty = True}) nb)
  where
    (changed, significant) = case lookupCell cid nb of
        Just c -> (cellSource c /= src, editRequiresRun c src)
        Nothing -> (False, False)

insertAt :: InsertAt -> Cell -> [Cell] -> [Cell]
insertAt AtBeginning c cs = c : cs
insertAt (After _) c [] = [c]
insertAt (After aid) c (x : xs)
    | cellId x == aid = x : c : xs
    | otherwise = x : insertAt (After aid) c xs

cellRunnable :: Bool -> Maybe Cell -> Bool
cellRunnable _ Nothing = False
cellRunnable force (Just c) = force || cellType c /= CodeCell || cellStale c

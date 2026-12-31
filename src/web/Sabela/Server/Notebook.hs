{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Sabela.Server.Notebook (
    getNotebookH,
    loadNotebookH,
    saveNotebookH,
    safeWorkPath,
    updateCellH,
    saveCellSourceH,
    insertCellH,
    deleteCellH,
    segmentToCell,
    cellToSegment,
    cellsToSegments,
    splitProseSegments,
    parseLang,
    parseCodeOutputItems,
    mimeIndicator,
    textToMime,
    proseMarker,
    proseSep,
    serializeOutputs,
    langTag,
) where

import Control.Concurrent.MVar (modifyMVar)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (for_)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Servant (Handler, err403, err404, throwError)
import System.Directory (
    canonicalizePath,
    createDirectoryIfMissing,
    doesPathExist,
    pathIsSymbolicLink,
 )
import System.FilePath (
    normalise,
    splitDirectories,
    takeDirectory,
    takeFileName,
    (</>),
 )

import Sabela.Api
import Sabela.Core.Command (NotebookCommand (..))
import Sabela.Handlers (
    ReactiveNotebook (..),
    dispatchCommand,
    killSessionAsync,
 )
import Sabela.Handlers.Shared (bumpGeneration)
import Sabela.History.Store (flushAmbient, rebaseOn)
import Sabela.Model
import Sabela.Output (parseMimeOutputs)
import Sabela.Output.Runtime (elideRuntimes, restoreRuntimes)
import Sabela.Server.History (snapshotOf)
import qualified Sabela.SessionTypes as ST
import Sabela.State (App (..), broadcastNotebook)
import Sabela.State.Environment (Environment (..))
import Sabela.State.NotebookStore (
    NotebookStore (..),
    freshCellId,
    modifyNotebook,
    readNotebook,
 )
import ScriptHs.Markdown (
    CodeOutput (..),
    Segment (..),
    parseMarkdown,
    reassemble,
 )

getNotebookH :: App -> Handler Notebook
getNotebookH app = liftIO $ readNotebook (appNotebook app)

loadNotebookH :: App -> ReactiveNotebook -> LoadRequest -> Handler Notebook
loadNotebookH app _rn (LoadRequest path) = do
    mAbs <- liftIO $ safeWorkPath (appEnv app) path
    case mAbs of
        Nothing -> do
            liftIO $ putStrLn $ "[sabela] load rejected (path outside workspace): " ++ path
            throwError err403
        Just absPath -> liftIO $ do
            raw <- fmap (T.replace "\r\n" "\n") (TIO.readFile absPath)
            cells <-
                mapM
                    (segmentToCell (appNotebook app))
                    (splitProseSegments (parseMarkdown raw))
            let nb = Notebook (T.pack path) cells
            (leaving, before) <- snapshotOf app
            flushAmbient (appHistory app) leaving before
            void $ bumpGeneration app
            killSessionAsync app
            modifyNotebook (appNotebook app) (const nb)
            (title, loaded) <- snapshotOf app
            rebaseOn (appHistory app) title loaded
            broadcastNotebook app
            pure nb

safeWorkPath :: Environment -> FilePath -> IO (Maybe FilePath)
safeWorkPath env path = do
    let workDir = envWorkDir env
        candidate = workDir </> path
    workCanon <- canonicalizePath workDir
    parentCanon <- canonicalizePath (takeDirectory candidate)
    let resolved = parentCanon </> takeFileName candidate
    if not (isPrefixOfPath workCanon parentCanon)
        then pure Nothing
        else do
            exists <- doesPathExist resolved
            if not exists
                then pure (Just resolved)
                else do
                    isLink <- pathIsSymbolicLink resolved
                    if isLink
                        then pure Nothing
                        else do
                            targetCanon <- canonicalizePath resolved
                            if isPrefixOfPath workCanon targetCanon
                                then pure (Just targetCanon)
                                else pure Nothing

isPrefixOfPath :: FilePath -> FilePath -> Bool
isPrefixOfPath prefix p =
    let pp = splitDirectories (normalise prefix)
        pq = splitDirectories (normalise p)
     in pp `isPrefixOf` pq

segmentToCell :: NotebookStore -> Segment -> IO Cell
segmentToCell store (Prose t) = do
    nid <- freshCellId store
    pure (Cell nid ProseCell ST.Haskell t [] Nothing False)
segmentToCell store (CodeBlock lang code Nothing) = do
    nid <- freshCellId store
    pure (Cell nid CodeCell (parseLang lang) code [] Nothing False)
segmentToCell store (CodeBlock lang code (Just (CodeOutput m o))) = do
    nid <- freshCellId store
    let items = parseCodeOutputItems m o
    pure (Cell nid CodeCell (parseLang lang) code items Nothing False)

parseCodeOutputItems :: MimeType -> Text -> [OutputItem]
parseCodeOutputItems MimePlain o =
    [ OutputItem (textToMime mt) (restoreRuntimes b)
    | (mt, b) <- parseMimeOutputs o
    , not (T.null (T.strip b))
    ]
parseCodeOutputItems m o = [OutputItem m (restoreRuntimes o)]

parseLang :: Text -> ST.CellLang
parseLang lang
    | lang `elem` ["python", "python3", "py"] = ST.Python
    | lang `elem` ["r", "R"] = ST.R
    | otherwise = ST.Haskell

saveNotebookH :: App -> SaveRequest -> Handler Notebook
saveNotebookH app (SaveRequest mPath) = do
    nb <- liftIO $ readNotebook (appNotebook app)
    let path = fromMaybe (T.unpack (nbTitle nb)) mPath
    mAbs <- liftIO $ safeWorkPath (appEnv app) path
    case mAbs of
        Nothing -> do
            liftIO $ putStrLn $ "[sabela] save rejected (path outside workspace): " ++ path
            throwError err403
        Just absPath -> liftIO $ do
            let md = reassemble (cellsToSegments (nbCells nb))
            createDirectoryIfMissing True (takeDirectory absPath)
            TIO.writeFile absPath md
            nb' <- modifyMVar (nsNotebook (appNotebook app)) $ \cur -> do
                let !updated = cur{nbTitle = T.pack path}
                pure (updated, updated)
            putStrLn $ "[sabela] Saved to: " ++ absPath
            pure nb'

cellToSegment :: Cell -> Segment
cellToSegment c = case cellType c of
    ProseCell -> Prose (cellSource c)
    CodeCell -> codeToSegment c

proseMarker :: Text
proseMarker = "<!-- sabela:cell -->"

proseSep :: Text
proseSep = "\n\n" <> proseMarker <> "\n\n"

cellsToSegments :: [Cell] -> [Segment]
cellsToSegments [] = []
cellsToSegments (c : cs)
    | cellType c == ProseCell =
        let (run, rest) = span ((== ProseCell) . cellType) (c : cs)
         in Prose (T.intercalate proseSep (map cellSource run))
                : cellsToSegments rest
    | otherwise = cellToSegment c : cellsToSegments cs

splitProseSegments :: [Segment] -> [Segment]
splitProseSegments = concatMap expand
  where
    expand (Prose t)
        | any isMarker (T.lines t) =
            map (Prose . T.strip . T.unlines) (chunk (T.lines t))
        | T.null (T.strip t) = []
        | otherwise = [Prose t]
    expand other = [other]
    isMarker l = T.strip l == proseMarker
    chunk ls = case break isMarker ls of
        (grp, []) -> [grp]
        (grp, _ : rest) -> grp : chunk rest

codeToSegment :: Cell -> Segment
codeToSegment c =
    let tag = langTag (cellLang c)
     in case filter (not . T.null . T.strip . oiOutput) (cellOutputs c) of
            [] -> CodeBlock tag (cellSource c) Nothing
            [OutputItem mime o] ->
                CodeBlock tag (cellSource c) (Just (CodeOutput mime (elideRuntimes o)))
            items ->
                CodeBlock
                    tag
                    (cellSource c)
                    (Just (CodeOutput MimePlain (elideRuntimes (serializeOutputs items))))

langTag :: ST.CellLang -> Text
langTag ST.Haskell = "haskell"
langTag ST.Python = "python"
langTag ST.R = "r"

serializeOutputs :: [OutputItem] -> Text
serializeOutputs items =
    T.concat
        [ "<!-- MIME:" <> mimeIndicator mime <> " -->\n" <> o
        | OutputItem mime o <- items
        ]

updateCellH ::
    App -> ReactiveNotebook -> Int -> Maybe Text -> UpdateCell -> Handler Cell
updateCellH app rn cid mSession (UpdateCell src) = do
    nb <- liftIO $ do
        rnCellEdit rn cid src
        n <- readNotebook (appNotebook app)
        for_ mSession (const (broadcastNotebook app))
        pure n
    case lookupCell cid nb of
        Just c -> pure c
        Nothing -> throwError err404

saveCellSourceH :: App -> Int -> Maybe Text -> UpdateCell -> Handler Cell
saveCellSourceH app cid mSession (UpdateCell src) = do
    nb <- liftIO $ do
        dispatchCommand app False True (CmdSaveSource cid src)
        n <- readNotebook (appNotebook app)
        for_ mSession (const (broadcastNotebook app))
        pure n
    case lookupCell cid nb of
        Just c -> pure c
        Nothing -> throwError err404

insertCellH :: App -> InsertCell -> Handler Cell
insertCellH app (InsertCell at typ lang src) = liftIO $ do
    nid <- freshCellId (appNotebook app)
    let cell = Cell nid typ lang src [] Nothing True
    dispatchCommand app False True (CmdInsertCell at cell)
    pure cell

deleteCellH :: App -> Int -> Handler Notebook
deleteCellH app cid = liftIO $ do
    dispatchCommand app False True (CmdDeleteCell cid)
    readNotebook (appNotebook app)

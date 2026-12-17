{-# LANGUAGE OverloadedStrings #-}

module Sabela.Server.Export (
    exportDashboardApp,
    exportSlideshowApp,
    exportNotebookApp,
    exportMarkdownApp,
    exportHaskellApp,
    exportLhsApp,
    exportReactiveApp,
    notebookHtmlName,
    cellParam,
    lastHaskellCellId,
) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Network.HTTP.Types (HeaderName, hContentType, status200)
import Network.Wai (Application, Request, queryString, responseLBS)
import Text.Read (readMaybe)

import Sabela.Dashboard (renderStaticDashboard, renderStaticNotebook)
import qualified Sabela.Export as Export
import qualified Sabela.Export.Reactive as Reactive
import Sabela.Model
import Sabela.Server.Notebook (cellsToSegments)
import Sabela.Server.Static (dashboardHtml, slideshowHtml)
import qualified Sabela.SessionTypes as ST
import Sabela.State (App (..))
import Sabela.State.NotebookStore (readNotebook)
import ScriptHs.Markdown (reassemble)

exportDashboardApp :: App -> Application
exportDashboardApp app _req resp = do
    nb <- readNotebook (appNotebook app)
    let md = reassemble (cellsToSegments (nbCells nb))
        body = renderStaticDashboard dashboardHtml nb md
        title = nbTitle nb
        filename = T.takeWhileEnd (/= '/') (T.dropWhileEnd (== '/') title)
        htmlName =
            if T.null filename
                then "dashboard.html"
                else T.replace ".md" ".html" filename
    resp $
        responseLBS
            status200
            (downloadHeaders "text/html; charset=utf-8" htmlName)
            body

exportSlideshowApp :: App -> Application
exportSlideshowApp app _req resp = do
    nb <- readNotebook (appNotebook app)
    let md = reassemble (cellsToSegments (nbCells nb))
        body = renderStaticDashboard slideshowHtml nb md
        title = nbTitle nb
        filename = T.takeWhileEnd (/= '/') (T.dropWhileEnd (== '/') title)
        htmlName =
            if T.null filename
                then "slideshow.html"
                else T.replace ".md" ".slides.html" filename
    resp $
        responseLBS
            status200
            (downloadHeaders "text/html; charset=utf-8" htmlName)
            body

exportNotebookApp :: App -> Application
exportNotebookApp app _req resp = do
    nb <- readNotebook (appNotebook app)
    let md = reassemble (cellsToSegments (nbCells nb))
        body = renderStaticNotebook dashboardHtml nb md
        htmlName = notebookHtmlName (nbTitle nb)
    resp $
        responseLBS
            status200
            (downloadHeaders "text/html; charset=utf-8" htmlName)
            body

{- | Download filename for a static notebook HTML export, turning a @.md@ title
into @.notebook.html@ and falling back to @notebook.html@.
-}
notebookHtmlName :: Text -> Text
notebookHtmlName title
    | T.null filename = "notebook.html"
    | Just stem <- T.stripSuffix ".md" filename = stem <> ".notebook.html"
    | otherwise = filename <> ".notebook.html"
  where
    filename = T.takeWhileEnd (/= '/') (T.dropWhileEnd (== '/') title)

exportMarkdownApp :: App -> Application
exportMarkdownApp app _req resp = do
    nb <- readNotebook (appNotebook app)
    let md = reassemble (cellsToSegments (nbCells nb))
        title = nbTitle nb
        filename = T.takeWhileEnd (/= '/') (T.dropWhileEnd (== '/') title)
        mdName =
            if T.null filename
                then "notebook.md"
                else filename
    resp $
        responseLBS
            status200
            (downloadHeaders "text/markdown; charset=utf-8" mdName)
            (LBS.fromStrict (TE.encodeUtf8 md))

exportHaskellApp :: App -> Application
exportHaskellApp = exportSourceApp Export.exportCabalScript "hs" "text/x-haskell"

exportLhsApp :: App -> Application
exportLhsApp = exportSourceApp Export.exportLiterate "lhs" "text/x-literate-haskell"

exportReactiveApp :: App -> Application
exportReactiveApp = exportSourceApp Reactive.exportReactive "reactive.hs" "text/x-haskell"

exportSourceApp ::
    (App -> Int -> IO Text) -> Text -> BS.ByteString -> App -> Application
exportSourceApp render ext mime app req resp = do
    nb <- readNotebook (appNotebook app)
    let target = fromMaybe (lastHaskellCellId nb) (cellParam req)
    src <- render app target
    let title = nbTitle nb
        base = T.takeWhileEnd (/= '/') (T.dropWhileEnd (== '/') title)
        stem = if T.null base then "notebook" else T.replace ".md" "" base
        fname = stem <> "." <> ext
    resp $
        responseLBS
            status200
            (downloadHeaders (mime <> "; charset=utf-8") fname)
            (LBS.fromStrict (TE.encodeUtf8 src))

downloadHeaders :: BS.ByteString -> Text -> [(HeaderName, BS.ByteString)]
downloadHeaders contentType filename =
    [ (hContentType, contentType)
    ,
        ( "Content-Disposition"
        , "attachment; filename=\"" <> TE.encodeUtf8 (sanitizeFilename filename) <> "\""
        )
    ]

sanitizeFilename :: Text -> Text
sanitizeFilename raw =
    let clean = T.filter isSafe raw
     in if T.null clean then "download" else clean
  where
    isSafe c =
        c >= ' ' && c /= '\x7f' && c /= '"' && c /= '\\' && c /= '/' && c /= ';'

cellParam :: Request -> Maybe Int
cellParam req = do
    mv <- lookup "cell" (queryString req)
    bs <- mv
    readMaybe (T.unpack (TE.decodeUtf8With lenientDecode bs))

lastHaskellCellId :: Notebook -> Int
lastHaskellCellId nb =
    case [cellId c | c <- nbCells nb, cellType c == CodeCell, cellLang c == ST.Haskell] of
        [] -> -1
        ids -> last ids

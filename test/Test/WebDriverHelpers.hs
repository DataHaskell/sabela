{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module Test.WebDriverHelpers (
    startChromeDriver,
    withTestServer,
    driverConfig,
    setCellContent,
    runCell,
    waitForOutput,
    getCellOutput,
    getCellError,
    countIframesInCell,
    waitForIframeCount,
    stampCellIframe,
    getCellIframeStamp,
    countOutputBlocks,
    waitForOutputBlockCount,
    cellCountAfter,
    pageAnswers,
    postWidgetMessage,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (
    defaultManagerSettings,
    httpNoBody,
    newManager,
    parseRequest,
    responseStatus,
 )
import Network.HTTP.Types (status200)
import Network.Socket (
    AddrInfo (..),
    SocketType (..),
    close,
    connect,
    defaultHints,
    defaultProtocol,
    getAddrInfo,
    socket,
 )
import Network.Wai.Handler.Warp (run)
import System.IO (hPutStrLn, stderr)
import System.Process (spawnProcess, waitForProcess)
import Test.WebDriver (
    Selector (..),
    WD,
    WDConfig (..),
    click,
    defaultConfig,
    findElem,
    findElems,
    getText,
 )
import Test.WebDriver.Commands (JSArg (..), asyncJS, executeJS)
import Test.WebDriver.Commands.Wait (waitUntil)

import qualified Data.Set as Set
import Sabela.Handlers (setupReactive)
import Sabela.Server (mkApp, newApp)

withTestServer :: Int -> FilePath -> IO () -> IO ()
withTestServer port workDir action = do
    app <- newApp workDir Set.empty Nothing Nothing []
    rn <- setupReactive app
    _ <- forkIO $ run port (mkApp app rn)
    waitForServer port
    action

waitForServer :: Int -> IO ()
waitForServer port = go (50 :: Int)
  where
    go 0 = hPutStrLn stderr "Warning: server did not become ready in time"
    go n = do
        result <- try checkServer :: IO (Either SomeException ())
        case result of
            Right () -> return ()
            Left _ -> threadDelay 100_000 >> go (n - 1)
    checkServer = do
        mgr <- newManager defaultManagerSettings
        req <- parseRequest $ "http://localhost:" ++ show port ++ "/api/notebook"
        resp <- httpNoBody req mgr
        if responseStatus resp == status200
            then return ()
            else ioError (userError "not ready")

startChromeDriver :: IO ()
startChromeDriver = do
    ph <- spawnProcess "chromedriver" ["--port=9515"]
    waitForChromeDriver
    _ <- forkIO $ void (waitForProcess ph)
    return ()

waitForChromeDriver :: IO ()
waitForChromeDriver = go (50 :: Int)
  where
    go 0 = hPutStrLn stderr "Warning: chromedriver did not become ready in time"
    go n = do
        result <- try checkPort :: IO (Either SomeException ())
        case result of
            Right () -> return ()
            Left _ -> threadDelay 100_000 >> go (n - 1)
    checkPort = do
        let hints = defaultHints{addrSocketType = Stream}
        addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "9515")
        case addrs of
            [] -> ioError (userError "no addr")
            (addr : _) -> do
                sock <- socket (addrFamily addr) Stream defaultProtocol
                connect sock (addrAddress addr)
                close sock

driverConfig :: WDConfig
driverConfig =
    defaultConfig
        { wdHost = "localhost"
        , wdPort = 9515
        }

setCellContent :: Int -> Text -> WD ()
setCellContent cid src = do
    let sel = ".cell[data-id='" <> T.pack (show cid) <> "'] .CodeMirror" :: Text
    _ <-
        executeJS
            [JSArg sel, JSArg src]
            "document.querySelector(arguments[0]).CodeMirror.setValue(arguments[1])" ::
            WD Text
    return ()

runCell :: Int -> WD ()
runCell cid = do
    let sel = ByCSS $ ".cell[data-id='" <> T.pack (show cid) <> "'] .run-btn"
    btn <- findElem sel
    click btn

waitForOutput :: Int -> Int -> Text -> WD ()
waitForOutput cid timeoutSecs expected =
    waitUntil (fromIntegral timeoutSecs) $ do
        mOut <- getCellOutput cid
        case mOut of
            Nothing -> liftIO $ ioError $ userError "no output yet"
            Just txt
                | T.isInfixOf expected txt -> return ()
                | otherwise ->
                    liftIO $
                        ioError $
                            userError $
                                "output "
                                    ++ T.unpack txt
                                    ++ " does not contain "
                                    ++ T.unpack expected

getCellOutput :: Int -> WD (Maybe Text)
getCellOutput cid = do
    let sel = ByCSS $ ".cell[data-id='" <> T.pack (show cid) <> "'] .cell-output"
    elems <- findElems sel
    case elems of
        [] -> return Nothing
        (el : _) -> do
            txt <- getText el
            if T.null (T.strip txt) then return Nothing else return (Just txt)

getCellError :: Int -> WD (Maybe Text)
getCellError cid = do
    let sel = ByCSS $ ".cell[data-id='" <> T.pack (show cid) <> "'] .cell-output.error"
    elems <- findElems sel
    case elems of
        [] -> return Nothing
        (el : _) -> do
            txt <- getText el
            if T.null (T.strip txt) then return Nothing else return (Just txt)

countIframesInCell :: Int -> WD Int
countIframesInCell cid = do
    let sel = ByCSS $ ".cell[data-id='" <> T.pack (show cid) <> "'] .cell-output iframe"
    elems <- findElems sel
    return (length elems)

waitForIframeCount :: Int -> Int -> Int -> WD ()
waitForIframeCount cid timeoutSecs n =
    waitUntil (fromIntegral timeoutSecs) $ do
        count <- countIframesInCell cid
        if count == n
            then return ()
            else
                liftIO $
                    ioError $
                        userError $
                            "expected " ++ show n ++ " iframe(s), got " ++ show count

stampCellIframe :: Int -> Text -> WD Bool
stampCellIframe cid stamp = do
    let sel = ".cell[data-id='" <> T.pack (show cid) <> "'] .cell-output iframe" :: Text
    executeJS
        [JSArg sel, JSArg stamp]
        "var el=document.querySelector(arguments[0]); if(!el) return false; el.setAttribute('data-stamp',arguments[1]); return true;"

getCellIframeStamp :: Int -> WD (Maybe Text)
getCellIframeStamp cid = do
    let sel = ".cell[data-id='" <> T.pack (show cid) <> "'] .cell-output iframe" :: Text
    executeJS
        [JSArg sel]
        "var el=document.querySelector(arguments[0]); return el ? el.getAttribute('data-stamp') : null;"

countOutputBlocks :: Int -> WD Int
countOutputBlocks cid = do
    let sel =
            ByCSS $
                ".cell[data-id='"
                    <> T.pack (show cid)
                    <> "'] .cell-output > div:not(.output-error-trail)"
    elems <- findElems sel
    return (length elems)

waitForOutputBlockCount :: Int -> Int -> Int -> WD ()
waitForOutputBlockCount cid timeoutSecs n =
    waitUntil (fromIntegral timeoutSecs) $ do
        count <- countOutputBlocks cid
        if count == n
            then return ()
            else
                liftIO $
                    ioError $
                        userError $
                            "expected " ++ show n ++ " output block(s), got " ++ show count

postWidgetMessage :: Int -> Text -> Text -> WD ()
postWidgetMessage cid name value = do
    _ <-
        executeJS
            [JSArg (T.pack (show cid) :: Text), JSArg name, JSArg value]
            "window.postMessage({type:'widget',cellId:parseInt(arguments[0]),name:arguments[1],value:arguments[2]},'*');" ::
            WD Text
    return ()

{- | Run a page action and report how many cells the notebook the page holds
has afterwards. The count is of the notebook itself, not of what is drawn,
so it still answers while a file is shown over the notebook.
-}
cellCountAfter :: Text -> WD Int
cellCountAfter action =
    asyncJS
        []
        ( "var done = arguments[arguments.length - 1];"
            <> "Promise.resolve("
            <> action
            <> ").then(function () {"
            <> "  setTimeout(function () { done(notebook ? notebook.nbCells.length : -1); }, 800);"
            <> "});"
        )
        >>= maybe (liftIO (ioError (userError "the page did not answer"))) return

{- | Run a script in the page and take the text it returns, waiting for it
if it returns a promise.
-}
pageAnswers :: Text -> WD Text
pageAnswers body =
    asyncJS
        []
        ( "var done = arguments[arguments.length - 1];"
            <> "Promise.resolve((function () {"
            <> body
            <> "})()).then(function (v) { done(String(v)); });"
        )
        >>= maybe (liftIO (ioError (userError "the page did not answer"))) return

{-# LANGUAGE OverloadedStrings #-}

{- | WebDriver network-budget stewards (Arrange-Act-Assert).
Runs real headless Chrome against a live Sabela server to ensure push-only SSE
and batched dirty-draft endpoints never regress into HTTP request storms.
-}
module Test.WebDriverNetworkSpec (spec) where

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import System.Directory (findExecutable)
import Test.Hspec (
    Spec,
    beforeAll_,
    describe,
    it,
    pendingWith,
    runIO,
    shouldBe,
 )
import Test.WebDriver (
    Selector (..),
    WD,
    click,
    closeSession,
    findElem,
    findElems,
    openPage,
    runSession,
 )
import Test.WebDriver.Commands (executeJS)
import Test.WebDriver.Commands.Wait (waitUntil)
import Test.WebDriverHelpers (
    driverConfig,
    setCellContent,
    startChromeDriver,
    withTestServer,
 )

netPort :: Int
netPort = 13743

netUrl :: String
netUrl = "http://localhost:" ++ show netPort ++ "/index.html"

withSession :: WD () -> IO ()
withSession action = runSession driverConfig (action >> closeSession)

waitForReady :: WD ()
waitForReady =
    waitUntil 15 $ do
        dots <- findElems (ByCSS "#sse-dot.connected")
        when (null dots) $ liftIO $ ioError $ userError "SSE not connected"

installFetchSpy :: WD ()
installFetchSpy = do
    _ <-
        executeJS
            []
            "window.__apiCalls = [];\
            \if (!window.__spyInstalled) {\
            \  window.__spyInstalled = true;\
            \  const orig = window.fetch.bind(window);\
            \  window.fetch = (url, opts) => {\
            \    const m = (opts && opts.method) || 'GET';\
            \    window.__apiCalls.push(m + ' ' + String(url));\
            \    return orig(url, opts);\
            \  };\
            \}" ::
            WD (Maybe Text)
    pure ()

countCallsMatching :: Text -> WD Int
countCallsMatching needle =
    executeJS
        []
        ( "return (window.__apiCalls || []).filter(c => c.includes("
            <> "'"
            <> needle
            <> "'"
            <> ")).length;"
        )

spec :: Spec
spec = do
    mChrome <- runIO $ findExecutable "chromedriver"
    case mChrome of
        Nothing ->
            describe "WebDriver network-budget stewards" $
                it "network budgets" $
                    pendingWith "chromedriver not found in PATH"
        Just _ ->
            beforeAll_ (startChromeDriver >> withTestServer netPort "." (pure ())) $
                describe "WebDriver network-budget stewards (AAA)" $ do
                    it "adding a code cell fires zero GET /api/notebook requests" $
                        withSession $ do
                            openPage netUrl
                            waitForReady
                            installFetchSpy
                            before <- length <$> findElems (ByCSS ".cell.code")

                            addBtn <- findElem (ByCSS "#btn-add-code")
                            click addBtn
                            waitUntil 10 $ do
                                now <- length <$> findElems (ByCSS ".cell.code")
                                when (now <= before) $
                                    liftIO $
                                        ioError $
                                            userError "cell not added"

                            postCells <- countCallsMatching "POST /api/cell"
                            getNotebooks <- countCallsMatching "GET /api/notebook"
                            liftIO $ postCells `shouldBe` 1
                            liftIO $ getNotebooks `shouldBe` 0

                    it
                        "Run All batches dirty drafts in one POST with zero PUT /source or GET /kernel"
                        $ withSession
                        $ do
                            openPage netUrl
                            waitForReady
                            setCellContent 1 "x = 10 + 5"
                            installFetchSpy

                            runAllBtn <- findElem (ByCSS "#btn-run-all")
                            click runAllBtn
                            waitUntil 15 $ do
                                calls <- countCallsMatching "POST /api/run-all"
                                when (calls < 1) $
                                    liftIO $
                                        ioError $
                                            userError "run-all not sent"

                            putSources <- countCallsMatching "/source"
                            getKernels <- countCallsMatching "GET /api/kernel"
                            postRunAll <- countCallsMatching "POST /api/run-all"
                            liftIO $ postRunAll `shouldBe` 1
                            liftIO $ putSources `shouldBe` 0
                            liftIO $ getKernels `shouldBe` 0

                    it
                        "Viz column waiting schedules zero polling timers and /api/viz/join serves Haskell"
                        $ withSession
                        $ do
                            openPage netUrl
                            waitForReady
                            installFetchSpy

                            timers <-
                                executeJS
                                    []
                                    "let scheduled = 0;\
                                    \const origSet = window.setTimeout;\
                                    \window.setTimeout = (...a) => { scheduled++; return origSet(...a); };\
                                    \try {\
                                    \  const src = { kind: 'binding', ref: 'pending_df', label: 'pending_df', columns: [] };\
                                    \  designer.source = src;\
                                    \  designer.columns = [];\
                                    \  designerAwaitColumns(src);\
                                    \} finally { window.setTimeout = origSet; }\
                                    \return scheduled;" ::
                                    WD Int
                            joinHasCode <-
                                executeJS
                                    []
                                    "return fetch('/api/viz/join', {\
                                    \  method: 'POST',\
                                    \  headers: { 'Content-Type': 'application/json' },\
                                    \  body: JSON.stringify({\
                                    \    left: 'a', right: 'b', how: 'innerJoin', name: 'ab',\
                                    \    leftCols: [{ name: 'id', raw: 'Text', distinct: 5, blanks: 0, sampled: 5, rows: 5, samples: ['x'] }],\
                                    \    rightCols: [{ name: 'id', raw: 'Text', distinct: 5, blanks: 0, sampled: 5, rows: 5, samples: ['x'] }],\
                                    \    keys: [['id', 'id']]\
                                    \  })\
                                    \}).then(r => r.json()).then(j => (j.source || '').includes('DT.innerJoin'));" ::
                                    WD Bool

                            vizColPolls <- countCallsMatching "viz/columns"
                            liftIO $ timers `shouldBe` 0
                            liftIO $ vizColPolls `shouldBe` 0
                            liftIO $ joinHasCode `shouldBe` True

                    it
                        "inserting a sibling cell preserves existing cell DOM identity with zero reloads" $
                        withSession $ do
                            openPage netUrl
                            waitForReady
                            stamped <-
                                executeJS
                                    []
                                    "const c = document.querySelector('.cell.code');\
                                    \if (!c) return false;\
                                    \c.__domKeep = 'alive';\
                                    \return true;" ::
                                    WD Bool
                            before <- length <$> findElems (ByCSS ".cell.code")

                            addBtn <- findElem (ByCSS "#btn-add-code")
                            click addBtn
                            waitUntil 10 $ do
                                now <- length <$> findElems (ByCSS ".cell.code")
                                when (now <= before) $
                                    liftIO $
                                        ioError $
                                            userError "cell not added"

                            kept <-
                                executeJS
                                    []
                                    "const c = document.querySelector('.cell.code');\
                                    \return !!(c && c.__domKeep === 'alive');" ::
                                    WD Bool
                            liftIO $ stamped `shouldBe` True
                            liftIO $ kept `shouldBe` True

                    it "stateless widgetUi commits and hydrates grid sort/page and scatter zoom" $
                        withSession $ do
                            openPage netUrl
                            waitForReady

                            hydrated <-
                                executeJS
                                    []
                                    "dispatchWidgetUi({ type: 'WidgetUiCommit', cellId: 1, widgetId: 'grid:0', kind: 'grid', state: { sort: { col: 0, desc: true }, page: 2, pageSize: 25, query: 'hi', selected: [1] } });\
                                    \dispatchWidgetUi({ type: 'WidgetUiCommit', cellId: 1, widgetId: 'sc_1_p', kind: 'scatter', state: { view: { ux: 3, uy: 3, cx: 4, cy: 5 }, selected: [0, 2] } });\
                                    \const g = dispatchWidgetUi({ type: 'WidgetReady', cellId: 1, widgetId: 'grid:0', kind: 'grid' });\
                                    \const s = dispatchWidgetUi({ type: 'WidgetReady', cellId: 1, widgetId: 'sc_1_p', kind: 'scatter' });\
                                    \return g.cmds[0].state.page === 2 && g.cmds[0].state.sort.desc === true && s.cmds[0].state.view.ux === 3;" ::
                                    WD Bool

                            liftIO $ hydrated `shouldBe` True

{-# LANGUAGE OverloadedStrings #-}

module Sabela.State (
    newApp,
    module Sabela.State.App,
    module Sabela.State.AIConfig,
    module Sabela.State.Config,
    module Sabela.State.Environment,
    module Sabela.State.EventBus,
    module Sabela.State.NotebookStore,
    module Sabela.State.SessionManager,
    module Sabela.State.DependencyTracker,
    module Sabela.State.WidgetStore,
    module Sabela.State.BridgeStore,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.MVar (newMVar)
import Data.IORef (newIORef)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Text (Text)
import Network.HTTP.Client (Manager)
import System.Directory (canonicalizePath)
import System.Environment (lookupEnv)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)

import Sabela.AI.Store (AIStore, newAIStoreWith)
import Sabela.Cache.State (newCellCacheState)
import Sabela.History.Store (newHistoryStore)
import Sabela.LLM.Provider (
    ProviderDialect (..),
    ProviderSpec (..),
    dialectId,
    dialectRequiresApiKey,
 )
import Sabela.LLM.Resolve (
    ProviderInputs (..),
    readEnvProviderInputs,
    resolveProviderSpec,
 )
import Sabela.Model (RunMode (..))
import Sabela.Session.Disposables (newDisposables)
import Sabela.State.AIConfig
import Sabela.State.App
import Sabela.State.BridgeStore
import Sabela.State.Config
import Sabela.State.DependencyTracker
import Sabela.State.Environment
import Sabela.State.EventBus
import Sabela.State.NotebookStore
import Sabela.State.OllamaModels (
    chooseOllamaModel,
    defaultProvider,
    installedOllamaModels,
 )
import Sabela.State.ReplProject (claimReplProjectDir)
import Sabela.State.SessionManager
import Sabela.State.WidgetStore

newApp ::
    FilePath -> Set Text -> Maybe Manager -> Maybe Text -> [FilePath] -> IO App
newApp workDir globalDeps mHttpMgr mAiToken localPkgs = do
    absWork <- canonicalizePath workDir
    localAbs <- mapM canonicalizePath localPkgs
    tmpBase <- getCanonicalTemporaryDirectory
    tmpDir <- createTempDirectory tmpBase "sabela-server"
    (replDir, replLock) <- claimReplProjectDir tmpDir absWork
    debug <- isJust <$> lookupEnv "SABELA_DEBUG"
    saved <- readConfigFile absWork
    envInp <- readEnvProviderInputs
    installed <- maybe (pure Nothing) installedOllamaModels mHttpMgr
    let numCtx0 = fromMaybe defaultNumCtx (pacNumCtx saved <|> piOllamaNumCtx envInp)
        toolLimit0 = fromMaybe defaultToolLimit (pacToolLimit saved)
        hasAnthropicKey = isJust (pacApiKey saved <|> piAnthropicKey envInp)
        hasExplicitTarget =
            any
                isJust
                [ pacProvider saved
                , pacBaseUrl saved
                , piEnvProvider envInp
                , piEnvBaseUrl envInp
                , piOpenAIBaseUrl envInp
                , piOllamaHost envInp
                ]
        fallbackProvider
            | hasExplicitTarget = Nothing
            | otherwise = Just (defaultProvider installed hasAnthropicKey)
        resolved0 =
            resolveProviderSpec
                envInp
                    { piProvider = pacProvider saved <|> fallbackProvider
                    , piModel = pacModel saved
                    , piBaseUrl = pacBaseUrl saved
                    , piApiKey = pacApiKey saved
                    , piNumCtx = Just numCtx0
                    }
        spec =
            if psDialect resolved0 == OllamaDialect && isNothingOrEmpty (pacModel saved)
                then resolved0{psModel = chooseOllamaModel installed Nothing}
                else resolved0
        env =
            Environment
                { envWorkDir = absWork
                , envTmpDir = tmpDir
                , envReplProjectDir = replDir
                , envReplProjectLock = replLock
                , envGlobalDeps = globalDeps
                , envLocalPackages = localAbs
                , envDebugLog = debug
                , envDefaultSpec = spec
                }
    mAIStore <- initialAIStore mHttpMgr spec
    aiVar <- newMVar mAIStore
    cliSessionsVar <- newMVar M.empty
    App env
        <$> newNotebookStore
        <*> newEventBus
        <*> newSessionManager
        <*> newDependencyTracker
        <*> newWidgetStore
        <*> newBridgeStore
        <*> newCellCacheState
        <*> pure aiVar
        <*> pure mHttpMgr
        <*> pure mAiToken
        <*> pure cliSessionsVar
        <*> newIORef RunReactive
        <*> newIORef numCtx0
        <*> newIORef toolLimit0
        <*> newDisposables
        <*> newHistoryStore absWork
        <*> newIORef Nothing
        <*> newIORef (\_ -> pure ())
        <*> newIORef (\_ _ -> pure [])
  where
    isNothingOrEmpty Nothing = True
    isNothingOrEmpty (Just _) = False

initialAIStore :: Maybe Manager -> ProviderSpec -> IO (Maybe AIStore)
initialAIStore mHttpMgr spec = case mHttpMgr of
    Just mgr
        | not (dialectRequiresApiKey (psDialect spec))
            || isJust (psApiKey spec)
            || dialectId (psDialect spec) /= "anthropic" ->
            Just <$> newAIStoreWith spec mgr
    _ -> pure Nothing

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
import qualified Data.Text as T
import Network.HTTP.Client (Manager)
import System.Directory (canonicalizePath)
import System.Environment (lookupEnv)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)

import Sabela.AI.Store (AIStore, newAIStore, setAIProvider)
import Sabela.Anthropic.Types (AnthropicConfig (..))
import Sabela.Cache.State (newCellCacheState)
import Sabela.Model (RunMode (..))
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
import Sabela.History.Store (newHistoryStore)
import Sabela.Session.Disposables (newDisposables)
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
    (mApiKey, mSavedModel, mSavedProvider, mNumCtx, mToolLimit) <-
        resolveConfig absWork
    envModel <- lookupEnv "ANTHROPIC_MODEL"
    installed <- maybe (pure Nothing) installedOllamaModels mHttpMgr
    let numCtx0 = fromMaybe defaultNumCtx mNumCtx
        toolLimit0 = fromMaybe defaultToolLimit mToolLimit
        provider =
            fromMaybe (defaultProvider installed (isJust mApiKey)) mSavedProvider
        isOllama = provider == ollamaProviderId
        defaultModel
            | isOllama = T.unpack (chooseOllamaModel installed Nothing)
            | otherwise = "claude-sonnet-4-20250514"
        modelPref
            | isOllama = Just (T.unpack (chooseOllamaModel installed mSavedModel))
            | otherwise = envModel <|> fmap T.unpack mSavedModel
        apiModel = fromMaybe defaultModel modelPref
        env =
            Environment
                { envWorkDir = absWork
                , envTmpDir = tmpDir
                , envReplProjectDir = replDir
                , envReplProjectLock = replLock
                , envGlobalDeps = globalDeps
                , envLocalPackages = localAbs
                , envDebugLog = debug
                , envAnthropicKey = T.pack <$> mApiKey
                , envAnthropicModel = T.pack apiModel
                }
    mAIStore <- initialAIStore mHttpMgr provider isOllama mApiKey apiModel numCtx0
    aiVar <- newMVar mAIStore
    cliSessionsVar <- newMVar M.empty
    App env
        <$> newNotebookStore
        <*> newEventBus
        <*> newSessionManager
        <*> newDependencyTracker
        <*> newWidgetStore
        <*> newBridgeStore
        <*> newIORef Nothing
        <*> newIORef Nothing
        <*> newCellCacheState
        <*> pure aiVar
        <*> pure mHttpMgr
        <*> pure mAiToken
        <*> pure cliSessionsVar
        <*> newIORef False
        <*> newIORef Nothing
        <*> newIORef RunReactive
        <*> newIORef numCtx0
        <*> newIORef toolLimit0
        <*> newDisposables
        <*> newHistoryStore absWork
        <*> newIORef Nothing

initialAIStore ::
    Maybe Manager ->
    Text ->
    Bool ->
    Maybe String ->
    String ->
    Int ->
    IO (Maybe AIStore)
initialAIStore mHttpMgr provider isOllama mApiKey apiModel numCtx = case mHttpMgr of
    Just mgr
        | isOllama || isJust mApiKey -> do
            let cfg =
                    AnthropicConfig
                        { acApiKey = maybe "" T.pack mApiKey
                        , acModel = T.pack apiModel
                        , acBaseUrl = "https://api.anthropic.com"
                        }
            store <- newAIStore cfg mgr
            setAIProvider store (buildProvider mgr provider cfg numCtx)
            pure (Just store)
    _ -> pure Nothing

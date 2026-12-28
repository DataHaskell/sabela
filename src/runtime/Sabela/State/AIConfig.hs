{-# LANGUAGE OverloadedStrings #-}

module Sabela.State.AIConfig (
    AIConfigUpdate (..),
    configureAI,
    updateAIConfig,
    getAINumCtx,
    getAIToolLimit,
    persistConfig,
) where

import Control.Applicative ((<|>))
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BS
import Data.IORef (readIORef, writeIORef)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (Manager)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

import Sabela.AI.Store (
    getAISpec,
    newAIStoreWith,
    setAIProvider,
    setAISpec,
 )
import Sabela.LLM.Ollama.Client (fetchModelTags)
import Sabela.LLM.Provider (
    ProviderDialect (..),
    ProviderSpec (..),
    defaultBaseUrlFor,
    defaultModelForDialect,
    dialectRequiresApiKey,
    parseDialect,
 )
import Sabela.LLM.Registry (buildModelProvider)
import Sabela.LLM.Resolve (
    ProviderInputs (..),
    cleanUrlText,
    inferDialectFromModel,
    inferDialectFromUrl,
    parseModelTarget,
    readEnvProviderInputs,
    resolveProviderSpec,
 )
import Sabela.State.App (App (..), getAIStore, setAIStore)
import Sabela.State.Config (specConfigJson)
import Sabela.State.Environment (Environment (..))
import Sabela.State.OllamaModels (chooseOllamaModel)

data AIConfigUpdate = AIConfigUpdate
    { aicuApiKey :: Maybe Text
    , aicuModel :: Maybe Text
    , aicuProvider :: Maybe Text
    , aicuBaseUrl :: Maybe Text
    , aicuNumCtx :: Maybe Int
    , aicuToolLimit :: Maybe Int
    }

getAINumCtx :: App -> IO Int
getAINumCtx = readIORef . appAINumCtx

getAIToolLimit :: App -> IO Int
getAIToolLimit = readIORef . appAIToolLimit

configureAI :: App -> Text -> IO (Either Text ())
configureAI app apiKey =
    updateAIConfig
        app
        AIConfigUpdate
            { aicuApiKey = Just apiKey
            , aicuModel = Nothing
            , aicuProvider = Nothing
            , aicuBaseUrl = Nothing
            , aicuNumCtx = Nothing
            , aicuToolLimit = Nothing
            }

updateAIConfig :: App -> AIConfigUpdate -> IO (Either Text ())
updateAIConfig app upd = case appHttpMgr app of
    Nothing -> pure (Left "No HTTP manager available")
    Just mgr -> do
        envInp <- readEnvProviderInputs
        mStore <- getAIStore app
        oldSpec <- maybe (pure Nothing) (fmap Just . getAISpec) mStore
        (numCtx, limit) <- applyKnobs
        newSpec <- mergeSpec mgr envInp oldSpec numCtx
        if dialectRequiresApiKey (psDialect newSpec) && isNothing (psApiKey newSpec)
            then pure (Left "apiKey is required for first-time setup")
            else do
                let provider = buildModelProvider mgr newSpec
                case mStore of
                    Nothing -> do
                        store <- newAIStoreWith newSpec mgr
                        setAIProvider store provider
                        setAIStore app (Just store)
                    Just store -> do
                        setAISpec store newSpec
                        setAIProvider store provider
                persistConfig app newSpec limit
                pure (Right ())
  where
    applyKnobs = do
        curNumCtx <- readIORef (appAINumCtx app)
        curLimit <- readIORef (appAIToolLimit app)
        let numCtx = fromMaybe curNumCtx (aicuNumCtx upd)
            limit = fromMaybe curLimit (aicuToolLimit upd)
        writeIORef (appAINumCtx app) numCtx
        writeIORef (appAIToolLimit app) limit
        pure (numCtx, limit)
    mergeSpec mgr envInp mOld numCtx = do
        let defSpec = envDefaultSpec (appEnv app)
            (mPrefixDialect, strippedModel) =
                maybe (Nothing, "") parseModelTarget (nonEmpty (aicuModel upd))
            givenModel =
                if T.null strippedModel then Nothing else Just strippedModel
            explicitDialect =
                (nonEmpty (aicuProvider upd) >>= parseDialect)
                    <|> mPrefixDialect
                    <|> (nonEmpty (aicuBaseUrl upd) >>= inferDialectFromUrl)
                    <|> (givenModel >>= inferDialectFromModel)
            dialect =
                fromMaybe
                    (maybe (psDialect defSpec) psDialect mOld)
                    explicitDialect
            sameDialect = fmap psDialect mOld == Just dialect
            envSpec =
                resolveProviderSpec
                    envInp
                        { piProvider = Just (dialectName dialect)
                        , piBaseUrl = nonEmpty (aicuBaseUrl upd)
                        , piApiKey = nonEmpty (aicuApiKey upd)
                        , piNumCtx = Just numCtx
                        }
            baseUrl =
                fromMaybe (psBaseUrl envSpec) $
                    (cleanUrlText <$> nonEmpty (aicuBaseUrl upd))
                        <|> (if sameDialect then psBaseUrl <$> mOld else Nothing)
            apiKey =
                nonEmpty (aicuApiKey upd)
                    <|> (mOld >>= psApiKey)
                    <|> psApiKey envSpec
        model <- case givenModel of
            Just m -> pure m
            Nothing
                | sameDialect, Just old <- mOld -> pure (psModel old)
                | otherwise -> pickDefaultModel mgr dialect baseUrl defSpec
        pure
            ProviderSpec
                { psDialect = dialect
                , psModel = model
                , psBaseUrl = baseUrl
                , psApiKey = apiKey
                , psNumCtx = numCtx
                , psThink = False
                , psSeed = Nothing
                }
    pickDefaultModel ::
        Manager -> ProviderDialect -> Text -> ProviderSpec -> IO Text
    pickDefaultModel mgr OllamaDialect baseUrl _ = do
        installed <- fetchModelTags mgr (T.unpack baseUrl)
        pure (chooseOllamaModel installed Nothing)
    pickDefaultModel _ AnthropicDialect _ defSpec
        | psDialect defSpec == AnthropicDialect = pure (psModel defSpec)
    pickDefaultModel _ dialect _ _ = pure (defaultModelForDialect dialect)
    dialectName OllamaDialect = "ollama"
    dialectName OpenAIDialect = "openai"
    dialectName AnthropicDialect = "anthropic"
    nonEmpty (Just t) | not (T.null (T.strip t)) = Just (T.strip t)
    nonEmpty _ = Nothing

persistConfig :: App -> ProviderSpec -> Int -> IO ()
persistConfig app spec toolLimit = do
    let configDir = envWorkDir (appEnv app) </> ".sabela"
        configFile = configDir </> "config.json"
    createDirectoryIfMissing True configDir
    BS.writeFile configFile (encode (specConfigJson spec toolLimit))

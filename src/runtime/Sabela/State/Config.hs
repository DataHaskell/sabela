{-# LANGUAGE OverloadedStrings #-}

module Sabela.State.Config (
    PersistedAIConfig (..),
    emptyPersistedConfig,
    ollamaProviderId,
    defaultOllamaModel,
    buildProvider,
    providerNameOf,
    defaultNumCtx,
    defaultToolLimit,
    specConfigJson,
    configJson,
    decodePersistedConfig,
    readConfigFile,
) where

import Control.Applicative ((<|>))
import Data.Aeson (
    Result (..),
    Value (..),
    eitherDecodeStrict,
    fromJSON,
    object,
    (.=),
 )
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (Manager)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Sabela.LLM.Provider (
    ModelProvider (..),
    ProviderDialect (..),
    ProviderSpec (..),
    defaultBaseUrlFor,
    defaultModelForDialect,
    dialectId,
    parseDialect,
 )
import Sabela.LLM.Registry (buildModelProvider)

data PersistedAIConfig = PersistedAIConfig
    { pacProvider :: Maybe Text
    , pacModel :: Maybe Text
    , pacBaseUrl :: Maybe Text
    , pacApiKey :: Maybe Text
    , pacNumCtx :: Maybe Int
    , pacToolLimit :: Maybe Int
    }
    deriving (Eq, Show)

emptyPersistedConfig :: PersistedAIConfig
emptyPersistedConfig =
    PersistedAIConfig Nothing Nothing Nothing Nothing Nothing Nothing

ollamaProviderId :: Text
ollamaProviderId = dialectId OllamaDialect

defaultOllamaModel :: Text
defaultOllamaModel = defaultModelForDialect OllamaDialect

defaultNumCtx :: Int
defaultNumCtx = 32768

defaultToolLimit :: Int
defaultToolLimit = 25

buildProvider :: Manager -> ProviderSpec -> ModelProvider
buildProvider = buildModelProvider

providerNameOf :: ModelProvider -> Text
providerNameOf = dialectId . mpDialect

-- | Encode a generic 'ProviderSpec' and tool limit for @.sabela/config.json@.
specConfigJson :: ProviderSpec -> Int -> Value
specConfigJson spec toolLimit =
    object
        [ "provider" .= dialectId (psDialect spec)
        , "model" .= psModel spec
        , "baseUrl" .= psBaseUrl spec
        , "apiKey" .= fromMaybe "" (psApiKey spec)
        , "numCtx" .= psNumCtx spec
        , "toolLimit" .= toolLimit
        ]

configJson :: Text -> Text -> Text -> Int -> Int -> Value
configJson key model provider numCtx =
    specConfigJson
        ProviderSpec
            { psDialect = d
            , psModel = model
            , psBaseUrl = defaultBaseUrlFor d
            , psApiKey = if T.null key then Nothing else Just key
            , psNumCtx = numCtx
            , psThink = False
            , psSeed = Nothing
            }
  where
    d = fromMaybe OllamaDialect (parseDialect provider)

-- | Decode @.sabela/config.json@, accepting both generic and legacy keys.
decodePersistedConfig :: Value -> PersistedAIConfig
decodePersistedConfig (Object obj) =
    PersistedAIConfig
        { pacProvider = strField "provider"
        , pacModel = strField "model" <|> strField "anthropicModel"
        , pacBaseUrl = strField "baseUrl"
        , pacApiKey = strField "apiKey" <|> strField "anthropicKey"
        , pacNumCtx = intField "numCtx"
        , pacToolLimit = intField "toolLimit"
        }
  where
    strField k = case KM.lookup (Key.fromText k) obj of
        Just (String s) | not (T.null s) -> Just s
        _ -> Nothing
    intField k = KM.lookup (Key.fromText k) obj >>= jsonInt
decodePersistedConfig _ = emptyPersistedConfig

readConfigFile :: FilePath -> IO PersistedAIConfig
readConfigFile workDir = do
    let configFile = workDir </> ".sabela" </> "config.json"
    exists <- doesFileExist configFile
    if not exists
        then pure emptyPersistedConfig
        else do
            bs <- BS.readFile configFile
            pure $ case eitherDecodeStrict bs of
                Right v -> decodePersistedConfig v
                Left _ -> emptyPersistedConfig

jsonInt :: Value -> Maybe Int
jsonInt v = case fromJSON v of
    Success i -> Just i
    Error _ -> Nothing

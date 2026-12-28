{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Sabela.LLM.Ollama.Client (
    ToolCall (..),
    Turn (..),
    ParseFailure (..),
    ParseFailureClass (..),
    OllamaReqOpts (..),
    ModelProbe (..),
    turnThinking,
    ollamaBaseUrl,
    resolveApiKey,
    probeCatalogAt,
    probeModelTags,
    fetchModelTags,
    chat,
    chatWith,
    chatWithParsed,
    chatWithSpec,
    chatSeeded,
    chatRequestBody,
    chatRequestBodyFor,
    parseTurn,
    parseTurnWithTools,
    rawWithCalls,
    repairJsonEscapes,
    recoverFromError,
    recoverFromContent,
) where

import Control.Applicative ((<|>))
import Control.Exception (SomeException, try)
import Data.Aeson (Value (..), encode)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (
    Manager,
    RequestBody (RequestBodyLBS),
    checkResponse,
    httpLbs,
    method,
    parseRequest,
    requestBody,
    requestHeaders,
    responseBody,
    responseStatus,
    responseTimeout,
    responseTimeoutMicro,
 )
import Network.HTTP.Types.Status (statusCode)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

import Sabela.LLM.Ollama.Client.Parse (
    ParseFailure (..),
    ParseFailureClass (..),
    parseTurnWithTools,
 )
import Sabela.LLM.Ollama.Client.Repair (
    parseTurn,
    recoverFromContent,
    recoverFromError,
    repairJsonEscapes,
 )
import Sabela.LLM.Ollama.Client.Types (ToolCall (..), Turn (..), rawWithCalls)
import Sabela.LLM.Ollama.Client.Wire (
    OllamaReqOpts (..),
    bearerHeader,
    chatEndpoint,
    chatRequestBody,
    chatRequestBodyFor,
    decodeModelTags,
    isOpenAIBase,
    modelsEndpoint,
    normalizeBaseUrl,
    openAiRequestBody,
 )
import Sabela.LLM.Provider (
    ModelCatalog (..),
    ModelInfo (..),
    ProviderDialect (..),
    ProviderSpec (..),
 )

data ModelProbe
    = ProbeModels [Text]
    | ProbeUnauthorized
    | ProbeUnreachable
    deriving (Eq, Show)

turnThinking :: Turn -> Text
turnThinking turn = case turnRaw turn of
    Object fields -> textField "thinking" fields
    _ -> ""

ollamaBaseUrl :: IO String
ollamaBaseUrl = normalizeBaseUrl <$> lookupEnv "OLLAMA_HOST"

resolveApiKey :: IO (Maybe String)
resolveApiKey = do
    llm <- nonBlank <$> lookupEnv "LLM_API_KEY"
    inf <- nonBlank <$> lookupEnv "INFERENCE_API_KEY"
    oai <- nonBlank <$> lookupEnv "OPENAI_API_KEY"
    oll <- nonBlank <$> lookupEnv "OLLAMA_API_KEY"
    pure (llm <|> inf <|> oai <|> oll)
  where
    nonBlank (Just s) | not (all isSpace s) = Just s
    nonBlank _ = Nothing

-- | Probe the model catalog at @base@ using optional bearer key @mKey@.
probeCatalogAt ::
    Manager -> ProviderDialect -> String -> Maybe String -> IO ModelCatalog
probeCatalogAt mgr dialect base mKey = do
    let useOai = dialect == OpenAIDialect || isOpenAIBase base
        url =
            if useOai && not (isOpenAIBase base)
                then base <> "/models"
                else modelsEndpoint base
        desc = if useOai then "available" else "installed"
    er <- try (parseRequest url)
    case er of
        Left (_ :: SomeException) -> pure CatalogUnreachable
        Right req0 -> do
            let req =
                    req0
                        { requestHeaders = bearerHeader mKey
                        , responseTimeout = responseTimeoutMicro 3000000
                        , checkResponse = \_ _ -> pure ()
                        }
            res <- try (httpLbs req mgr)
            pure $ case res of
                Left (_ :: SomeException) -> CatalogUnreachable
                Right resp ->
                    let code = statusCode (responseStatus resp)
                     in if code == 401 || code == 403
                            then CatalogUnauthorized
                            else
                                if code >= 200 && code < 300
                                    then
                                        maybe
                                            CatalogUnreachable
                                            (CatalogModels . map (\t -> ModelInfo t t desc))
                                            (decodeModelTags (responseBody resp))
                                    else CatalogUnreachable

-- | Probe available model tags from @/api/tags@ or @/v1/models@.
probeModelTags :: Manager -> String -> IO ModelProbe
probeModelTags mgr base = do
    apiKey <- resolveApiKey
    let dialect = if isOpenAIBase base then OpenAIDialect else OllamaDialect
    cat <- probeCatalogAt mgr dialect base apiKey
    pure $ case cat of
        CatalogModels ms -> ProbeModels (map miId ms)
        CatalogUnauthorized -> ProbeUnauthorized
        CatalogUnreachable -> ProbeUnreachable

fetchModelTags :: Manager -> String -> IO (Maybe [Text])
fetchModelTags mgr base = do
    probe <- probeModelTags mgr base
    pure $ case probe of
        ProbeModels tags -> Just tags
        _ -> Nothing

chat :: Manager -> Text -> [Value] -> [Value] -> IO (Either Text Turn)
chat = chatSeeded False Nothing

chatWith ::
    Int -> Manager -> Text -> [Value] -> [Value] -> IO (Either Text Turn)
chatWith numCtx mgr model messages tools =
    mapLeft pfReprompt <$> chatWithParsed numCtx mgr model messages tools

chatWithParsed ::
    Int -> Manager -> Text -> [Value] -> [Value] -> IO (Either ParseFailure Turn)
chatWithParsed = chatCore False Nothing

chatSeeded ::
    Bool ->
    Maybe Int ->
    Manager ->
    Text ->
    [Value] ->
    [Value] ->
    IO (Either Text Turn)
chatSeeded think seed mgr model messages tools = do
    numCtx <- fromMaybe 32768 . (>>= readMaybe) <$> lookupEnv "OLLAMA_NUM_CTX"
    mapLeft pfReprompt <$> chatCore think seed numCtx mgr model messages tools

-- | Run one chat turn configured by a 'ProviderSpec' (Ollama or OpenAI dialect).
chatWithSpec ::
    Manager -> ProviderSpec -> [Value] -> [Value] -> IO (Either ParseFailure Turn)
chatWithSpec mgr spec messages tools = do
    keepAlive <- T.pack . fromMaybe "30m" <$> lookupEnv "OLLAMA_KEEP_ALIVE"
    temp <- fromMaybe 0.4 . (>>= readMaybe) <$> lookupEnv "OLLAMA_TEMPERATURE"
    envKey <- resolveApiKey
    let base = normalizeBaseUrl (Just (T.unpack (psBaseUrl spec)))
        useOai = psDialect spec == OpenAIDialect || isOpenAIBase base
        endpoint =
            if useOai && not (isOpenAIBase base)
                then base <> "/chat/completions"
                else chatEndpoint base
        opts = OllamaReqOpts (psThink spec) (psSeed spec) keepAlive (psNumCtx spec) temp
        body =
            if useOai
                then openAiRequestBody temp (psSeed spec) (psModel spec) messages tools
                else chatRequestBody opts (psModel spec) messages tools
    requestChatAt mgr endpoint ((T.unpack <$> psApiKey spec) <|> envKey) body tools

chatCore ::
    Bool ->
    Maybe Int ->
    Int ->
    Manager ->
    Text ->
    [Value] ->
    [Value] ->
    IO (Either ParseFailure Turn)
chatCore think seed numCtx mgr model messages tools = do
    base <- ollamaBaseUrl
    apiKey <- resolveApiKey
    keepAlive <- T.pack . fromMaybe "30m" <$> lookupEnv "OLLAMA_KEEP_ALIVE"
    temp <- fromMaybe 0.4 . (>>= readMaybe) <$> lookupEnv "OLLAMA_TEMPERATURE"
    let opts = OllamaReqOpts think seed keepAlive numCtx temp
    requestChatAt
        mgr
        (chatEndpoint base)
        apiKey
        (chatRequestBodyFor base opts model messages tools)
        tools

requestChatAt ::
    Manager ->
    String ->
    Maybe String ->
    Value ->
    [Value] ->
    IO (Either ParseFailure Turn)
requestChatAt mgr endpoint apiKey body tools = do
    parsed <- try (parseRequest endpoint)
    case parsed of
        Left (err :: SomeException) -> pure (Left (transportFailure err))
        Right initial -> do
            let request =
                    initial
                        { method = "POST"
                        , requestHeaders = ("content-type", "application/json") : bearerHeader apiKey
                        , requestBody = RequestBodyLBS (encode body)
                        , responseTimeout = responseTimeoutMicro 600000000
                        , checkResponse = \_ _ -> pure ()
                        }
            response <- try (httpLbs request mgr)
            pure $ case response of
                Left (err :: SomeException) -> Left (transportFailure err)
                Right result -> parseTurnWithTools tools (responseBody result)

textField :: Text -> KM.KeyMap Value -> Text
textField key fields = case KM.lookup (K.fromText key) fields of
    Just (String value) -> value
    _ -> ""

transportFailure :: SomeException -> ParseFailure
transportFailure err = ParseFailure TransportFailure (T.pack (show err)) (T.pack (show err)) Nothing

mapLeft :: (a -> b) -> Either a c -> Either b c
mapLeft f = either (Left . f) Right

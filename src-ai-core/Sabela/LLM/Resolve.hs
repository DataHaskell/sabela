{-# LANGUAGE OverloadedStrings #-}

{- | Pure resolution of 'ProviderSpec' from CLI flags, persisted settings, and
environment variables. Infers dialect from URL or model prefix when omitted.
-}
module Sabela.LLM.Resolve (
    ProviderInputs (..),
    emptyProviderInputs,
    parseModelTarget,
    inferDialectFromUrl,
    inferDialectFromModel,
    cleanUrlText,
    resolveProviderSpec,
    readEnvProviderInputs,
) where

import Control.Applicative ((<|>))
import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

import Sabela.LLM.Provider (
    ProviderDialect (..),
    ProviderSpec (..),
    defaultBaseUrlFor,
    defaultModelForDialect,
    parseDialect,
 )

data ProviderInputs = ProviderInputs
    { piProvider :: Maybe Text
    , piModel :: Maybe Text
    , piBaseUrl :: Maybe Text
    , piApiKey :: Maybe Text
    , piNumCtx :: Maybe Int
    , piThink :: Bool
    , piSeed :: Maybe Int
    , piEnvProvider :: Maybe Text
    , piEnvModel :: Maybe Text
    , piEnvBaseUrl :: Maybe Text
    , piEnvApiKey :: Maybe Text
    , piAnthropicKey :: Maybe Text
    , piAnthropicBaseUrl :: Maybe Text
    , piAnthropicModel :: Maybe Text
    , piOpenAIKey :: Maybe Text
    , piOpenAIBaseUrl :: Maybe Text
    , piInferenceKey :: Maybe Text
    , piOllamaHost :: Maybe Text
    , piOllamaKey :: Maybe Text
    , piOllamaNumCtx :: Maybe Int
    }
    deriving (Eq, Show)

emptyProviderInputs :: ProviderInputs
emptyProviderInputs =
    ProviderInputs
        { piProvider = Nothing
        , piModel = Nothing
        , piBaseUrl = Nothing
        , piApiKey = Nothing
        , piNumCtx = Nothing
        , piThink = False
        , piSeed = Nothing
        , piEnvProvider = Nothing
        , piEnvModel = Nothing
        , piEnvBaseUrl = Nothing
        , piEnvApiKey = Nothing
        , piAnthropicKey = Nothing
        , piAnthropicBaseUrl = Nothing
        , piAnthropicModel = Nothing
        , piOpenAIKey = Nothing
        , piOpenAIBaseUrl = Nothing
        , piInferenceKey = Nothing
        , piOllamaHost = Nothing
        , piOllamaKey = Nothing
        , piOllamaNumCtx = Nothing
        }

{- | Split a @<dialect>:<model>@ target when the prefix is a recognized dialect,
leaving Ollama tags (@gpt-oss:20b@) and org-slashed IDs (@openai/...@) intact.
-}
parseModelTarget :: Text -> (Maybe ProviderDialect, Text)
parseModelTarget raw =
    let trimmed = T.strip raw
        (prefix, rest) = T.breakOn ":" trimmed
     in case T.stripPrefix ":" rest of
            Just modelRest
                | not (T.null modelRest)
                , Just d <- parseDialect prefix ->
                    (Just d, modelRest)
            _ -> (Nothing, trimmed)

inferDialectFromUrl :: Text -> Maybe ProviderDialect
inferDialectFromUrl raw =
    let u = T.toLower (cleanUrlText raw)
     in if T.null u
            then Nothing
            else
                if "anthropic.com" `T.isInfixOf` u
                    then Just AnthropicDialect
                    else
                        if "/v1" `T.isSuffixOf` u
                            then Just OpenAIDialect
                            else Just OllamaDialect

inferDialectFromModel :: Text -> Maybe ProviderDialect
inferDialectFromModel raw =
    let m = T.toLower (T.strip raw)
     in if "claude-" `T.isPrefixOf` m
            then Just AnthropicDialect
            else
                if any (`T.isPrefixOf` m) ["gpt-4", "o1-", "o3-", "o4-"]
                    then Just OpenAIDialect
                    else Nothing

-- | Trim whitespace and trailing slashes, adding @http://@ to bare host:port.
cleanUrlText :: Text -> Text
cleanUrlText raw =
    let s = T.dropWhileEnd (== '/') (T.strip raw)
     in if T.null s
            then ""
            else
                if "://" `T.isInfixOf` s
                    then s
                    else "http://" <> s

-- | Resolve a complete 'ProviderSpec' deterministically from explicit + env inputs.
resolveProviderSpec :: ProviderInputs -> ProviderSpec
resolveProviderSpec inp =
    ProviderSpec
        { psDialect = dialect
        , psModel = model
        , psBaseUrl = baseUrl
        , psApiKey = apiKey
        , psNumCtx = numCtx
        , psThink = piThink inp
        , psSeed = piSeed inp
        }
  where
    rawModelInput = nonBlank (piModel inp) <|> nonBlank (piEnvModel inp)
    (mModelDialect, strippedModel) =
        maybe (Nothing, "") parseModelTarget rawModelInput
    explicitDialect =
        (nonBlank (piProvider inp) >>= parseDialect)
            <|> (nonBlank (piEnvProvider inp) >>= parseDialect)
    anyUrlHint =
        nonBlank (piBaseUrl inp)
            <|> nonBlank (piEnvBaseUrl inp)
            <|> nonBlank (piOpenAIBaseUrl inp)
            <|> nonBlank (piAnthropicBaseUrl inp)
            <|> nonBlank (piOllamaHost inp)
    dialect =
        fromMaybe OllamaDialect $
            explicitDialect
                <|> mModelDialect
                <|> (anyUrlHint >>= inferDialectFromUrl)
                <|> (if T.null strippedModel then Nothing else inferDialectFromModel strippedModel)
    baseUrl =
        let chosen =
                nonBlank (piBaseUrl inp)
                    <|> nonBlank (piEnvBaseUrl inp)
                    <|> dialectEnvUrl dialect
         in maybe (defaultBaseUrlFor dialect) cleanUrlText chosen
    dialectEnvUrl AnthropicDialect = nonBlank (piAnthropicBaseUrl inp)
    dialectEnvUrl OpenAIDialect =
        nonBlank (piOpenAIBaseUrl inp) <|> v1Url (piOllamaHost inp)
    dialectEnvUrl OllamaDialect = nonV1Url (piOllamaHost inp)
    v1Url mu = do
        u <- nonBlank mu
        if inferDialectFromUrl u == Just OpenAIDialect then Just u else Nothing
    nonV1Url mu = do
        u <- nonBlank mu
        if inferDialectFromUrl u == Just OpenAIDialect then Nothing else Just u
    apiKey =
        nonBlank (piApiKey inp)
            <|> nonBlank (piEnvApiKey inp)
            <|> dialectEnvKey dialect
    dialectEnvKey AnthropicDialect = nonBlank (piAnthropicKey inp)
    dialectEnvKey OpenAIDialect =
        nonBlank (piInferenceKey inp)
            <|> nonBlank (piOpenAIKey inp)
            <|> nonBlank (piOllamaKey inp)
    dialectEnvKey OllamaDialect =
        nonBlank (piOllamaKey inp) <|> nonBlank (piInferenceKey inp)
    model
        | not (T.null strippedModel) = strippedModel
        | AnthropicDialect <- dialect
        , Just m <- nonBlank (piAnthropicModel inp) =
            m
        | otherwise = defaultModelForDialect dialect
    numCtx =
        fromMaybe 32768 (piNumCtx inp <|> piOllamaNumCtx inp)

readEnvProviderInputs :: IO ProviderInputs
readEnvProviderInputs = do
    eProv <- envTxt "LLM_PROVIDER"
    eModel <- envTxt "LLM_MODEL"
    eBase <- envTxt "LLM_BASE_URL"
    eKey <- envTxt "LLM_API_KEY"
    aKey <- envTxt "ANTHROPIC_API_KEY"
    aBase <- envTxt "ANTHROPIC_BASE_URL"
    aModel <- envTxt "ANTHROPIC_MODEL"
    oKey <- envTxt "OPENAI_API_KEY"
    oBase <- envTxt "OPENAI_BASE_URL"
    iKey <- envTxt "INFERENCE_API_KEY"
    olHost <- envTxt "OLLAMA_HOST"
    olKey <- envTxt "OLLAMA_API_KEY"
    olCtx <- (>>= readMaybe) <$> lookupEnv "OLLAMA_NUM_CTX"
    pure
        emptyProviderInputs
            { piEnvProvider = eProv
            , piEnvModel = eModel
            , piEnvBaseUrl = eBase
            , piEnvApiKey = eKey
            , piAnthropicKey = aKey
            , piAnthropicBaseUrl = aBase
            , piAnthropicModel = aModel
            , piOpenAIKey = oKey
            , piOpenAIBaseUrl = oBase
            , piInferenceKey = iKey
            , piOllamaHost = olHost
            , piOllamaKey = olKey
            , piOllamaNumCtx = olCtx
            }
  where
    envTxt name = (>>= (nonBlank . Just . T.pack)) <$> lookupEnv name

nonBlank :: Maybe Text -> Maybe Text
nonBlank (Just t)
    | not (all isSpace (T.unpack t)) = Just (T.strip t)
nonBlank _ = Nothing

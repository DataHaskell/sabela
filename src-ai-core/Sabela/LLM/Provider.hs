{-# LANGUAGE OverloadedStrings #-}

{- | Core LLM provider handle and dialect algebra. Every backend is configured
by a 'ProviderSpec' and accessed uniformly through 'ModelProvider'.
-}
module Sabela.LLM.Provider (
    ProviderDialect (..),
    allDialects,
    dialectId,
    dialectLabel,
    parseDialect,
    defaultBaseUrlFor,
    defaultModelForDialect,
    dialectRequiresApiKey,
    dialectSupportsNumCtx,
    ModelInfo (..),
    knownAnthropicModels,
    ModelCatalog (..),
    ProviderSpec (..),
    defaultProviderSpec,
    ProviderCaps (..),
    ChunkSink (..),
    CompletionRequest (..),
    ModelProvider (..),
) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Text (Text)
import qualified Data.Text as T

import Sabela.LLM.Cancel (CancelToken)
import Sabela.LLM.Completion (Completion)
import Sabela.LLM.Message (Message)
import Sabela.LLM.Tool (ToolSpec)

data ProviderDialect
    = OllamaDialect
    | OpenAIDialect
    | AnthropicDialect
    deriving (Bounded, Enum, Eq, Ord, Show)

allDialects :: [ProviderDialect]
allDialects = [minBound .. maxBound]

dialectId :: ProviderDialect -> Text
dialectId OllamaDialect = "ollama"
dialectId OpenAIDialect = "openai"
dialectId AnthropicDialect = "anthropic"

dialectLabel :: ProviderDialect -> Text
dialectLabel OllamaDialect = "Ollama"
dialectLabel OpenAIDialect = "OpenAI-compatible (/v1)"
dialectLabel AnthropicDialect = "Anthropic (Claude)"

parseDialect :: Text -> Maybe ProviderDialect
parseDialect raw = case T.toLower (T.strip raw) of
    "ollama" -> Just OllamaDialect
    "openai" -> Just OpenAIDialect
    "openai-compat" -> Just OpenAIDialect
    "v1" -> Just OpenAIDialect
    "anthropic" -> Just AnthropicDialect
    "claude" -> Just AnthropicDialect
    _ -> Nothing

defaultBaseUrlFor :: ProviderDialect -> Text
defaultBaseUrlFor OllamaDialect = "http://localhost:11434"
defaultBaseUrlFor OpenAIDialect = "https://api.openai.com/v1"
defaultBaseUrlFor AnthropicDialect = "https://api.anthropic.com"

defaultModelForDialect :: ProviderDialect -> Text
defaultModelForDialect OllamaDialect = "gpt-oss:20b"
defaultModelForDialect OpenAIDialect = "gpt-4.1"
defaultModelForDialect AnthropicDialect = "claude-sonnet-4-6"

dialectRequiresApiKey :: ProviderDialect -> Bool
dialectRequiresApiKey AnthropicDialect = True
dialectRequiresApiKey OllamaDialect = False
dialectRequiresApiKey OpenAIDialect = False

dialectSupportsNumCtx :: ProviderDialect -> Bool
dialectSupportsNumCtx OllamaDialect = True
dialectSupportsNumCtx OpenAIDialect = False
dialectSupportsNumCtx AnthropicDialect = False

data ModelInfo = ModelInfo
    { miId :: Text
    , miLabel :: Text
    , miDescription :: Text
    }
    deriving (Eq, Show)

instance ToJSON ModelInfo where
    toJSON m =
        object
            [ "id" .= miId m
            , "label" .= miLabel m
            , "description" .= miDescription m
            ]

knownAnthropicModels :: [ModelInfo]
knownAnthropicModels =
    [ ModelInfo
        "claude-haiku-4-5-20251001"
        "Haiku 4.5"
        "Fast + cheap; best for high-frequency iteration"
    , ModelInfo
        "claude-sonnet-4-6"
        "Sonnet 4.6"
        "Recommended balance of speed and capability"
    , ModelInfo
        "claude-opus-4-7"
        "Opus 4.7"
        "Most capable; slower; use for hard reasoning"
    , ModelInfo
        "claude-sonnet-4-20250514"
        "Sonnet 4 (legacy)"
        "Original default"
    ]

data ModelCatalog
    = CatalogModels [ModelInfo]
    | CatalogUnauthorized
    | CatalogUnreachable
    deriving (Eq, Show)

data ProviderSpec = ProviderSpec
    { psDialect :: ProviderDialect
    , psModel :: Text
    , psBaseUrl :: Text
    , psApiKey :: Maybe Text
    , psNumCtx :: Int
    , psThink :: Bool
    , psSeed :: Maybe Int
    }
    deriving (Eq, Show)

defaultProviderSpec :: ProviderDialect -> ProviderSpec
defaultProviderSpec d =
    ProviderSpec
        { psDialect = d
        , psModel = defaultModelForDialect d
        , psBaseUrl = defaultBaseUrlFor d
        , psApiKey = Nothing
        , psNumCtx = 32768
        , psThink = False
        , psSeed = Nothing
        }

data ProviderCaps = ProviderCaps
    { capStreaming :: Bool
    , capToolCallIds :: Bool
    , capPromptCache :: Bool
    }
    deriving (Eq, Show)

newtype ChunkSink = ChunkSink {onTextDelta :: Text -> IO ()}

data CompletionRequest = CompletionRequest
    { crSystem :: [Text]
    , crMessages :: [Message]
    , crTools :: [ToolSpec]
    , crMaxTokens :: Int
    }

data ModelProvider = ModelProvider
    { mpName :: Text
    , mpDialect :: ProviderDialect
    , mpSpec :: ProviderSpec
    , mpCaps :: ProviderCaps
    , mpComplete ::
        CompletionRequest ->
        CancelToken ->
        ChunkSink ->
        IO (Either Text Completion)
    , mpListModels :: IO ModelCatalog
    }

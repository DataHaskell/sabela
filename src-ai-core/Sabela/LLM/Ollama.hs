{-# LANGUAGE OverloadedStrings #-}

module Sabela.LLM.Ollama (
    ollamaProvider,
    ollamaProviderFromSpec,
    openAIProviderFromSpec,
    ollamaParseRetries,
    turnToCompletion,
    renderMessage,
    renderTool,
) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import Data.Unique (hashUnique, newUnique)
import Network.HTTP.Client (Manager)

import Sabela.AI.Types (ToolOutcome, toolOutcomeIsError, toolOutcomeValue)
import Sabela.Ids (ToolCallId (..))
import Sabela.LLM.Completion (Completion (..), StopCondition (..))
import Sabela.LLM.Message (
    ContentPart (..),
    Message (..),
    Role (..),
    ToolCall (..),
    ToolResult (..),
 )
import qualified Sabela.LLM.Ollama.Client as C
import Sabela.LLM.Ollama.Client.Wire (normalizeBaseUrl)
import Sabela.LLM.Provider (
    CompletionRequest (..),
    ModelProvider (..),
    ProviderCaps (..),
    ProviderDialect (..),
    ProviderSpec (..),
    defaultProviderSpec,
    dialectId,
 )
import Sabela.LLM.Tool (ToolSpec (..))

ollamaProvider :: Manager -> Text -> Int -> ModelProvider
ollamaProvider mgr model numCtx =
    ollamaProviderFromSpec
        mgr
        (defaultProviderSpec OllamaDialect)
            { psModel = model
            , psNumCtx = numCtx
            }

ollamaProviderFromSpec :: Manager -> ProviderSpec -> ModelProvider
ollamaProviderFromSpec mgr spec =
    jsonChatProvider mgr (spec{psDialect = OllamaDialect}) False

openAIProviderFromSpec :: Manager -> ProviderSpec -> ModelProvider
openAIProviderFromSpec mgr spec =
    jsonChatProvider mgr (spec{psDialect = OpenAIDialect}) True

jsonChatProvider :: Manager -> ProviderSpec -> Bool -> ModelProvider
jsonChatProvider mgr spec hasCallIds =
    ModelProvider
        { mpName = tag <> ":" <> psModel spec
        , mpDialect = dialect
        , mpSpec = spec
        , mpCaps =
            ProviderCaps
                { capStreaming = False
                , capToolCallIds = hasCallIds
                , capPromptCache = False
                }
        , mpComplete = complete
        , mpListModels = listModels
        }
  where
    dialect = psDialect spec
    tag = dialectId dialect
    listModels = do
        envBase <- C.ollamaBaseUrl
        envKey <- C.resolveApiKey
        let rawBase = T.unpack (psBaseUrl spec)
            base =
                if dialect == OllamaDialect && rawBase == "http://localhost:11434"
                    then envBase
                    else normalizeBaseUrl (Just rawBase)
            key = (T.unpack <$> psApiKey spec) <|> envKey
        C.probeCatalogAt mgr dialect base key
    complete req _cancel _sink = do
        specWithEnv <- applyOllamaEnvFallback spec
        let msgs =
                renderSystem (crSystem req)
                    ++ concatMap renderMessage (crMessages req)
            tools = map renderTool (crTools req)
        result <- completeParsed specWithEnv ollamaParseRetries msgs tools
        case result of
            Left failure -> pure (Left (C.pfReprompt failure))
            Right turn -> do
                serial <- hashUnique <$> newUnique
                pure (Right (completionWithPrefix (tag <> "-" <> tShow serial <> "-") turn))
    completeParsed effSpec retries msgs tools = do
        result <- C.chatWithSpec mgr effSpec msgs tools
        case result of
            Left failure
                | retries > 0
                , C.pfClass failure /= C.TransportFailure ->
                    completeParsed
                        effSpec
                        (retries - 1)
                        (msgs ++ [parseFailureMessage failure])
                        tools
            _ -> pure result

applyOllamaEnvFallback :: ProviderSpec -> IO ProviderSpec
applyOllamaEnvFallback spec
    | psDialect spec == OllamaDialect
    , psBaseUrl spec == "http://localhost:11434" = do
        envBase <- C.ollamaBaseUrl
        pure spec{psBaseUrl = T.pack envBase}
    | otherwise = pure spec

ollamaParseRetries :: Int
ollamaParseRetries = 2

parseFailureMessage :: C.ParseFailure -> Value
parseFailureMessage failure =
    object
        [ "role" .= ("user" :: Text)
        , "content" .= C.pfReprompt failure
        ]

renderSystem :: [Text] -> [Value]
renderSystem blocks
    | T.null joined = []
    | otherwise = [object ["role" .= ("system" :: Text), "content" .= joined]]
  where
    joined = T.intercalate "\n\n" (filter (not . T.null) blocks)

renderMessage :: Message -> [Value]
renderMessage (Message role parts) = case role of
    System -> [roleMsg "system" (textOf parts)]
    User ->
        [toolResultMsg tr | ToolResultPart tr <- parts]
            ++ [roleMsg "user" (textOf parts) | not (T.null (textOf parts))]
    Assistant ->
        [ object $
            [ "role" .= ("assistant" :: Text)
            , "content" .= textOf parts
            ]
                ++ ["tool_calls" .= map callJson toolCalls | not (null toolCalls)]
        ]
  where
    toolCalls = [tc | ToolCallPart tc <- parts]
    roleMsg r c = object ["role" .= (r :: Text), "content" .= c]
    toolResultMsg tr =
        object
            [ "role" .= ("tool" :: Text)
            , "tool_name" .= trName tr
            , "tool_call_id" .= trFor tr
            , "content" .= outcomeText (trOutcome tr)
            ]
    callJson tc =
        object
            [ "id" .= tcId tc
            , "type" .= ("function" :: Text)
            , "function"
                .= object ["name" .= tcName tc, "arguments" .= tcInput tc]
            ]

textOf :: [ContentPart] -> Text
textOf parts = T.intercalate "\n" [t | TextPart t <- parts]

renderTool :: ToolSpec -> Value
renderTool spec =
    object
        [ "type" .= ("function" :: Text)
        , "function"
            .= object
                [ "name" .= toolName spec
                , "description" .= toolDescription spec
                , "parameters" .= toolSchema spec
                ]
        ]

turnToCompletion :: C.Turn -> Completion
turnToCompletion = completionWithPrefix "ollama-"

completionWithPrefix :: Text -> C.Turn -> Completion
completionWithPrefix prefix t =
    Completion
        { compParts = textParts ++ callParts
        , compStop = if null (C.turnCalls t) then Done else WantsTools
        , compUsage = mempty
        }
  where
    textParts = [TextPart (C.turnContent t) | not (T.null (C.turnContent t))]
    callParts =
        [ ToolCallPart
            ToolCall
                { tcId = ToolCallId (prefix <> tShow i)
                , tcName = C.tcName c
                , tcInput = C.tcArgs c
                }
        | (i, c) <- zip [0 :: Int ..] (C.turnCalls t)
        ]

outcomeText :: ToolOutcome -> Text
outcomeText o = prefix <> T.take outcomeCap (valueText (toolOutcomeValue o))
  where
    prefix = if toolOutcomeIsError o then "TOOL ERROR: " else ""

outcomeCap :: Int
outcomeCap = 6000

valueText :: Value -> Text
valueText (String s) = s
valueText v = TL.toStrict (TLE.decodeUtf8 (encode v))

tShow :: (Show a) => a -> Text
tShow = T.pack . show

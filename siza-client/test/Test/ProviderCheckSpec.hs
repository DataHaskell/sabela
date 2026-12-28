{-# LANGUAGE OverloadedStrings #-}

module Test.ProviderCheckSpec (providerCheckSpec) where

import Data.Aeson (Value (..), encode, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import qualified Data.Text as T
import Test.Hspec

import Sabela.LLM.Ollama.Client (ModelProbe (..))
import Sabela.LLM.Ollama.Client.Wire (
    bearerHeader,
    chatEndpoint,
    decodeModelTags,
    modelsEndpoint,
    normalizeBaseUrl,
    openAiRequestBody,
    toOpenAIMessages,
 )
import Sabela.LLM.Provider (
    ModelCatalog (..),
    ProviderDialect (..),
    ProviderSpec (..),
    defaultProviderSpec,
    knownAnthropicModels,
 )
import Siza.Agent.ProviderCheck (
    Preflight (..),
    classifyCatalog,
    classifyModel,
    classifyProbe,
    preflightMessage,
 )

providerCheckSpec :: Spec
providerCheckSpec = do
    describe "Siza.Agent.ProviderCheck model check" $ do
        it "accepts an exact tag" $
            classifyModel "qwen3.5:4b" tags `shouldBe` Ready
        it "accepts a bare name for its :latest tag" $
            classifyModel "qwen3.5-fast" tags `shouldBe` Ready
        it "reports a model the server has not pulled" $
            classifyModel "gpt-oss:20b" tags
                `shouldBe` MissingModel "gpt-oss:20b" tags
        it "names the pull command and the pulled models in the hint" $
            case preflightMessage (classifyModel "gpt-oss:20b" tags) base of
                Nothing -> expectationFailure "missing model passed preflight"
                Just msg -> do
                    msg `shouldSatisfy` T.isInfixOf "ollama pull gpt-oss:20b"
                    msg `shouldSatisfy` T.isInfixOf "qwen3.5-fast:latest"
        it "flags an empty store, the symptom of a wrong OLLAMA_MODELS" $
            case preflightMessage (classifyModel "qwen3.5-fast" []) base of
                Just msg -> msg `shouldSatisfy` T.isInfixOf "no models at all"
                Nothing -> expectationFailure "empty store passed preflight"

    describe "OpenAI-compatible /v1 endpoint routing and preflight" $ do
        it "defaults unset or blank OLLAMA_HOST to local Ollama" $ do
            normalizeBaseUrl Nothing `shouldBe` "http://localhost:11434"
            normalizeBaseUrl (Just "   ") `shouldBe` "http://localhost:11434"
        it "trims leading/trailing whitespace and trailing slashes" $
            normalizeBaseUrl (Just " https://api.inference.wandb.ai/v1/ ")
                `shouldBe` v1Base
        it "adds http:// to bare host:port values" $
            normalizeBaseUrl (Just "127.0.0.1:11434/")
                `shouldBe` "http://127.0.0.1:11434"
        it "routes native Ollama to /api/chat and /api/tags" $ do
            chatEndpoint base `shouldBe` "http://localhost:11434/api/chat"
            modelsEndpoint base `shouldBe` "http://localhost:11434/api/tags"
        it "routes /v1 hosts to /chat/completions and /models" $ do
            chatEndpoint v1Base
                `shouldBe` "https://api.inference.wandb.ai/v1/chat/completions"
            modelsEndpoint v1Base
                `shouldBe` "https://api.inference.wandb.ai/v1/models"
        it "normalizes Bearer authorization without doubling the prefix" $ do
            bearerHeader Nothing `shouldBe` []
            bearerHeader (Just "  ") `shouldBe` []
            bearerHeader (Just "sk-test")
                `shouldBe` [("authorization", "Bearer sk-test")]
            bearerHeader (Just "Bearer sk-test")
                `shouldBe` [("authorization", "Bearer sk-test")]
        it "decodes both Ollama /api/tags and OpenAI /v1/models payloads" $ do
            let ollamaBody =
                    encode $
                        object
                            [ "models"
                                .= [object ["name" .= ("gpt-oss:20b" :: T.Text)]]
                            ]
                v1Body =
                    encode $
                        object
                            [ "object" .= ("list" :: T.Text)
                            , "data"
                                .= [object ["id" .= ("openai/gpt-oss-120b" :: T.Text)]]
                            ]
                errBody = encode (object ["detail" .= ("Not Found" :: T.Text)])
            decodeModelTags ollamaBody `shouldBe` Just ["gpt-oss:20b"]
            decodeModelTags v1Body `shouldBe` Just ["openai/gpt-oss-120b"]
            decodeModelTags errBody `shouldBe` Nothing
        it "does not require a local ollama binary for /v1 endpoints" $ do
            classifyProbe
                v1Base
                False
                (ProbeModels ["openai/gpt-oss-120b"])
                "openai/gpt-oss-120b"
                `shouldBe` Ready
            classifyProbe v1Base False ProbeUnreachable "openai/gpt-oss-120b"
                `shouldBe` Unreachable
        it "surfaces authorization hints on HTTP 401/403" $ do
            let st = classifyProbe v1Base False ProbeUnauthorized "gpt-oss:20b"
            st `shouldBe` Unauthorized
            case preflightMessage st v1Base of
                Nothing -> expectationFailure "unauthorized passed preflight"
                Just msg -> msg `shouldSatisfy` T.isInfixOf "INFERENCE_API_KEY"
        it "suggests --model instead of ollama pull on /v1 model mismatch" $
            case preflightMessage
                (MissingModel "gpt-oss:20b" ["openai/gpt-oss-120b"])
                v1Base of
                Nothing -> expectationFailure "missing /v1 model passed"
                Just msg -> do
                    msg `shouldSatisfy` T.isInfixOf "--model"
                    msg `shouldSatisfy` T.isInfixOf "openai/gpt-oss-120b"
                    msg `shouldSatisfy` (not . T.isInfixOf "ollama pull")
        it "validates Anthropic API key requirement uniformly via classifyCatalog" $ do
            let noKeySpec = defaultProviderSpec AnthropicDialect
                withKeySpec = noKeySpec{psApiKey = Just "sk-ant-test"}
                cat = CatalogModels knownAnthropicModels
            classifyCatalog noKeySpec False cat
                `shouldBe` MissingApiKey AnthropicDialect
            classifyCatalog withKeySpec False cat `shouldBe` Ready

    describe "OpenAI /v1 message and request wire translation" $ do
        it "omits empty tools and Ollama-only fields from /v1 request bodies" $ do
            let body =
                    openAiRequestBody
                        0.4
                        Nothing
                        "openai/gpt-oss-120b"
                        [object ["role" .= ("user" :: T.Text), "content" .= ("hi" :: T.Text)]]
                        []
            field "tools" body `shouldBe` Nothing
            field "options" body `shouldBe` Nothing
            field "keep_alive" body `shouldBe` Nothing
            field "think" body `shouldBe` Nothing
        it "pairs tool results with tool_call_id and demotes harness gates to user" $ do
            let transcript =
                    [ object
                        [ "role" .= ("assistant" :: T.Text)
                        , "content" .= ("" :: T.Text)
                        , "thinking" .= ("scratch" :: T.Text)
                        , "tool_calls"
                            .= [ object
                                    [ "function"
                                        .= object
                                            [ "name" .= ("list_cells" :: T.Text)
                                            , "arguments" .= object ["full" .= True]
                                            ]
                                    ]
                               ]
                        ]
                    , object
                        [ "role" .= ("tool" :: T.Text)
                        , "tool_name" .= ("list_cells" :: T.Text)
                        , "content" .= ("{\"cells\":[]}" :: T.Text)
                        ]
                    , object
                        [ "role" .= ("tool" :: T.Text)
                        , "tool_name" .= ("health_gate" :: T.Text)
                        , "content" .= ("Not done yet" :: T.Text)
                        ]
                    ]
            case toOpenAIMessages transcript of
                [asst, toolReply, gateMsg] -> do
                    field "thinking" asst `shouldBe` Nothing
                    let calls = maybe [] arrayItems (field "tool_calls" asst)
                    case calls of
                        [c] -> do
                            field "id" c `shouldBe` Just (String "call_0")
                            field "type" c `shouldBe` Just (String "function")
                            (field "function" c >>= field "arguments")
                                `shouldBe` Just (String "{\"full\":true}")
                        _ -> expectationFailure "expected one rewritten tool call"
                    field "role" toolReply `shouldBe` Just (String "tool")
                    field "tool_call_id" toolReply `shouldBe` Just (String "call_0")
                    field "tool_name" toolReply `shouldBe` Nothing
                    field "role" gateMsg `shouldBe` Just (String "user")
                    field "content" gateMsg
                        `shouldBe` Just (String "[health_gate] Not done yet")
                other -> expectationFailure ("unexpected count: " <> show (length other))
  where
    tags = ["qwen3.5-fast:latest", "qwen3.5:4b"]
    base = "http://localhost:11434"
    v1Base = "https://api.inference.wandb.ai/v1"
    field k (Object o) = KM.lookup (K.fromText k) o
    field _ _ = Nothing
    arrayItems (Array a) = toList a
    arrayItems _ = []

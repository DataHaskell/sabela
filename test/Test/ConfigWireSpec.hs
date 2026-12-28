{-# LANGUAGE OverloadedStrings #-}

module Test.ConfigWireSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.List (sort)
import qualified Data.Text as T
import Test.Hspec

import Sabela.LLM.Provider (
    ProviderDialect (..),
    ProviderSpec (..),
    defaultProviderSpec,
 )
import Sabela.Server.Ai (knownModels)
import Sabela.State (
    PersistedAIConfig (..),
    configJson,
    decodePersistedConfig,
    specConfigJson,
 )

keysOf :: Value -> [String]
keysOf (Object o) = sort (map Key.toString (KM.keys o))
keysOf _ = []

field :: String -> Value -> Maybe Value
field k (Object o) = KM.lookup (Key.fromString k) o
field _ _ = Nothing

spec :: Spec
spec = describe "AI config wire shapes" $ do
    describe "persisted .sabela/config.json" $ do
        it "uses generic provider, model, baseUrl, apiKey, numCtx, toolLimit keys" $ do
            let sp =
                    (defaultProviderSpec OpenAIDialect)
                        { psModel = "openai/gpt-oss-120b"
                        , psBaseUrl = "https://api.inference.wandb.ai/v1"
                        , psApiKey = Just "wk"
                        , psNumCtx = 16384
                        }
                v = specConfigJson sp 12
            keysOf v
                `shouldBe` ["apiKey", "baseUrl", "model", "numCtx", "provider", "toolLimit"]
            field "provider" v `shouldBe` Just (String "openai")
            field "model" v `shouldBe` Just (String "openai/gpt-oss-120b")
            field "baseUrl" v
                `shouldBe` Just (String "https://api.inference.wandb.ai/v1")
            field "apiKey" v `shouldBe` Just (String "wk")
            field "numCtx" v `shouldBe` Just (Number 16384)
            field "toolLimit" v `shouldBe` Just (Number 12)

        it
            "decodes both generic config.json and legacy anthropicKey/anthropicModel files" $ do
            let genericVal = configJson "K" "M" "anthropic" 4096 7
                legacyVal =
                    object
                        [ "anthropicKey" .= ("sk-legacy" :: T.Text)
                        , "anthropicModel" .= ("claude-sonnet-4-6" :: T.Text)
                        , "provider" .= ("anthropic" :: T.Text)
                        , "numCtx" .= (8192 :: Int)
                        , "toolLimit" .= (15 :: Int)
                        ]
                decGeneric = decodePersistedConfig genericVal
                decLegacy = decodePersistedConfig legacyVal
            pacApiKey decGeneric `shouldBe` Just "K"
            pacModel decGeneric `shouldBe` Just "M"
            pacProvider decGeneric `shouldBe` Just "anthropic"
            pacApiKey decLegacy `shouldBe` Just "sk-legacy"
            pacModel decLegacy `shouldBe` Just "claude-sonnet-4-6"
            pacProvider decLegacy `shouldBe` Just "anthropic"

    describe "knownModels picker entries" $ do
        it "is non-empty" $
            knownModels `shouldNotBe` []
        it "each entry has exactly id, label, description" $
            map keysOf knownModels
                `shouldSatisfy` all (== ["description", "id", "label"])

{-# LANGUAGE OverloadedStrings #-}

module Test.ProviderSelectSpec (spec) where

import qualified Data.Set as Set
import Data.Text (Text)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Sabela.AI.Store (getAIProvider, getAISpec)
import Sabela.LLM.Provider (
    ModelProvider (..),
    ProviderDialect (..),
    ProviderSpec (..),
 )
import Sabela.Server (newApp)
import Sabela.State (AIConfigUpdate (..), App, getAIStore, updateAIConfig)

withApp :: (App -> IO a) -> IO a
withApp k = withSystemTempDirectory "sabela-provsel" $ \dir -> do
    mgr <- newManager defaultManagerSettings
    app <- newApp dir Set.empty (Just mgr) Nothing []
    k app

activeProvider :: App -> IO (Maybe Text)
activeProvider app = do
    mStore <- getAIStore app
    traverse (fmap mpName . getAIProvider) mStore

activeSpec :: App -> IO (Maybe ProviderSpec)
activeSpec app = do
    mStore <- getAIStore app
    traverse getAISpec mStore

pick :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> AIConfigUpdate
pick k m p b =
    AIConfigUpdate
        { aicuApiKey = k
        , aicuModel = m
        , aicuProvider = p
        , aicuBaseUrl = b
        , aicuNumCtx = Nothing
        , aicuToolLimit = Nothing
        }

spec :: Spec
spec = describe "provider selection via updateAIConfig" $ do
    it "selecting ollama builds an Ollama-backed provider with no API key" $
        withApp $ \app -> do
            r <-
                updateAIConfig
                    app
                    (pick Nothing (Just "gpt-oss:20b") (Just "ollama") Nothing)
            r `shouldBe` Right ()
            p <- activeProvider app
            p `shouldBe` Just "ollama:gpt-oss:20b"

    it
        "selecting openai with a custom /v1 base URL builds an OpenAI-dialect provider" $
        withApp $ \app -> do
            r <-
                updateAIConfig
                    app
                    ( pick
                        (Just "wk-1")
                        (Just "openai/gpt-oss-120b")
                        (Just "openai")
                        (Just "https://api.inference.wandb.ai/v1/")
                    )
            r `shouldBe` Right ()
            p <- activeProvider app
            sp <- activeSpec app
            p `shouldBe` Just "openai:openai/gpt-oss-120b"
            fmap psDialect sp `shouldBe` Just OpenAIDialect
            fmap psBaseUrl sp `shouldBe` Just "https://api.inference.wandb.ai/v1"

    it "infers dialect from a <dialect>:<model> target string" $
        withApp $ \app -> do
            r <-
                updateAIConfig
                    app
                    (pick (Just "sk-x") (Just "anthropic:claude-y") Nothing Nothing)
            r `shouldBe` Right ()
            p <- activeProvider app
            p `shouldBe` Just "anthropic:claude-y"

    it "requires an api key for first-time anthropic setup" $
        withApp $ \app -> do
            r <- updateAIConfig app (pick Nothing Nothing (Just "anthropic") Nothing)
            r `shouldBe` Left "apiKey is required for first-time setup"

    it
        "persists dialect, model, and baseUrl across a restart (new App, same workdir)" $
        withSystemTempDirectory "sabela-provpersist" $ \dir -> do
            mgr <- newManager defaultManagerSettings
            app1 <- newApp dir Set.empty (Just mgr) Nothing []
            _ <-
                updateAIConfig
                    app1
                    ( pick
                        (Just "wk-1")
                        (Just "openai/gpt-oss-120b")
                        (Just "openai")
                        (Just "https://api.inference.wandb.ai/v1")
                    )
            app2 <- newApp dir Set.empty (Just mgr) Nothing []
            p <- activeProvider app2
            sp <- activeSpec app2
            p `shouldBe` Just "openai:openai/gpt-oss-120b"
            fmap psBaseUrl sp `shouldBe` Just "https://api.inference.wandb.ai/v1"

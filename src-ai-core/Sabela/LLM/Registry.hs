module Sabela.LLM.Registry (
    buildModelProvider,
) where

import Network.HTTP.Client (Manager)

import Sabela.LLM.Anthropic (anthropicProviderFromSpec)
import Sabela.LLM.Ollama (ollamaProviderFromSpec, openAIProviderFromSpec)
import Sabela.LLM.Provider (
    ModelProvider,
    ProviderDialect (..),
    ProviderSpec (..),
 )

-- | Construct the 'ModelProvider' handle for any 'ProviderSpec'.
buildModelProvider :: Manager -> ProviderSpec -> ModelProvider
buildModelProvider mgr spec = case psDialect spec of
    OllamaDialect -> ollamaProviderFromSpec mgr spec
    OpenAIDialect -> openAIProviderFromSpec mgr spec
    AnthropicDialect -> anthropicProviderFromSpec mgr spec

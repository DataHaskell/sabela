{-# LANGUAGE OverloadedStrings #-}

{- | Which models the local Ollama server has pulled, and which of them the
chat should use when nobody has chosen one.
-}
module Sabela.State.OllamaModels (
    installedOllamaModels,
    chooseOllamaModel,
    defaultProvider,
) where

import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (Manager)

import Sabela.LLM.Ollama.Client (fetchModelTags, ollamaBaseUrl)
import Sabela.State.Config (defaultOllamaModel, ollamaProviderId)

{- | The tags reported by @/api/tags@ (or @/v1/models@ for @/v1@ hosts).
'Nothing' means the server could not be reached or rejected the probe.
-}
installedOllamaModels :: Manager -> IO (Maybe [Text])
installedOllamaModels mgr = ollamaBaseUrl >>= fetchModelTags mgr

{- | Families that call tools reliably, most preferred first. A model from
earlier in the list wins over a newer pull from later in it.
-}
preferredFamilies :: [Text]
preferredFamilies =
    [ "gpt-oss"
    , "qwen3"
    , "qwen2.5-coder"
    , "qwen2.5"
    , "devstral"
    , "llama3.3"
    , "llama3.2"
    , "llama3.1"
    , "mistral"
    , "gemma3"
    , "deepseek"
    ]

{- | The model the chat should use: a saved choice always, else the best
installed one, else the documented default so the error, when it comes,
names a tag worth pulling.
-}
chooseOllamaModel :: Maybe [Text] -> Maybe Text -> Text
chooseOllamaModel _ (Just saved) = saved
chooseOllamaModel Nothing Nothing = defaultOllamaModel
chooseOllamaModel (Just installed) Nothing
    | Just m <- preferred = m
    | (m : _) <- usable = m
    | otherwise = defaultOllamaModel
  where
    usable = filter (not . T.isInfixOf "embed") installed
    preferred =
        find
            (const True)
            [m | fam <- preferredFamilies, m <- usable, fam `T.isPrefixOf` m]

{- | Ollama is the default; a key alone only wins when no local model is
there to answer.
-}
defaultProvider :: Maybe [Text] -> Bool -> Text
defaultProvider installed hasKey
    | maybe False (not . null) installed = ollamaProviderId
    | hasKey = "anthropic"
    | isJust installed || not hasKey = ollamaProviderId
    | otherwise = "anthropic"

{-# LANGUAGE OverloadedStrings #-}

{- | Provider catalog and model metadata views served by @GET /api/config/ai@.
Derives every dialect entry uniformly through 'ModelProvider' + 'ProviderSpec'.
-}
module Sabela.Server.Ai.Models (
    knownModels,
    describeAllDialects,
    buildGetAIConfigJson,
) where

import Data.Aeson (Value, object, toJSON, (.=))
import Data.Maybe (fromMaybe, isJust)
import Network.HTTP.Client (Manager)

import Sabela.LLM.Provider (
    ModelCatalog (..),
    ModelInfo (..),
    ModelProvider (..),
    ProviderDialect (..),
    ProviderSpec (..),
    allDialects,
    defaultBaseUrlFor,
    dialectId,
    dialectLabel,
    dialectRequiresApiKey,
    dialectSupportsNumCtx,
    knownAnthropicModels,
 )
import Sabela.LLM.Registry (buildModelProvider)
import Sabela.LLM.Resolve (
    ProviderInputs (..),
    resolveProviderSpec,
 )

knownModels :: [Value]
knownModels = map toJSON knownAnthropicModels

buildGetAIConfigJson ::
    Maybe Manager ->
    Int ->
    Int ->
    ProviderInputs ->
    ProviderSpec ->
    Maybe ProviderSpec ->
    IO Value
buildGetAIConfigJson mMgr numCtx toolLimit envInp defSpec mActive = do
    providerViews <- describeAllDialects mMgr envInp mActive
    let curSpec = fromMaybe defSpec mActive
        ollamaEntry =
            [(ms, live) | (OllamaDialect, ms, live, _) <- providerViews]
        (ollamaList, ollamaLive) = case ollamaEntry of
            ((models, live) : _) -> (map miId models, live)
            [] -> ([], False)
    pure $
        object
            [ "configured" .= isJust mActive
            , "provider" .= dialectId (psDialect curSpec)
            , "model" .= (psModel <$> mActive)
            , "baseUrl" .= psBaseUrl curSpec
            , "hasApiKey" .= isJust (psApiKey curSpec)
            , "numCtx" .= numCtx
            , "toolLimit" .= toolLimit
            , "providers" .= [v | (_, _, _, v) <- providerViews]
            , "models" .= knownModels
            , "ollamaModels" .= ollamaList
            , "ollamaReachable" .= ollamaLive
            ]

describeAllDialects ::
    Maybe Manager ->
    ProviderInputs ->
    Maybe ProviderSpec ->
    IO [(ProviderDialect, [ModelInfo], Bool, Value)]
describeAllDialects mMgr envInp mActive =
    traverse (describeDialect mMgr envInp mActive) allDialects

describeDialect ::
    Maybe Manager ->
    ProviderInputs ->
    Maybe ProviderSpec ->
    ProviderDialect ->
    IO (ProviderDialect, [ModelInfo], Bool, Value)
describeDialect mMgr envInp mActive dialect = do
    let isActive = fmap psDialect mActive == Just dialect
        spec = case mActive of
            Just s | isActive -> s
            _ ->
                resolveProviderSpec
                    envInp{piProvider = Just (dialectId dialect)}
        shouldProbe = case dialect of
            AnthropicDialect -> True
            OllamaDialect -> True
            OpenAIDialect ->
                isActive
                    || isJust (psApiKey spec)
                    || psBaseUrl spec /= defaultBaseUrlFor OpenAIDialect
    catalog <- case (mMgr, shouldProbe) of
        (Just mgr, True) -> mpListModels (buildModelProvider mgr spec)
        _ -> pure (CatalogModels [])
    let (models, reachable) = case catalog of
            CatalogModels ms -> (ms, shouldProbe)
            _ -> ([], False)
        view =
            object
                [ "id" .= dialectId dialect
                , "label" .= dialectLabel dialect
                , "defaultBaseUrl" .= defaultBaseUrlFor dialect
                , "baseUrl" .= psBaseUrl spec
                , "hasApiKey" .= isJust (psApiKey spec)
                , "requiresApiKey" .= dialectRequiresApiKey dialect
                , "supportsNumCtx" .= dialectSupportsNumCtx dialect
                , "reachable" .= reachable
                , "models" .= map toJSON models
                ]
    pure (dialect, models, reachable, view)

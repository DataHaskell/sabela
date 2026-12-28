{-# LANGUAGE OverloadedStrings #-}

{- |
Startup check that the configured 'ModelProvider' endpoint, credentials, and
requested model are ready [Infrastructure]. Not a code gate: the parse/security
gate is Siza.Preflight.
-}
module Siza.Agent.ProviderCheck (
    Preflight (..),
    classifyPreflight,
    classifyProbe,
    classifyCatalog,
    classifyModel,
    preflightMessage,
    preflightMessageFor,
    ensureProvider,
    ensureOllama,
) where

import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (Manager)
import System.Directory (findExecutable)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Sabela.LLM.Ollama.Client (ModelProbe (..))
import Sabela.LLM.Ollama.Client.Wire (isLocalBase, isOpenAIBase)
import Sabela.LLM.Provider (
    ModelCatalog (..),
    ModelInfo (..),
    ModelProvider (..),
    ProviderDialect (..),
    ProviderSpec (..),
    defaultProviderSpec,
    dialectLabel,
    dialectRequiresApiKey,
 )
import Sabela.LLM.Registry (buildModelProvider)

data Preflight
    = Ready
    | MissingBinary
    | MissingApiKey ProviderDialect
    | Unreachable
    | Unauthorized
    | MissingModel Text [Text]
    deriving (Eq, Show)

classifyPreflight :: Bool -> Bool -> Preflight
classifyPreflight hasBinary reachable
    | not hasBinary = MissingBinary
    | not reachable = Unreachable
    | otherwise = Ready

-- | Classify a 'ModelCatalog' result for any 'ProviderSpec'.
classifyCatalog :: ProviderSpec -> Bool -> ModelCatalog -> Preflight
classifyCatalog spec hasBinary catalog
    | dialectRequiresApiKey dialect && isNothing (psApiKey spec) =
        MissingApiKey dialect
    | otherwise = case catalog of
        CatalogUnauthorized -> Unauthorized
        CatalogUnreachable
            | dialect == OllamaDialect && isLocalBase base && not hasBinary ->
                MissingBinary
            | otherwise -> Unreachable
        CatalogModels infos
            | dialect == AnthropicDialect -> Ready
            | otherwise -> classifyModel (psModel spec) (map miId infos)
  where
    dialect = psDialect spec
    base = T.unpack (psBaseUrl spec)

-- | Classify a raw 'ModelProbe' for compatibility with direct probe callers.
classifyProbe :: String -> Bool -> ModelProbe -> Text -> Preflight
classifyProbe base hasBinary probe model =
    classifyCatalog spec hasBinary catalog
  where
    dialect = if isOpenAIBase base then OpenAIDialect else OllamaDialect
    spec =
        (defaultProviderSpec dialect)
            { psModel = model
            , psBaseUrl = T.pack base
            }
    catalog = case probe of
        ProbeModels tags -> CatalogModels [ModelInfo t t "" | t <- tags]
        ProbeUnauthorized -> CatalogUnauthorized
        ProbeUnreachable -> CatalogUnreachable

{- | Given the requested model and the server's tag list, report whether the
model is available; a bare name matches its @:latest@ tag.
-}
classifyModel :: Text -> [Text] -> Preflight
classifyModel model tags
    | model `elem` tags || (model <> ":latest") `elem` tags = Ready
    | otherwise = MissingModel model tags

-- | Human-readable actionable diagnostic for a failed 'Preflight' check.
preflightMessageFor :: ProviderSpec -> Preflight -> Maybe Text
preflightMessageFor spec p = preflightMessage p (T.unpack (psBaseUrl spec))

preflightMessage :: Preflight -> String -> Maybe Text
preflightMessage p base = case p of
    Ready -> Nothing
    MissingBinary ->
        Just
            "ollama is not installed or not on PATH. Install it from \
            \https://ollama.com, then pull a model (e.g. `ollama pull gpt-oss:20b`)."
    MissingApiKey dialect ->
        Just
            ( "no API key configured for "
                <> dialectLabel dialect
                <> " ("
                <> T.pack base
                <> "). Pass --api-key or set "
                <> keyEnvHint dialect
                <> "."
            )
    Unauthorized ->
        Just
            ( "endpoint at "
                <> T.pack base
                <> " rejected authorization (HTTP 401/403). Pass --api-key or set LLM_API_KEY / INFERENCE_API_KEY / OPENAI_API_KEY."
            )
    Unreachable
        | isRemoteOrOpenAI ->
            Just
                ( "endpoint at "
                    <> T.pack base
                    <> " is not reachable (check --base-url / LLM_BASE_URL and network)."
                )
        | otherwise ->
            Just
                ( "ollama is installed but not reachable at "
                    <> T.pack base
                    <> ". Start it with `ollama serve` (or set --base-url / OLLAMA_HOST)."
                )
    MissingModel model tags
        | isRemoteOrOpenAI ->
            Just
                ( "model '"
                    <> model
                    <> "' is not available at "
                    <> T.pack base
                    <> ( if null tags
                            then " (server listed no models)."
                            else
                                ". Pass --model MODEL; available: "
                                    <> T.intercalate ", " tags
                                    <> "."
                       )
                )
        | otherwise ->
            Just
                ( "model '"
                    <> model
                    <> "' is not pulled on the ollama at "
                    <> T.pack base
                    <> ". Run `ollama pull "
                    <> model
                    <> "`"
                    <> ( if null tags
                            then "; that server has no models at all (wrong OLLAMA_MODELS store?)."
                            else ". Available: " <> T.intercalate ", " tags <> "."
                       )
                )
  where
    isRemoteOrOpenAI = isOpenAIBase base || "anthropic.com" `T.isInfixOf` T.pack base

keyEnvHint :: ProviderDialect -> Text
keyEnvHint AnthropicDialect = "ANTHROPIC_API_KEY (or LLM_API_KEY)"
keyEnvHint OpenAIDialect = "OPENAI_API_KEY / INFERENCE_API_KEY (or LLM_API_KEY)"
keyEnvHint OllamaDialect = "OLLAMA_API_KEY (or LLM_API_KEY)"

-- | Exit with an actionable hint unless @provider@ is reachable and ready.
ensureProvider :: ModelProvider -> IO ()
ensureProvider provider = do
    let spec = mpSpec provider
    hasBin <- isJust <$> findExecutable "ollama"
    status <-
        if dialectRequiresApiKey (psDialect spec) && isNothing (psApiKey spec)
            then pure (MissingApiKey (psDialect spec))
            else classifyCatalog spec hasBin <$> mpListModels provider
    case preflightMessageFor spec status of
        Nothing -> pure ()
        Just msg -> hPutStrLn stderr ("siza: " <> T.unpack msg) >> exitFailure

-- | Backwards-compatible entry point for default Ollama preflight.
ensureOllama :: Manager -> Text -> IO ()
ensureOllama mgr model =
    ensureProvider $
        buildModelProvider
            mgr
            (defaultProviderSpec OllamaDialect){psModel = model}

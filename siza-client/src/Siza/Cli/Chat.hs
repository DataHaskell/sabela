{-# LANGUAGE OverloadedStrings #-}

module Siza.Cli.Chat (
    ChatOpts (..),
    chatBudget,
    chatOptsParser,
    defaultMaxRepairs,
    maxRepairsEnv,
    minMaxRepairs,
    resolveMaxRepairs,
    runChatCommand,
) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client.TLS (newTlsManager)
import Options.Applicative
import Sabela.LLM.Registry (buildModelProvider)
import Sabela.LLM.Resolve (
    ProviderInputs (..),
    readEnvProviderInputs,
    resolveProviderSpec,
 )
import Siza.Agent.Chat (ChatConfig (..), runChat)
import Siza.Agent.Loop (EpisodeBudget (..), defaultBudget)
import Siza.Agent.ProviderCheck (ensureProvider)
import Siza.Transport (Conn, applyUrlOverride, getHealth)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

data ChatOpts = ChatOpts
    { coProvider :: Maybe Text
    , coBaseUrl :: Maybe Text
    , coApiKey :: Maybe Text
    , coModel :: Maybe Text
    , coUrl :: Maybe Text
    , coTimeout :: Int
    , coMaxTurns :: Int
    , coMaxRepairs :: Maybe Int
    , coVerbose :: Bool
    }
    deriving (Show)

chatOptsParser :: Parser ChatOpts
chatOptsParser =
    ChatOpts
        <$> optional providerOpt
        <*> optional baseUrlOpt
        <*> optional apiKeyOpt
        <*> optional modelOpt
        <*> optional urlOpt
        <*> timeoutOpt
        <*> maxTurnsOpt
        <*> optional maxRepairsOpt
        <*> verboseOpt
  where
    providerOpt =
        T.pack
            <$> strOption
                ( long "provider"
                    <> metavar "PROVIDER"
                    <> help
                        "LLM dialect: ollama | openai | anthropic (inferred from --model or --base-url when omitted)"
                )
    baseUrlOpt =
        T.pack
            <$> strOption
                ( long "base-url"
                    <> metavar "URL"
                    <> help
                        "LLM API base URL (overrides $LLM_BASE_URL / $OLLAMA_HOST / $OPENAI_BASE_URL / $ANTHROPIC_BASE_URL)"
                )
    apiKeyOpt =
        T.pack
            <$> strOption
                ( long "api-key"
                    <> metavar "KEY"
                    <> help
                        "LLM API key (overrides $LLM_API_KEY / $ANTHROPIC_API_KEY / $OPENAI_API_KEY / $INFERENCE_API_KEY)"
                )
    modelOpt =
        T.pack
            <$> strOption
                ( long "model"
                    <> metavar "[PROVIDER:]MODEL"
                    <> help
                        "Model id, optionally prefixed with ollama:, openai:, or anthropic: (defaults per dialect)"
                )
    urlOpt =
        T.pack
            <$> strOption
                ( long "url"
                    <> metavar "URL"
                    <> help "Sabela server URL; overrides $SABELA_URL (default: the discovered server)"
                )
    timeoutOpt =
        option
            auto
            ( long "timeout"
                <> value 1800
                <> showDefault
                <> metavar "SECS"
                <> help "Per-request wall-clock cap"
            )
    maxTurnsOpt =
        option
            auto
            ( long "max-turns"
                <> value 40
                <> showDefault
                <> metavar "N"
                <> help "Max harness turns per request"
            )
    maxRepairsOpt =
        option
            auto
            ( long "max-repairs"
                <> metavar "N"
                <> help
                    ( "Max harness repair rounds per request (minimum "
                        ++ show minMaxRepairs
                        ++ "); without it, $"
                        ++ maxRepairsEnv
                        ++ " and then "
                        ++ show defaultMaxRepairs
                    )
            )
    verboseOpt =
        switch
            ( long "verbose"
                <> help "Stream the full audit (system prompt, thinking, tool JSON)"
            )

maxRepairsEnv :: String
maxRepairsEnv = "SIZA_MAX_REPAIRS"

defaultMaxRepairs :: Int
defaultMaxRepairs = 8

{- | The loop tests the repair count before its first turn, so a budget below
one ends the episode with nothing asked of the model.
-}
minMaxRepairs :: Int
minMaxRepairs = 1

-- | The flag beats the environment, which beats the built-in default.
resolveMaxRepairs :: Maybe Int -> Maybe String -> Int
resolveMaxRepairs given env =
    max minMaxRepairs (fromMaybe defaultMaxRepairs (given <|> (readMaybe =<< env)))

{- | The one place a chat request's stop conditions are built, so the repair
budget cannot drift from the turn and wall-clock budgets beside it.
-}
chatBudget :: Int -> ChatOpts -> EpisodeBudget
chatBudget repairs opts =
    defaultBudget
        { ebMaxRepairs = repairs
        , ebDeadlineSecs = fromIntegral (coTimeout opts)
        }

runChatCommand ::
    ChatOpts ->
    ((Conn -> IO ()) -> IO ()) ->
    (Conn -> Maybe Text -> (Text -> IO ()) -> IO ()) ->
    (Text -> IO ()) ->
    (String -> IO ()) ->
    IO ()
runChatCommand opts withConn resolveBase warnNonLocal noServer = do
    mgr <- newTlsManager
    envInputs <- readEnvProviderInputs
    let spec =
            resolveProviderSpec
                envInputs
                    { piProvider = coProvider opts
                    , piModel = coModel opts
                    , piBaseUrl = coBaseUrl opts
                    , piApiKey = coApiKey opts
                    , piThink = True
                    }
        provider = buildModelProvider mgr spec
    ensureProvider provider
    applyUrlOverride (coUrl opts)
    withConn $ \conn ->
        resolveBase conn (coUrl opts) $ \base -> do
            mh <- getHealth conn base
            case mh of
                Nothing -> noServer ("chat: no server reachable at " <> T.unpack base)
                Just _ -> do
                    warnNonLocal base
                    repairs <-
                        resolveMaxRepairs (coMaxRepairs opts)
                            <$> lookupEnv maxRepairsEnv
                    let budget = chatBudget repairs opts
                        cfg =
                            ChatConfig
                                { ccProvider = provider
                                , ccVerbose = coVerbose opts
                                , ccBudget = budget
                                , ccMaxTurns = coMaxTurns opts
                                , ccRequestTimeoutSecs = coTimeout opts + 30
                                }
                    runChat cfg conn base

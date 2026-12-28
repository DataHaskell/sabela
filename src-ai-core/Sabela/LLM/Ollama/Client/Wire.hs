{-# LANGUAGE OverloadedStrings #-}

{- | Pure wire translation between Ollama's native @/api/chat@ + @/api/tags@
endpoints and OpenAI-compatible @/v1/chat/completions@ + @/v1/models@ servers.
-}
module Sabela.LLM.Ollama.Client.Wire (
    OllamaReqOpts (..),
    defaultOllamaUrl,
    normalizeBaseUrl,
    isOpenAIBase,
    isLocalBase,
    chatEndpoint,
    modelsEndpoint,
    bearerHeader,
    chatRequestBody,
    chatRequestBodyFor,
    openAiRequestBody,
    toOpenAIMessages,
    decodeModelTags,
) where

import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.List (dropWhileEnd, isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types.Header (Header)

data OllamaReqOpts = OllamaReqOpts
    { oroThink :: Bool
    , oroSeed :: Maybe Int
    , oroKeepAlive :: Text
    , oroNumCtx :: Int
    , oroTemperature :: Double
    }
    deriving (Eq, Show)

defaultOllamaUrl :: String
defaultOllamaUrl = "http://localhost:11434"

-- | Trim whitespace and trailing slashes, defaulting blank input to local Ollama.
normalizeBaseUrl :: Maybe String -> String
normalizeBaseUrl raw = case stripSlashes (trim (fromMaybe "" raw)) of
    "" -> defaultOllamaUrl
    cleaned
        | "://" `isInfixOf` cleaned -> cleaned
        | otherwise -> "http://" <> cleaned
  where
    trim = dropWhileEnd isSpace . dropWhile isSpace
    stripSlashes = dropWhileEnd (== '/')

-- | True when the normalized base URL targets an OpenAI-compatible @/v1@ root.
isOpenAIBase :: String -> Bool
isOpenAIBase base = "/v1" `isSuffixOf` dropWhileEnd (== '/') base

-- | True when the base URL points at loopback on the local machine.
isLocalBase :: String -> Bool
isLocalBase base =
    any
        (`isPrefixOf` base)
        ["http://localhost", "http://127.0.0.1", "http://[::1]"]

chatEndpoint :: String -> String
chatEndpoint base
    | isOpenAIBase base = base <> "/chat/completions"
    | otherwise = base <> "/api/chat"

modelsEndpoint :: String -> String
modelsEndpoint base
    | isOpenAIBase base = base <> "/models"
    | otherwise = base <> "/api/tags"

-- | Build an @Authorization: Bearer ...@ header without doubling @Bearer@.
bearerHeader :: Maybe String -> [Header]
bearerHeader Nothing = []
bearerHeader (Just raw) = case T.strip (T.pack raw) of
    "" -> []
    tok
        | "bearer " `T.isPrefixOf` T.toLower tok ->
            [("authorization", TE.encodeUtf8 tok)]
        | otherwise ->
            [("authorization", TE.encodeUtf8 ("Bearer " <> tok))]

chatRequestBodyFor ::
    String -> OllamaReqOpts -> Text -> [Value] -> [Value] -> Value
chatRequestBodyFor base opts model messages tools
    | isOpenAIBase base =
        openAiRequestBody (oroTemperature opts) (oroSeed opts) model messages tools
    | otherwise = chatRequestBody opts model messages tools

chatRequestBody :: OllamaReqOpts -> Text -> [Value] -> [Value] -> Value
chatRequestBody opts model messages tools =
    object
        [ "model" .= model
        , "stream" .= False
        , "think" .= oroThink opts
        , "messages" .= messages
        , "tools" .= tools
        , "options" .= options
        , "keep_alive" .= oroKeepAlive opts
        ]
  where
    options =
        object $
            [ "temperature" .= oroTemperature opts
            , "num_ctx" .= oroNumCtx opts
            ]
                ++ ["seed" .= seed | Just seed <- [oroSeed opts]]

-- | Request payload for OpenAI-compatible @/v1/chat/completions@ servers.
openAiRequestBody ::
    Double -> Maybe Int -> Text -> [Value] -> [Value] -> Value
openAiRequestBody temperature mSeed model messages tools =
    object $
        [ "model" .= model
        , "stream" .= False
        , "messages" .= toOpenAIMessages messages
        , "temperature" .= temperature
        ]
            ++ ["tools" .= tools | not (null tools)]
            ++ ["seed" .= seed | Just seed <- [mSeed]]

{- | Translate internal Ollama-shaped transcript messages into valid OpenAI
@/v1/chat/completions@ messages, pairing tool replies with @tool_call_id@s and
demoting unmatched harness feedback messages to @user@ role.
-}
toOpenAIMessages :: [Value] -> [Value]
toOpenAIMessages = go (0 :: Int) []
  where
    go _ _ [] = []
    go n pending (msg : rest) = case msg of
        Object o -> case roleOf o of
            "assistant" ->
                let (n', ids, msg') = rewriteAssistant n o
                 in msg' : go n' ids rest
            "tool" ->
                let (ids', msg') = rewriteTool pending o
                 in msg' : go n ids' rest
            _ -> Object o : go n [] rest
        other -> other : go n [] rest

rewriteAssistant :: Int -> KM.KeyMap Value -> (Int, [Text], Value)
rewriteAssistant n0 o0 =
    case KM.lookup "tool_calls" cleaned of
        Just (Array arr)
            | not (null arr) ->
                let (n1, pairs) = numberCalls n0 (toList arr)
                    ids = map fst pairs
                    calls = toJSON (map snd pairs)
                    o1 = KM.insert "tool_calls" calls (ensureContent cleaned)
                 in (n1, ids, Object o1)
        _ -> (n0, [], Object (ensureContent (KM.delete "tool_calls" cleaned)))
  where
    cleaned =
        KM.delete "thinking"
            . KM.delete "reasoning_content"
            . KM.delete "reasoning"
            $ o0
    ensureContent m
        | KM.member "content" m = m
        | otherwise = KM.insert "content" (String "") m

numberCalls :: Int -> [Value] -> (Int, [(Text, Value)])
numberCalls n [] = (n, [])
numberCalls n (c : cs) =
    let (cid, c') = rewriteCall n c
        (n', rest) = numberCalls (n + 1) cs
     in (n', (cid, c') : rest)

rewriteCall :: Int -> Value -> (Text, Value)
rewriteCall n (Object c) =
    ( cid
    , object
        [ "id" .= cid
        , "type" .= ("function" :: Text)
        , "function" .= object ["name" .= fnName, "arguments" .= argsStr]
        ]
    )
  where
    cid = case KM.lookup "id" c of
        Just (String s) | not (T.null s) -> s
        _ -> "call_" <> T.pack (show n)
    (fnName, argsStr) = case KM.lookup "function" c of
        Just (Object fn) ->
            ( textAt "name" fn
            , stringifyArgs (fromMaybe (object []) (KM.lookup "arguments" fn))
            )
        _ -> ("", "{}")
rewriteCall n other = ("call_" <> T.pack (show n), other)

stringifyArgs :: Value -> Text
stringifyArgs (String s) = s
stringifyArgs v = TE.decodeUtf8 (LBS.toStrict (encode v))

rewriteTool :: [Text] -> KM.KeyMap Value -> ([Text], Value)
rewriteTool pending o
    | Just cid <- nonEmptyText "tool_call_id" o
    , cid `elem` pending =
        (filter (/= cid) pending, toolReply cid contentVal)
    | Nothing <- nonEmptyText "tool_call_id" o
    , cid : rest <- pending =
        (rest, toolReply cid contentVal)
    | otherwise =
        (pending, fallbackUser o contentVal)
  where
    contentVal = fromMaybe (String "") (KM.lookup "content" o)
    toolReply cid c =
        object ["role" .= ("tool" :: Text), "tool_call_id" .= cid, "content" .= c]

fallbackUser :: KM.KeyMap Value -> Value -> Value
fallbackUser o contentVal =
    object ["role" .= ("user" :: Text), "content" .= annotated]
  where
    annotated = case (nonEmptyText "tool_name" o, contentVal) of
        (Just tn, String c) -> String ("[" <> tn <> "] " <> c)
        _ -> contentVal

-- | Decode model names from either Ollama @/api/tags@ or OpenAI @/v1/models@.
decodeModelTags :: LBS.ByteString -> Maybe [Text]
decodeModelTags raw = case decode raw of
    Just (Object o)
        | Just (Array models) <- KM.lookup "models" o ->
            Just (mapMaybe modelTag (toList models))
        | Just (Array models) <- KM.lookup "data" o ->
            Just (mapMaybe modelTag (toList models))
    Just (Array models) -> Just (mapMaybe modelTag (toList models))
    _ -> Nothing

modelTag :: Value -> Maybe Text
modelTag (Object m)
    | Just n <- nonEmptyText "name" m = Just n
    | Just n <- nonEmptyText "model" m = Just n
    | Just n <- nonEmptyText "id" m = Just n
modelTag _ = Nothing

roleOf :: KM.KeyMap Value -> Text
roleOf = textAt "role"

textAt :: Text -> KM.KeyMap Value -> Text
textAt k m = fromMaybe "" (nonEmptyText k m)

nonEmptyText :: Text -> KM.KeyMap Value -> Maybe Text
nonEmptyText k m = case KM.lookup (K.fromText k) m of
    Just (String s) | not (T.null s) -> Just s
    _ -> Nothing

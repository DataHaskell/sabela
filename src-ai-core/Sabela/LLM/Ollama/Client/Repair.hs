{-# LANGUAGE OverloadedStrings #-}

module Sabela.LLM.Ollama.Client.Repair (
    parseTurn,
    recoverFromContent,
    recoverFromError,
    repairJsonEscapes,
) where

import Data.Aeson (Value (..), eitherDecodeStrict', object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as LBS
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Sabela.LLM.Ollama.Client.Types (ToolCall (..), Turn (..), rawWithCalls)

recoverFromError :: Text -> Maybe Turn
recoverFromError err = do
    payload <- extractRawPayload err
    obj <- firstJsonObject payload
    call <- callFromArgsJsonWith inferToolNameWide obj
    pure (synthTurn call)

recoverFromContent :: Text -> Maybe ToolCall
recoverFromContent t = do
    obj <- firstJsonObject t
    callFromArgsJson obj

synthTurn :: ToolCall -> Turn
synthTurn call =
    Turn
        { turnRaw =
            rawWithCalls
                (object ["role" .= ("assistant" :: Text), "content" .= ("" :: Text)])
                [call]
        , turnContent = ""
        , turnCalls = [call]
        }

extractRawPayload :: Text -> Maybe Text
extractRawPayload err = do
    afterRaw <- T.stripPrefix "raw='" (snd (T.breakOn "raw='" err))
    let (payload, rest) = T.breakOn "', err=" afterRaw
    if T.null rest then Nothing else Just payload

callFromArgsJson :: Text -> Maybe ToolCall
callFromArgsJson = callFromArgsJsonWith inferToolName

callFromArgsJsonWith ::
    (KM.KeyMap Value -> Maybe Text) -> Text -> Maybe ToolCall
callFromArgsJsonWith infer payload = do
    Object o <- decodeRepaired payload
    name <- infer o
    pure (ToolCall name (Object o))

inferToolName :: KM.KeyMap Value -> Maybe Text
inferToolName o
    | has "source" = Just "insert_cell"
    | has "new_source" = Just "replace_cell_source"
    | has "code" = Just "try"
    | otherwise = Nothing
  where
    has k = KM.member (K.fromText k) o

inferToolNameWide :: KM.KeyMap Value -> Maybe Text
inferToolNameWide o = case inferToolName o of
    Just n -> Just n
    Nothing
        | KM.member (K.fromText "query") o -> Just "discover"
        | otherwise -> Nothing

decodeRepaired :: Text -> Maybe Value
decodeRepaired payload =
    decode (repairJsonEscapes payload)
        `orElse` decode (repairDanglingComma (repairJsonEscapes payload))
  where
    decode t = case eitherDecodeStrict' (TE.encodeUtf8 t) of
        Right v -> Just v
        Left _ -> Nothing
    orElse (Just v) _ = Just v
    orElse Nothing y = y

repairDanglingComma :: Text -> Text
repairDanglingComma t = case T.stripSuffix ",\"}" stripped of
    Just body -> body <> "}"
    Nothing -> case T.stripSuffix ",}" stripped of
        Just body -> body <> "}"
        Nothing -> t
  where
    stripped = T.stripEnd t

firstJsonObject :: Text -> Maybe Text
firstJsonObject t = case T.breakOn "{" t of
    (_, rest) | T.null rest -> Nothing
    (_, rest) -> Just (T.dropWhileEnd (/= '}') rest)

repairJsonEscapes :: Text -> Text
repairJsonEscapes = T.pack . go False . T.unpack
  where
    go _ [] = []
    go False (c : cs)
        | c == '"' = c : go True cs
        | otherwise = c : go False cs
    go True ('\\' : c : cs)
        | c `elem` validEscapes = '\\' : c : go True cs
        | Just e <- controlEscape c = '\\' : '\\' : '\\' : e : go True cs
        | otherwise = '\\' : '\\' : c : go True cs
    go True ['\\'] = "\\\\"
    go True ('"' : cs) = '"' : go False cs
    go True (c : cs)
        | Just e <- controlEscape c = '\\' : e : go True cs
        | otherwise = c : go True cs
    validEscapes = "\"\\/bfnrtu" :: [Char]
    controlEscape '\n' = Just 'n'
    controlEscape '\t' = Just 't'
    controlEscape '\r' = Just 'r'
    controlEscape _ = Nothing

parseTurn :: LBS.ByteString -> Either Text Turn
parseTurn raw = case eitherDecodeStrict' (LBS.toStrict raw) of
    Left err -> Left ("ollama: invalid JSON (" <> T.pack err <> ")")
    Right (Object outer)
        | Just (String err) <- KM.lookup "error" outer ->
            maybe (Left ("ollama error: " <> err)) Right (recoverFromError err)
        | Just msg@(Object fields) <- KM.lookup "message" outer ->
            let native = parseSimpleCalls (KM.lookup "tool_calls" fields)
                content = strField "content" fields
                thinking = strField "thinking" fields
                recovered =
                    if null native
                        then
                            maybe
                                (maybeToList (recoverFromContent thinking))
                                pure
                                (recoverFromContent content)
                        else native
             in Right
                    (Turn (if null native then rawWithCalls msg recovered else msg) content recovered)
        | otherwise -> Left "ollama: no message field"
    Right _ -> Left "ollama: unexpected non-object response"
  where
    strField k m = case KM.lookup (K.fromText k) m of
        Just (String s) -> s
        _ -> ""
    parseSimpleCalls (Just (Array calls)) = mapMaybe one (toList calls)
    parseSimpleCalls _ = []
    one (Object call)
        | Just (Object fn) <- KM.lookup "function" call =
            Just
                (ToolCall (strField "name" fn) (fromMaybe (object []) (KM.lookup "arguments" fn)))
    one _ = Nothing

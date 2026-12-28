{-# LANGUAGE OverloadedStrings #-}

{- | Adapter between a JSON message transcript + OpenAI-shaped tool catalogue
(used by @siza chat@'s episode loop) and the generic 'ModelProvider' handle.
-}
module Sabela.LLM.Transcript (
    catalogueToToolSpecs,
    transcriptToRequest,
    completionToTurn,
    completeTranscript,
) where

import Data.Aeson (Value (..), decodeStrict, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Sabela.AI.Types (okOutcome)
import Sabela.Ids (ToolCallId (..))
import Sabela.LLM.Cancel (newCancelToken)
import Sabela.LLM.Completion (Completion (..))
import Sabela.LLM.Message (
    ContentPart (..),
    Message (..),
    Role (..),
    ToolResult (..),
 )
import qualified Sabela.LLM.Message as M
import qualified Sabela.LLM.Ollama.Client as C
import Sabela.LLM.Provider (
    ChunkSink (..),
    CompletionRequest (..),
    ModelProvider (..),
 )
import Sabela.LLM.Tool (ToolSpec (..))

-- | Decode function-shaped JSON tool definitions into generic 'ToolSpec's.
catalogueToToolSpecs :: [Value] -> [ToolSpec]
catalogueToToolSpecs = mapMaybe one
  where
    one (Object outer)
        | Just (Object fn) <- KM.lookup "function" outer
        , Just name <- nonEmptyText "name" fn =
            let desc = fromMaybe "" (nonEmptyText "description" fn)
                schema = fromMaybe (object []) (KM.lookup "parameters" fn)
             in Just (ToolSpec name desc schema)
    one _ = Nothing

{- | Convert a JSON transcript and tool catalogue into a 'CompletionRequest',
pairing tool results with assistant call IDs and coalescing adjacent user turns.
-}
transcriptToRequest :: Int -> [Value] -> [Value] -> CompletionRequest
transcriptToRequest maxTokens msgs toolsJson =
    CompletionRequest
        { crSystem = sysBlocks
        , crMessages = coalesceUser (walk (0 :: Int) [] convValues)
        , crTools = catalogueToToolSpecs toolsJson
        , crMaxTokens = maxTokens
        }
  where
    (sysBlocks, convValues) = partitionSystem msgs

partitionSystem :: [Value] -> ([Text], [Value])
partitionSystem [] = ([], [])
partitionSystem (v : vs) =
    let (ss, cs) = partitionSystem vs
     in case v of
            Object o
                | textAt "role" o == "system" ->
                    (textAt "content" o : ss, cs)
            _ -> (ss, v : cs)

walk :: Int -> [(ToolCallId, Text)] -> [Value] -> [Message]
walk _ _ [] = []
walk n pending (v : vs) = case v of
    Object o -> case textAt "role" o of
        "assistant" ->
            let (n', pending', parts) = assistantParts n o
             in [Message Assistant parts | not (null parts)]
                    ++ walk n' pending' vs
        "tool" ->
            let (pending', part) = toolPart pending o
             in Message User [part] : walk n pending' vs
        "user" ->
            let c = textAt "content" o
             in [Message User [TextPart c] | not (T.null c)]
                    ++ walk n [] vs
        _ -> walk n pending vs
    _ -> walk n pending vs

assistantParts ::
    Int -> KM.KeyMap Value -> (Int, [(ToolCallId, Text)], [ContentPart])
assistantParts n0 o =
    let txt = textAt "content" o
        tParts = [TextPart txt | not (T.null txt)]
        rawCalls = case KM.lookup "tool_calls" o of
            Just (Array arr) -> toList arr
            _ -> []
        (n1, pairs, cParts) = decodeCalls n0 rawCalls
     in (n1, pairs, tParts ++ cParts)

decodeCalls ::
    Int -> [Value] -> (Int, [(ToolCallId, Text)], [ContentPart])
decodeCalls n [] = (n, [], [])
decodeCalls n (c : cs) =
    let (cid, tname, part) = decodeOneCall n c
        (n', pairs, parts) = decodeCalls (n + 1) cs
     in (n', (cid, tname) : pairs, part : parts)

decodeOneCall :: Int -> Value -> (ToolCallId, Text, ContentPart)
decodeOneCall n (Object c) =
    ( ToolCallId cidText
    , fnName
    , ToolCallPart (M.ToolCall (ToolCallId cidText) fnName fnArgs)
    )
  where
    cidText = fromMaybe ("tu_" <> T.pack (show n)) (nonEmptyText "id" c)
    (fnName, fnArgs) = case KM.lookup "function" c of
        Just (Object fn) ->
            ( textAt "name" fn
            , parseArgsValue (fromMaybe (object []) (KM.lookup "arguments" fn))
            )
        _ -> ("", object [])
decodeOneCall n _ =
    let cid = ToolCallId ("tu_" <> T.pack (show n))
     in (cid, "", ToolCallPart (M.ToolCall cid "" (object [])))

parseArgsValue :: Value -> Value
parseArgsValue (String raw)
    | T.null (T.strip raw) = object []
    | Just v@(Object _) <- decodeStrict (TE.encodeUtf8 raw) = v
parseArgsValue v = v

toolPart ::
    [(ToolCallId, Text)] -> KM.KeyMap Value -> ([(ToolCallId, Text)], ContentPart)
toolPart pending o
    | Just cidTxt <- nonEmptyText "tool_call_id" o
    , let cid = ToolCallId cidTxt
    , Just matchedName <- lookup cid pending =
        ( filter ((/= cid) . fst) pending
        , ToolResultPart
            (ToolResult cid (pickName matchedName) (okOutcome (String content)))
        )
    | Nothing <- nonEmptyText "tool_call_id" o
    , (cid, matchedName) : rest <- pending =
        ( rest
        , ToolResultPart
            (ToolResult cid (pickName matchedName) (okOutcome (String content)))
        )
    | otherwise =
        (pending, TextPart annotated)
  where
    content = textAt "content" o
    givenName = textAt "tool_name" o
    pickName fallback = if T.null givenName then fallback else givenName
    annotated
        | T.null givenName = content
        | otherwise = "[" <> givenName <> "] " <> content

coalesceUser :: [Message] -> [Message]
coalesceUser [] = []
coalesceUser (Message User p1 : Message User p2 : rest) =
    coalesceUser (Message User (toolResultsFirst (p1 ++ p2)) : rest)
coalesceUser (m : rest) = m : coalesceUser rest

toolResultsFirst :: [ContentPart] -> [ContentPart]
toolResultsFirst parts =
    [p | p@ToolResultPart{} <- parts]
        ++ [p | p <- parts, not (isToolResult p)]
  where
    isToolResult ToolResultPart{} = True
    isToolResult _ = False

-- | Convert a provider 'Completion' back into an episode 'C.Turn'.
completionToTurn :: Completion -> C.Turn
completionToTurn comp =
    C.Turn
        { C.turnRaw = rawMsg
        , C.turnContent = content
        , C.turnCalls = calls
        }
  where
    content =
        T.intercalate "\n" [t | TextPart t <- compParts comp, not (T.null t)]
    calls =
        [ C.ToolCall (M.tcName tc) (M.tcInput tc)
        | ToolCallPart tc <- compParts comp
        ]
    rawCalls =
        [ object
            [ "id" .= idText (M.tcId tc)
            , "function"
                .= object
                    [ "name" .= M.tcName tc
                    , "arguments" .= M.tcInput tc
                    ]
            ]
        | ToolCallPart tc <- compParts comp
        ]
    rawMsg =
        object $
            [ "role" .= ("assistant" :: Text)
            , "content" .= content
            ]
                ++ ["tool_calls" .= rawCalls | not (null rawCalls)]
    idText (ToolCallId t) = t

-- | Execute one transcript turn against any 'ModelProvider'.
completeTranscript ::
    ModelProvider -> [Value] -> [Value] -> IO (Either Text C.Turn)
completeTranscript provider msgs toolsJson = do
    cancel <- newCancelToken
    let req = transcriptToRequest 4096 msgs toolsJson
        sink = ChunkSink (\_ -> pure ())
    res <- mpComplete provider req cancel sink
    pure (completionToTurn <$> res)

textAt :: Text -> KM.KeyMap Value -> Text
textAt k m = case KM.lookup (K.fromText k) m of
    Just (String s) -> s
    _ -> ""

nonEmptyText :: Text -> KM.KeyMap Value -> Maybe Text
nonEmptyText k m = case KM.lookup (K.fromText k) m of
    Just (String s) | not (T.null s) -> Just s
    _ -> Nothing

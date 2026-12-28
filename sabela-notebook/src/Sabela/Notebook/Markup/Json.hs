{- | Total, dependency-free JSON AST, parser, and encoder for widget state
synchronization in @sabela-notebook@.
-}
module Sabela.Notebook.Markup.Json (
    JsonVal (..),
    parseJson,
    encodeJson,
) where

import Data.Char (chr, digitToInt, isDigit, isHexDigit, isSpace)
import Data.List (intercalate)
import Sabela.Notebook.Markup.JsVal (encodeJsonString)

-- | A decoded JSON value.
data JsonVal
    = JNull
    | JBool Bool
    | JInt Integer
    | JNum Double
    | JStr String
    | JArr [JsonVal]
    | JObj [(String, JsonVal)]
    deriving (Eq, Show)

-- | Encodes a 'JsonVal' to a compact JSON string.
encodeJson :: JsonVal -> String
encodeJson JNull = "null"
encodeJson (JBool True) = "true"
encodeJson (JBool False) = "false"
encodeJson (JInt n) = show n
encodeJson (JNum d)
    | isNaN d || isInfinite d = "null"
    | otherwise = show d
encodeJson (JStr s) = encodeJsonString s
encodeJson (JArr xs) = "[" ++ intercalate "," (map encodeJson xs) ++ "]"
encodeJson (JObj kvs) =
    "{" ++ intercalate "," [encodeJsonString k ++ ":" ++ encodeJson v | (k, v) <- kvs] ++ "}"

-- | Parses a complete JSON value, returning 'Nothing' on malformed input.
parseJson :: String -> Maybe JsonVal
parseJson s = case parseVal (skipWs s) of
    Just (v, rest) | null (skipWs rest) -> Just v
    _ -> Nothing

skipWs :: String -> String
skipWs = dropWhile isSpace

parseVal :: String -> Maybe (JsonVal, String)
parseVal s = case skipWs s of
    ('"' : rest) -> fmap (\(t, r) -> (JStr t, r)) (parseStr rest)
    ('[' : rest) -> parseArr (skipWs rest) []
    ('{' : rest) -> parseObj (skipWs rest) []
    ('t' : 'r' : 'u' : 'e' : rest) -> Just (JBool True, rest)
    ('f' : 'a' : 'l' : 's' : 'e' : rest) -> Just (JBool False, rest)
    ('n' : 'u' : 'l' : 'l' : rest) -> Just (JNull, rest)
    xs@(c : _)
        | c == '-' || isDigit c -> parseNum xs
    _ -> Nothing

parseStr :: String -> Maybe (String, String)
parseStr = go []
  where
    go acc ('"' : r) = Just (reverse acc, r)
    go acc ('\\' : c : r) = case c of
        '"' -> go ('"' : acc) r
        '\\' -> go ('\\' : acc) r
        '/' -> go ('/' : acc) r
        'n' -> go ('\n' : acc) r
        'r' -> go ('\r' : acc) r
        't' -> go ('\t' : acc) r
        'b' -> go ('\b' : acc) r
        'f' -> go ('\f' : acc) r
        'u' -> case r of
            (a : b : x : d : r')
                | all isHexDigit [a, b, x, d] ->
                    let code = foldl (\n ch -> n * 16 + digitToInt ch) 0 [a, b, x, d]
                     in go (chr code : acc) r'
            _ -> Nothing
        _ -> Nothing
    go acc (c : r) = go (c : acc) r
    go _ [] = Nothing

parseNum :: String -> Maybe (JsonVal, String)
parseNum xs =
    let (tok, rest) = span (\c -> isDigit c || c `elem` ("-+.eE" :: String)) xs
     in if any (`elem` (".eE" :: String)) tok
            then case reads tok of
                [(d, "")] -> Just (JNum d, rest)
                _ -> Nothing
            else case reads tok of
                [(n, "")] -> Just (JInt n, rest)
                _ -> Nothing

parseArr :: String -> [JsonVal] -> Maybe (JsonVal, String)
parseArr (']' : r) acc = Just (JArr (reverse acc), r)
parseArr s acc = do
    (v, r) <- parseVal s
    case skipWs r of
        (',' : r') -> parseArr (skipWs r') (v : acc)
        (']' : r') -> Just (JArr (reverse (v : acc)), r')
        _ -> Nothing

parseObj :: String -> [(String, JsonVal)] -> Maybe (JsonVal, String)
parseObj ('}' : r) acc = Just (JObj (reverse acc), r)
parseObj ('"' : s) acc = do
    (k, r1) <- parseStr s
    case skipWs r1 of
        (':' : r2) -> do
            (v, r3) <- parseVal r2
            case skipWs r3 of
                (',' : r4) -> parseObj (skipWs r4) ((k, v) : acc)
                ('}' : r4) -> Just (JObj (reverse ((k, v) : acc)), r4)
                _ -> Nothing
        _ -> Nothing
parseObj _ _ = Nothing

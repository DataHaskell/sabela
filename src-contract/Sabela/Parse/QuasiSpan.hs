{-# LANGUAGE OverloadedStrings #-}

{- | Pure scanner for Haskell @[quoter| ... |]@ quasiquote spans. Used to keep
multi-line quasiquotes intact across line-oriented GHCi chunking and to extract
@#{expr}@ interpolations for reactive dependency tracking.
-}
module Sabela.Parse.QuasiSpan (
    QuasiSpan (..),
    extractQuasiSpans,
    extractSpliceExprs,
    maskQuasiQuotes,
    unmaskQuasiQuotes,
    withMaskedQuasiQuotes,
) where

import Data.Char (isAlpha, isAlphaNum)
import qualified Data.List as L
import Data.Text (Text)
import qualified Data.Text as T

data QuasiSpan = QuasiSpan
    { qsQuoter :: !Text
    , qsBody :: !Text
    }
    deriving (Eq, Show)

extractQuasiSpans :: Text -> [QuasiSpan]
extractQuasiSpans src
    | not ("|]" `T.isInfixOf` src) = []
    | otherwise = scanSpans (T.unpack src)

scanSpans :: String -> [QuasiSpan]
scanSpans [] = []
scanSpans ('-' : '-' : rest) = scanSpans (dropWhile (/= '\n') rest)
scanSpans ('{' : '-' : rest) = scanSpans (skipBlockCmt (1 :: Int) rest)
scanSpans ('"' : rest) = scanSpans (skipStrLit rest)
scanSpans ('\'' : '\\' : _ : '\'' : rest) = scanSpans rest
scanSpans ('\'' : c : '\'' : rest) | c /= '\'' = scanSpans rest
scanSpans ('[' : rest)
    | Just (q, body, after) <- matchQuasiOpen rest =
        QuasiSpan (T.pack q) (T.pack body) : scanSpans after
scanSpans (_ : rest) = scanSpans rest

matchQuasiOpen :: String -> Maybe (String, String, String)
matchQuasiOpen s = case span isQuoterChar s of
    (q@(c : _), '|' : rest)
        | isAlpha c || c == '_' ->
            case takeUntilClose "" rest of
                Just (body, after) -> Just (q, body, after)
                Nothing -> Nothing
    _ -> Nothing

isQuoterChar :: Char -> Bool
isQuoterChar c = isAlphaNum c || c == '_' || c == '\'' || c == '.'

takeUntilClose :: String -> String -> Maybe (String, String)
takeUntilClose _ [] = Nothing
takeUntilClose acc ('|' : ']' : rest) = Just (reverse acc, rest)
takeUntilClose acc (c : rest) = takeUntilClose (c : acc) rest

skipBlockCmt :: Int -> String -> String
skipBlockCmt 0 s = s
skipBlockCmt _ [] = []
skipBlockCmt d ('{' : '-' : rest) = skipBlockCmt (d + 1) rest
skipBlockCmt d ('-' : '}' : rest) = skipBlockCmt (d - 1) rest
skipBlockCmt d (_ : rest) = skipBlockCmt d rest

skipStrLit :: String -> String
skipStrLit [] = []
skipStrLit ('\\' : _ : rest) = skipStrLit rest
skipStrLit ('"' : rest) = rest
skipStrLit (_ : rest) = skipStrLit rest

-- | Extract raw @#{expr}@ splice bodies from a quasiquote body.
extractSpliceExprs :: Text -> [Text]
extractSpliceExprs = map T.pack . go . T.unpack
  where
    go [] = []
    go ('\\' : '#' : '{' : rest) = go rest
    go ('#' : '{' : rest) = case takeSplice (0 :: Int) "" rest of
        Just (e, rest') -> e : go rest'
        Nothing -> []
    go (_ : rest) = go rest

    takeSplice _ _ [] = Nothing
    takeSplice 0 acc ('}' : rest) = Just (reverse acc, rest)
    takeSplice d acc ('{' : rest) = takeSplice (d + 1) ('{' : acc) rest
    takeSplice d acc ('}' : rest) = takeSplice (d - 1) ('}' : acc) rest
    takeSplice d acc ('"' : rest) =
        let (lit, rest') = takeStr "\"" rest
         in takeSplice d (reverse lit ++ acc) rest'
    takeSplice d acc (c : rest) = takeSplice d (c : acc) rest

    takeStr acc [] = (reverse acc, [])
    takeStr acc ('\\' : c : rest) = takeStr (c : '\\' : acc) rest
    takeStr acc ('"' : rest) = (reverse ('"' : acc), rest)
    takeStr acc (c : rest) = takeStr (c : acc) rest

{- | Replace each @[quoter| ... |]@ with a single-line placeholder token,
deferring its newline count to blank lines after the current line so later
line numbers remain unchanged.
-}
maskQuasiQuotes :: Text -> (Text, [(Text, Text)])
maskQuasiQuotes src
    | not ("|]" `T.isInfixOf` src) = (src, [])
    | otherwise =
        let (out, subs) = go (0 :: Int) 0 "" [] (T.unpack src)
         in (T.pack out, reverse subs)
  where
    go _ _ acc subs [] =
        (reverse acc, subs)
    go n pad acc subs ('\n' : rest) =
        go n 0 (replicate pad '\n' ++ '\n' : acc) subs rest
    go n pad acc subs ('-' : '-' : rest) =
        let (cmt, rest') = break (== '\n') rest
         in go n pad (reverse ("--" ++ cmt) ++ acc) subs rest'
    go n pad acc subs ('"' : rest) =
        let (lit, rest') = takeStr "\"" rest
         in go n pad (reverse lit ++ acc) subs rest'
    go n pad acc subs ('\'' : '\\' : c : '\'' : rest) =
        go n pad ('\'' : c : '\\' : '\'' : acc) subs rest
    go n pad acc subs ('\'' : c : '\'' : rest)
        | c /= '\'' =
            go n pad ('\'' : c : '\'' : acc) subs rest
    go n pad acc subs ('[' : rest)
        | Just (q, body, after) <- matchQuasiOpen rest =
            let tok = "__sabela_qq_" ++ show n ++ "__"
                orig = "[" ++ q ++ "|" ++ body ++ "|]"
                nls = length (filter (== '\n') body)
             in go
                    (n + 1)
                    (pad + nls)
                    (reverse tok ++ acc)
                    ((T.pack tok, T.pack orig) : subs)
                    after
    go n pad acc subs (c : rest) = go n pad (c : acc) subs rest

    takeStr acc [] = (reverse acc, [])
    takeStr acc ('\\' : c : rest) = takeStr (c : '\\' : acc) rest
    takeStr acc ('"' : rest) = (reverse ('"' : acc), rest)
    takeStr acc (c : rest) = takeStr (c : acc) rest

unmaskQuasiQuotes :: [(Text, Text)] -> Text -> Text
unmaskQuasiQuotes subs txt =
    L.foldl' restoreOne txt subs
  where
    restoreOne acc (tok, orig) =
        let nls = T.count "\n" orig
         in replaceAndStrip tok orig nls acc

    replaceAndStrip tok orig nls s =
        case T.breakOn tok s of
            (before, rest)
                | T.null rest -> s
                | otherwise ->
                    let afterTok = T.drop (T.length tok) rest
                        afterClean = stripPadAfterLine nls afterTok
                     in before <> orig <> replaceAndStrip tok orig nls afterClean

    stripPadAfterLine nls s
        | nls <= 0 = s
        | otherwise = case T.break (== '\n') s of
            (lineRest, afterNl)
                | T.null afterNl -> s
                | otherwise ->
                    let rest = T.drop 1 afterNl
                        (pads, tailTxt) = T.span (== '\n') rest
                        dropN = min nls (T.length pads)
                     in lineRest <> "\n" <> T.drop dropN pads <> tailTxt

withMaskedQuasiQuotes :: (Text -> Text) -> Text -> Text
withMaskedQuasiQuotes f src =
    let (masked, subs) = maskQuasiQuotes src
     in if null subs then f src else unmaskQuasiQuotes subs (f masked)

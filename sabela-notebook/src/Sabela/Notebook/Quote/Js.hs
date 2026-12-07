{-# LANGUAGE TemplateHaskellQuotes #-}

{- | Compile-time JavaScript syntax checker and quasiquoter builder. Always runs
a pure-Haskell lexical/structural validator (strings, comments, regexes, nested
template literals, delimiter balance) and additionally runs V8's ES2024/ESM
parser (@node --input-type=module --check@) when @node@ is on @PATH@.
-}
module Sabela.Notebook.Quote.Js (
    validateJs,
    validateJsWithNode,
    jsPlaceholderSource,
    quoteJsExp,
    quoteJsPartsExp,
) where

import Control.Exception (IOException, try)
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.List (isPrefixOf)
import qualified Language.Haskell.TH as TH
import Sabela.Notebook.Markup (Js (..), JsVal (..), ToJsVal (..))
import Sabela.Notebook.Quote.HsExpr (parseHsExpr)
import Sabela.Notebook.Quote.Interpolate (
    Pos (..),
    Segment (..),
    advancePos,
    advanceStr,
    fmtPos,
    takeSplice,
 )
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

data JsMode = MCode | MTplBrace
    deriving (Eq, Show)

-- | Validate JS lexical structure and extract @#{expr}@ interpolation segments.
validateJs :: Pos -> String -> Either String [Segment]
validateJs start = go start start "" [] True
  where
    flush p acc = [LitSeg p (reverse acc) | not (null acc)]

    go litPos _ acc [] _ [] = Right (flush litPos acc)
    go _ _ _ ((op, p, _) : _) _ [] =
        Left ("JS syntax error: unclosed '" ++ [op] ++ "' opened at " ++ fmtPos p)
    go litPos p acc stk regexOk ('\\' : '#' : '{' : rest) =
        go litPos (advanceStr p "\\#{") ('{' : '#' : acc) stk regexOk rest
    go litPos p acc stk _ ('#' : '{' : rest) =
        case takeSplice (advanceStr p "#{") rest of
            Left err -> Left err
            Right (expr, p', rest') ->
                let before = flush litPos acc ++ [SpliceSeg p expr]
                 in (before ++) <$> go p' p' "" stk False rest'
    go litPos p acc stk regexOk ('/' : '/' : rest) =
        let (cmt, rest') = break (== '\n') rest
            chunk = "//" ++ cmt
         in go litPos (advanceStr p chunk) (reverse chunk ++ acc) stk regexOk rest'
    go litPos p acc stk regexOk ('/' : '*' : rest) =
        case takeBlockCmt (advanceStr p "/*") "*/" rest of
            Left err -> Left err
            Right (chunk, p', rest') ->
                go litPos p' (reverse ("/*" ++ chunk) ++ acc) stk regexOk rest'
    go litPos p acc stk True ('/' : rest)
        | not ("/" `isPrefixOf` rest) && not ("*" `isPrefixOf` rest) =
            case takeRegex (advancePos p '/') "/" False rest of
                Left err -> Left err
                Right (chunk, p', rest') ->
                    go litPos p' (reverse chunk ++ acc) stk False rest'
    go litPos p acc stk _ (q : rest)
        | q == '\'' || q == '"' =
            case takeJsStr q p (advancePos p q) [q] rest of
                Left err -> Left err
                Right (chunk, p', rest') ->
                    go litPos p' (reverse chunk ++ acc) stk False rest'
    go litPos p acc stk _ ('`' : rest) =
        goTpl litPos (advancePos p '`') ('`' : acc) stk rest
    go litPos p acc stk regexOk (c : rest)
        | c `elem` ("([{" :: String) =
            go litPos (advancePos p c) (c : acc) ((c, p, MCode) : stk) True rest
        | c `elem` (")]}" :: String) = case stk of
            (('{', _, MTplBrace) : stk')
                | c == '}' ->
                    goTpl litPos (advancePos p c) (c : acc) stk' rest
            ((op, _, MCode) : stk')
                | matches op c ->
                    go litPos (advancePos p c) (c : acc) stk' False rest
            ((op, opPos, _) : _) ->
                Left
                    ( "JS syntax error: mismatched '"
                        ++ [c]
                        ++ "' at "
                        ++ fmtPos p
                        ++ " (expected closing for '"
                        ++ [op]
                        ++ "' from "
                        ++ fmtPos opPos
                        ++ ")"
                    )
            [] -> Left ("JS syntax error: unexpected '" ++ [c] ++ "' at " ++ fmtPos p)
        | isSpace c = go litPos (advancePos p c) (c : acc) stk regexOk rest
        | otherwise =
            let nextRegex = c `elem` ("=,(:[!&|?;+-*%^~<>" :: String)
             in go litPos (advancePos p c) (c : acc) stk nextRegex rest

    goTpl _ p _ _ [] = Left ("JS syntax error: unclosed template literal at " ++ fmtPos p)
    goTpl litPos p acc stk ('\\' : '#' : '{' : rest) =
        goTpl litPos (advanceStr p "\\#{") ('{' : '#' : acc) stk rest
    goTpl litPos p acc stk ('\\' : c : rest) =
        goTpl litPos (advanceStr p ['\\', c]) (c : '\\' : acc) stk rest
    goTpl litPos p acc stk ('`' : rest) =
        go litPos (advancePos p '`') ('`' : acc) stk False rest
    goTpl litPos p acc stk ('$' : '{' : rest) =
        go
            litPos
            (advanceStr p "${")
            ('{' : '$' : acc)
            (('{', p, MTplBrace) : stk)
            True
            rest
    goTpl litPos p acc stk ('#' : '{' : rest) =
        case takeSplice (advanceStr p "#{") rest of
            Left err -> Left err
            Right (expr, p', rest') ->
                let before = flush litPos acc ++ [SpliceSeg p expr]
                 in (before ++) <$> goTpl p' p' "" stk rest'
    goTpl litPos p acc stk (c : rest) =
        goTpl litPos (advancePos p c) (c : acc) stk rest

matches :: Char -> Char -> Bool
matches '(' ')' = True
matches '[' ']' = True
matches '{' '}' = True
matches _ _ = False

takeBlockCmt :: Pos -> String -> String -> Either String (String, Pos, String)
takeBlockCmt p _ [] = Left ("JS syntax error: unclosed /* comment at " ++ fmtPos p)
takeBlockCmt p _ ('*' : '/' : rest) = Right ("*/", advanceStr p "*/", rest)
takeBlockCmt p acc (c : rest) = (\(s, p', r) -> (c : s, p', r)) <$> takeBlockCmt (advancePos p c) acc rest

takeJsStr ::
    Char -> Pos -> Pos -> String -> String -> Either String (String, Pos, String)
takeJsStr _ openP _ _ [] = Left ("JS syntax error: unclosed string opened at " ++ fmtPos openP)
takeJsStr _ openP _ _ ('\n' : _) = Left ("JS syntax error: unclosed string opened at " ++ fmtPos openP)
takeJsStr q _ p acc ('\\' : c : rest) = takeJsStr q p (advanceStr p ['\\', c]) (c : '\\' : acc) rest
takeJsStr _ _ p _ ('#' : '{' : _) =
    Left
        ( "JS interpolation error at "
            ++ fmtPos p
            ++ ": do not wrap #{...} in JS quotes — #{expr} already emits a quoted JS string, or use `${#{expr}}` inside backticks"
        )
takeJsStr q _ p acc (c : rest)
    | c == q = Right (reverse (c : acc), advancePos p c, rest)
    | otherwise = takeJsStr q p (advancePos p c) (c : acc) rest

takeRegex ::
    Pos -> String -> Bool -> String -> Either String (String, Pos, String)
takeRegex p _ _ [] = Left ("JS syntax error: unclosed regex literal at " ++ fmtPos p)
takeRegex p _ _ ('\n' : _) = Left ("JS syntax error: unclosed regex literal at " ++ fmtPos p)
takeRegex p acc inCls ('\\' : c : rest) =
    takeRegex (advanceStr p ['\\', c]) (c : '\\' : acc) inCls rest
takeRegex p acc False ('[' : rest) = takeRegex (advancePos p '[') ('[' : acc) True rest
takeRegex p acc True (']' : rest) = takeRegex (advancePos p ']') (']' : acc) False rest
takeRegex p acc False ('/' : rest) =
    let (flags, rest') = span isAlphaNum rest
     in Right
            ( reverse (reverse flags ++ '/' : acc)
            , advanceStr (advancePos p '/') flags
            , rest'
            )
takeRegex p acc inCls (c : rest) = takeRegex (advancePos p c) (c : acc) inCls rest

-- | Replace each @#{expr}@ splice with a line-preserving JS placeholder.
jsPlaceholderSource :: [Segment] -> String
jsPlaceholderSource = concat . zipWith render [(0 :: Int) ..]
  where
    render _ (LitSeg _ s) = s
    render i (SpliceSeg _ expr) =
        let nls = replicate (length (filter (== '\n') expr)) '\n'
         in "(__sabela_splice_" ++ show i ++ "__" ++ nls ++ ")"

-- | Run V8's ES2024 + ES-module syntax checker when @node@ is on @PATH@.
validateJsWithNode :: Pos -> [Segment] -> IO (Either String ())
validateJsWithNode start segs = do
    mNode <- findExecutable "node"
    case mNode of
        Nothing -> pure (Right ())
        Just nodePath -> do
            res <-
                try
                    ( readProcessWithExitCode
                        nodePath
                        ["--input-type=module", "--check"]
                        (jsPlaceholderSource segs)
                    ) ::
                    IO (Either IOException (ExitCode, String, String))
            pure $ case res of
                Left _ -> Right ()
                Right (ExitSuccess, _, _) -> Right ()
                Right (ExitFailure _, _, stderrOut) ->
                    Left (formatNodeError start stderrOut)

formatNodeError :: Pos -> String -> String
formatNodeError start err =
    let ls = take 4 (filter (not . null) (lines err))
        summary = unlines (map (rewriteStdinLine (posLine start)) ls)
     in "JS syntax error (V8):\n" ++ summary

rewriteStdinLine :: Int -> String -> String
rewriteStdinLine baseLine line = case stripStdin line of
    Just (relLine, rest) -> "line " ++ show (baseLine + relLine - 1) ++ rest
    Nothing -> line
  where
    stripStdin s
        | "[stdin]:" `isPrefixOf` s =
            let after = drop 8 s
                (digits, rest) = span isDigit after
             in if null digits then Nothing else Just (read digits, rest)
        | otherwise = Nothing

quoteJsPartsExp :: Pos -> String -> TH.Q [TH.Exp]
quoteJsPartsExp start raw = do
    segs <- either fail pure (validateJs start raw)
    v8Res <- TH.runIO (validateJsWithNode start segs)
    either fail pure v8Res
    mapM segToExp segs
  where
    segToExp (LitSeg _ s) = pure (TH.LitE (TH.StringL s))
    segToExp (SpliceSeg p expr) = case parseHsExpr expr of
        Left err -> fail ("JS interpolation at " ++ fmtPos p ++ ": " ++ err)
        Right hsE -> [|unJsVal (toJsVal $(pure hsE))|]

quoteJsExp :: Pos -> String -> TH.Q TH.Exp
quoteJsExp start raw = do
    parts <- quoteJsPartsExp start raw
    case parts of
        [] -> [|Js ""|]
        [e] -> [|Js $(pure e)|]
        _ -> [|Js (concat $(pure (TH.ListE parts)))|]

{-# LANGUAGE TemplateHaskellQuotes #-}

{- | Compile-time CSS syntax validator and quasiquoter builder. Checks balanced
braces/brackets/parens, string literals, unclosed comments, and @</style@ safety.
-}
module Sabela.Notebook.Quote.Css (
    validateCss,
    quoteCssPartsExp,
    quoteCssExp,
) where

import Data.Char (toLower)
import Data.List (isPrefixOf)
import qualified Language.Haskell.TH as TH
import Sabela.Notebook.Markup (Css (..), ToCssVal (..))
import Sabela.Notebook.Quote.HsExpr (parseHsExpr)
import Sabela.Notebook.Quote.Interpolate (
    Pos (..),
    Segment (..),
    advancePos,
    advanceStr,
    splitInterpolations,
 )

validateCss :: Pos -> String -> Either String [Segment]
validateCss start raw = do
    segs <- splitInterpolations start raw
    checkStructure segs
    Right segs

checkStructure :: [Segment] -> Either String ()
checkStructure = go []
  where
    go [] [] = Right ()
    go ((op, p) : _) [] =
        Left ("CSS syntax error: unclosed '" ++ [op] ++ "' opened at " ++ fmtPos p)
    go stk (SpliceSeg _ _ : rest) = go stk rest
    go stk (LitSeg p s : rest) = scanLit p stk s >>= (`go` rest)

scanLit :: Pos -> [(Char, Pos)] -> String -> Either String [(Char, Pos)]
scanLit _ stk [] = Right stk
scanLit p _ s
    | "</style" `isPrefixOf` map toLower (take 7 s) =
        Left ("CSS syntax error: '</style' is not allowed inside CSS at " ++ fmtPos p)
scanLit p stk ('/' : '*' : rest) =
    case skipComment (advanceStr p "/*") rest of
        Left err -> Left err
        Right (p', rest') -> scanLit p' stk rest'
scanLit p stk (q : rest)
    | q == '\'' || q == '"' =
        case skipStr q p (advancePos p q) rest of
            Left err -> Left err
            Right (p', rest') -> scanLit p' stk rest'
scanLit p stk (c : rest)
    | c `elem` ("([{" :: String) = scanLit (advancePos p c) ((c, p) : stk) rest
    | c `elem` (")]}" :: String) = case stk of
        ((op, _) : stk') | matches op c -> scanLit (advancePos p c) stk' rest
        ((op, opP) : _) ->
            Left
                ( "CSS syntax error: mismatched '"
                    ++ [c]
                    ++ "' at "
                    ++ fmtPos p
                    ++ " (opened '"
                    ++ [op]
                    ++ "' at "
                    ++ fmtPos opP
                    ++ ")"
                )
        [] -> Left ("CSS syntax error: unexpected '" ++ [c] ++ "' at " ++ fmtPos p)
    | otherwise = scanLit (advancePos p c) stk rest

matches :: Char -> Char -> Bool
matches '(' ')' = True
matches '[' ']' = True
matches '{' '}' = True
matches _ _ = False

skipComment :: Pos -> String -> Either String (Pos, String)
skipComment p [] = Left ("CSS syntax error: unclosed /* comment at " ++ fmtPos p)
skipComment p ('*' : '/' : rest) = Right (advanceStr p "*/", rest)
skipComment p (c : rest) = skipComment (advancePos p c) rest

skipStr :: Char -> Pos -> Pos -> String -> Either String (Pos, String)
skipStr _ openP _ [] = Left ("CSS syntax error: unclosed string opened at " ++ fmtPos openP)
skipStr _ _ p s
    | "</style" `isPrefixOf` map toLower (take 7 s) =
        Left ("CSS syntax error: '</style' is not allowed inside CSS at " ++ fmtPos p)
skipStr q openP p ('\\' : c : rest) = skipStr q openP (advanceStr p ['\\', c]) rest
skipStr q openP p (c : rest)
    | c == q = Right (advancePos p c, rest)
    | otherwise = skipStr q openP (advancePos p c) rest

quoteCssPartsExp :: Pos -> String -> TH.Q [TH.Exp]
quoteCssPartsExp start raw = do
    segs <- either fail pure (validateCss start raw)
    mapM segToExp segs
  where
    segToExp (LitSeg _ s) = pure (TH.LitE (TH.StringL s))
    segToExp (SpliceSeg p expr) = case parseHsExpr expr of
        Left err -> fail ("CSS interpolation at " ++ fmtPos p ++ ": " ++ err)
        Right hsE -> [|toCssVal $(pure hsE)|]

quoteCssExp :: Pos -> String -> TH.Q TH.Exp
quoteCssExp start raw = do
    parts <- quoteCssPartsExp start raw
    case parts of
        [] -> [|Css ""|]
        [e] -> [|Css $(pure e)|]
        _ -> [|Css (concat $(pure (TH.ListE parts)))|]

fmtPos :: Pos -> String
fmtPos (Pos l c) = "line " ++ show l ++ ", col " ++ show c

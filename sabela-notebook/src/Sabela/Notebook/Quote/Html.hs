{-# LANGUAGE TemplateHaskellQuotes #-}

{- | Compile-time HTML5 structural and context-typed quasiquoter. Checks void
elements, tag nesting, attribute quoting/duplicates, and delegates inline
@\<script\>@ / @\<style\>@ blocks to the JS and CSS validators.
-}
module Sabela.Notebook.Quote.Html (
    HtmlPart (..),
    parseAndCheckHtml,
    quoteHtmlExp,
) where

import Data.Char (isAlpha, isSpace, toLower)
import Data.List (isPrefixOf)
import qualified Data.Set as S
import qualified Language.Haskell.TH as TH
import Sabela.Notebook.Markup (
    Html (..),
    JsVal (..),
    ToHtml (..),
    ToHtmlAttr (..),
    ToJsVal (..),
    ToScript (..),
    ToStyle (..),
 )
import Sabela.Notebook.Quote.Css (quoteCssPartsExp)
import Sabela.Notebook.Quote.HsExpr (parseHsExpr)
import Sabela.Notebook.Quote.Html.Attr (HtmlPart (..), isTagChar, parseOpenTag)
import Sabela.Notebook.Quote.Interpolate (
    Pos (..),
    Segment (..),
    advancePos,
    advanceStr,
    fmtPos,
    splitInterpolations,
    takeSplice,
 )
import Sabela.Notebook.Quote.Js (quoteJsPartsExp)

voidElements :: S.Set String
voidElements =
    S.fromList
        [ "area"
        , "base"
        , "br"
        , "col"
        , "embed"
        , "hr"
        , "img"
        , "input"
        , "link"
        , "meta"
        , "param"
        , "source"
        , "track"
        , "wbr"
        ]

-- | Parse and structurally validate an HTML5 fragment with @#{expr}@ splices.
parseAndCheckHtml :: Pos -> String -> Either String [HtmlPart]
parseAndCheckHtml start = go start []
  where
    go _ [] [] = Right []
    go _ ((tag, p) : _) [] =
        Left ("HTML error: unclosed <" ++ tag ++ "> opened at " ++ fmtPos p)
    go p stk ('<' : '!' : '-' : '-' : rest) =
        case takeComment (advanceStr p "<!--") "<!--" rest of
            Left err -> Left err
            Right (cmt, p', rest') -> (HpLit cmt :) <$> go p' stk rest'
    go p stk ('<' : '!' : rest) =
        let (decl, rest') = break (== '>') rest
         in case rest' of
                ('>' : r) ->
                    let lit = "<!" ++ decl ++ ">"
                     in (HpLit lit :) <$> go (advanceStr p lit) stk r
                _ -> Left ("HTML error: unclosed <! declaration at " ++ fmtPos p)
    go p stk ('<' : '/' : rest) = do
        (tag, pAfter, rest') <- parseCloseTag p rest
        let low = map toLower tag
        if low `S.member` voidElements
            then
                Left
                    ( "HTML error: void element <"
                        ++ tag
                        ++ "> must not have a closing tag at "
                        ++ fmtPos p
                    )
            else case stk of
                ((openTag, _) : stk')
                    | map toLower openTag == low ->
                        (HpLit ("</" ++ tag ++ ">") :) <$> go pAfter stk' rest'
                ((openTag, openP) : _) ->
                    Left
                        ( "HTML error: mismatched closing tag </"
                            ++ tag
                            ++ "> at "
                            ++ fmtPos p
                            ++ " (expected </"
                            ++ openTag
                            ++ "> for tag opened at "
                            ++ fmtPos openP
                            ++ ")"
                        )
                [] -> Left ("HTML error: unexpected closing tag </" ++ tag ++ "> at " ++ fmtPos p)
    go p stk ('<' : c : rest)
        | isAlpha c = do
            (tag, attrParts, mType, selfClose, pAfter, rest') <- parseOpenTag p (c : rest)
            let low = map toLower tag
                openParts =
                    HpLit ("<" ++ tag) : attrParts ++ [HpLit (if selfClose then "/>" else ">")]
            if selfClose || low `S.member` voidElements
                then (openParts ++) <$> go pAfter stk rest'
                else
                    if low == "script"
                        then do
                            (bodyParts, closeLit, pEnd, rest'') <-
                                parseRawElement "script" mType pAfter rest'
                            ((openParts ++ bodyParts ++ [HpLit closeLit]) ++) <$> go pEnd stk rest''
                        else
                            if low == "style"
                                then do
                                    (bodyParts, closeLit, pEnd, rest'') <-
                                        parseRawElement "style" Nothing pAfter rest'
                                    ((openParts ++ bodyParts ++ [HpLit closeLit]) ++)
                                        <$> go pEnd stk rest''
                                else (openParts ++) <$> go pAfter ((tag, p) : stk) rest'
    go p stk ('\\' : '#' : '{' : rest) =
        (HpLit "#{" :) <$> go (advanceStr p "\\#{") stk rest
    go p stk ('#' : '{' : rest) = do
        (expr, p', rest') <- takeSplice (advanceStr p "#{") rest
        (HpChild p expr :) <$> go p' stk rest'
    go p stk s =
        let (txt, rest) = takeText s
         in (HpLit txt :) <$> go (advanceStr p txt) stk rest

takeText :: String -> (String, String)
takeText [] = ([], [])
takeText s@('<' : _) = ([], s)
takeText s@('#' : '{' : _) = ([], s)
takeText s@('\\' : '#' : '{' : _) = ([], s)
takeText (c : cs) = let (t, r) = takeText cs in (c : t, r)

takeComment :: Pos -> String -> String -> Either String (String, Pos, String)
takeComment p _ [] = Left ("HTML error: unclosed <!-- comment at " ++ fmtPos p)
takeComment p acc ('-' : '-' : '>' : rest) = Right (acc ++ "-->", advanceStr p "-->", rest)
takeComment p acc (c : rest) = takeComment (advancePos p c) (acc ++ [c]) rest

parseCloseTag :: Pos -> String -> Either String (String, Pos, String)
parseCloseTag openP s =
    let p0 = advanceStr openP "</"
        (tag, r1) = span isTagChar s
        (ws, r2) = span isSpace r1
     in if null tag
            then Left ("HTML error: missing tag name in closing tag at " ++ fmtPos openP)
            else case r2 of
                ('>' : r3) -> Right (tag, advancePos (advanceStr (advanceStr p0 tag) ws) '>', r3)
                _ -> Left ("HTML error: expected '>' after </" ++ tag ++ " at " ++ fmtPos openP)

parseRawElement ::
    String ->
    Maybe String ->
    Pos ->
    String ->
    Either String ([HtmlPart], String, Pos, String)
parseRawElement tag mType bodyStart src = do
    (body, closeLit, pEnd, rest) <- takeUntilClose tag bodyStart "" src
    let isJson =
            fmap (map toLower) mType
                `elem` [Just "application/json", Just "application/ld+json"]
        trimmed = trim body
    parts <-
        if tag == "style"
            then case soleSplice bodyStart trimmed of
                Just (sp, expr) -> Right [HpStyleSplice sp expr]
                Nothing -> Right [HpStyleInline bodyStart body]
            else
                if isJson
                    then map jsonSeg <$> splitInterpolations bodyStart body
                    else case soleSplice bodyStart trimmed of
                        Just (sp, expr) -> Right [HpScriptSplice sp expr]
                        Nothing -> Right [HpScriptInline bodyStart body]
    Right (parts, closeLit, pEnd, rest)
  where
    jsonSeg (LitSeg _ s) = HpLit s
    jsonSeg (SpliceSeg sp e) = HpJsonSplice sp e

soleSplice :: Pos -> String -> Maybe (Pos, String)
soleSplice p s = case splitInterpolations p s of
    Right [SpliceSeg sp expr] -> Just (sp, expr)
    _ -> Nothing

takeUntilClose ::
    String -> Pos -> String -> String -> Either String (String, String, Pos, String)
takeUntilClose tag openP _ [] =
    Left ("HTML error: unclosed <" ++ tag ++ "> starting at " ++ fmtPos openP)
takeUntilClose tag openP acc s@(c : cs)
    | ("</" ++ tag) `isPrefixOf` map toLower (take (2 + length tag) s) =
        let (closeHead, afterTag) = splitAt (2 + length tag) s
            (ws, afterWs) = span isSpace afterTag
         in case afterWs of
                ('>' : rest) ->
                    let closeLit = closeHead ++ ws ++ ">"
                        pBody = advanceStr openP (reverse acc)
                     in Right (reverse acc, closeLit, advanceStr pBody closeLit, rest)
                _ -> takeUntilClose tag openP (c : acc) cs
    | otherwise = takeUntilClose tag openP (c : acc) cs

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

quoteHtmlExp :: Pos -> String -> TH.Q TH.Exp
quoteHtmlExp start raw = do
    parts <- either fail pure (parseAndCheckHtml start raw)
    exps <- concat <$> mapM partToExps parts
    case exps of
        [] -> [|Html ""|]
        [e] -> [|Html $(pure e)|]
        _ -> [|Html (concat $(pure (TH.ListE exps)))|]

partToExps :: HtmlPart -> TH.Q [TH.Exp]
partToExps (HpLit s) = pure [TH.LitE (TH.StringL s)]
partToExps (HpChild p expr) = do
    e <- parseOrFail "HTML" p expr
    pure <$> [|unHtml (toHtml $(pure e))|]
partToExps (HpAttrVal p expr) = do
    e <- parseOrFail "HTML attribute" p expr
    pure <$> [|toHtmlAttr $(pure e)|]
partToExps (HpScriptSplice p expr) = do
    e <- parseOrFail "HTML <script>" p expr
    pure <$> [|toScript $(pure e)|]
partToExps (HpScriptInline p body) = quoteJsPartsExp p body
partToExps (HpJsonSplice p expr) = do
    e <- parseOrFail "HTML JSON <script>" p expr
    pure <$> [|unJsVal (toJsVal $(pure e))|]
partToExps (HpStyleSplice p expr) = do
    e <- parseOrFail "HTML <style>" p expr
    pure <$> [|toStyle $(pure e)|]
partToExps (HpStyleInline p body) = quoteCssPartsExp p body

parseOrFail :: String -> Pos -> String -> TH.Q TH.Exp
parseOrFail ctx p expr = case parseHsExpr expr of
    Left err -> fail (ctx ++ " interpolation at " ++ fmtPos p ++ ": " ++ err)
    Right e -> pure e

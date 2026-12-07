{- | Attribute and tag-header parser for the HTML5 quasiquoter, validating
quoting, attribute syntax, and duplicate attribute names.
-}
module Sabela.Notebook.Quote.Html.Attr (
    HtmlPart (..),
    parseOpenTag,
    isTagChar,
) where

import Data.Char (isAlphaNum, isSpace, toLower)
import qualified Data.Set as S
import Sabela.Notebook.Quote.Interpolate (
    Pos (..),
    Segment (..),
    advancePos,
    advanceStr,
    fmtPos,
    splitInterpolations,
    takeSplice,
 )

data HtmlPart
    = HpLit !String
    | HpChild !Pos !String
    | HpAttrVal !Pos !String
    | HpScriptSplice !Pos !String
    | HpScriptInline !Pos !String
    | HpJsonSplice !Pos !String
    | HpStyleSplice !Pos !String
    | HpStyleInline !Pos !String
    deriving (Eq, Show)

parseOpenTag ::
    Pos ->
    String ->
    Either String (String, [HtmlPart], Maybe String, Bool, Pos, String)
parseOpenTag openP s =
    let (tag, r1) = span isTagChar s
        p1 = advanceStr (advancePos openP '<') tag
     in do
            (parts, mType, selfClose, pEnd, rest) <- parseAttrs p1 S.empty Nothing r1
            Right (tag, parts, mType, selfClose, pEnd, rest)

parseAttrs ::
    Pos ->
    S.Set String ->
    Maybe String ->
    String ->
    Either String ([HtmlPart], Maybe String, Bool, Pos, String)
parseAttrs p seen mType s =
    let (ws, r1) = span isSpace s
        p1 = advanceStr p ws
     in case r1 of
            [] -> Left ("HTML error: unclosed opening tag at " ++ fmtPos p1)
            ('>' : rest) -> Right ([], mType, False, advancePos p1 '>', rest)
            ('/' : '>' : rest) -> Right ([], mType, True, advanceStr p1 "/>", rest)
            _ -> parseOneAttr ws p1 seen mType r1

parseOneAttr ::
    String ->
    Pos ->
    S.Set String ->
    Maybe String ->
    String ->
    Either String ([HtmlPart], Maybe String, Bool, Pos, String)
parseOneAttr ws p1 seen mType r1 = do
    let (name, r2) = span isAttrChar r1
    if null name
        then Left ("HTML error: invalid attribute syntax at " ++ fmtPos p1)
        else do
            let lowName = map toLower name
            if lowName `S.member` seen
                then Left ("HTML error: duplicate attribute '" ++ name ++ "' at " ++ fmtPos p1)
                else do
                    let p2 = advanceStr p1 name
                        (ws2, r3) = span isSpace r2
                        p3 = advanceStr p2 ws2
                        seen' = S.insert lowName seen
                    case r3 of
                        ('=' : r4) -> do
                            let (ws3, r5) = span isSpace r4
                                p4 = advanceStr (advancePos p3 '=') ws3
                            (valParts, mLitVal, p5, r6) <- parseAttrVal p4 r5
                            let mType' = if lowName == "type" then mLitVal else mType
                                here = HpLit (ws ++ name ++ "=") : valParts
                            (more, mt, sc, pEnd, rEnd) <- parseAttrs p5 seen' mType' r6
                            Right (here ++ more, mt, sc, pEnd, rEnd)
                        _ -> do
                            (more, mt, sc, pEnd, rEnd) <- parseAttrs p3 seen' mType r3
                            Right (HpLit (ws ++ name) : more, mt, sc, pEnd, rEnd)

parseAttrVal ::
    Pos -> String -> Either String ([HtmlPart], Maybe String, Pos, String)
parseAttrVal p ('#' : '{' : rest) = do
    (expr, p', rest') <- takeSplice (advanceStr p "#{") rest
    Right ([HpLit "\"", HpAttrVal p expr, HpLit "\""], Nothing, p', rest')
parseAttrVal p (q : rest)
    | q == '"' || q == '\'' = do
        (raw, p', rest') <- takeQuoted q p (advancePos p q) "" rest
        segs <- splitInterpolations (advancePos p q) raw
        let parts = HpLit [q] : map segToAttrPart segs ++ [HpLit [q]]
            mLit = case segs of
                [LitSeg _ v] -> Just v
                [] -> Just ""
                _ -> Nothing
        Right (parts, mLit, p', rest')
  where
    segToAttrPart (LitSeg _ t) = HpLit t
    segToAttrPart (SpliceSeg sp e) = HpAttrVal sp e
parseAttrVal p s =
    let (val, rest) = break (\c -> isSpace c || c `elem` ("'\"><=`" :: String)) s
     in if null val
            then Left ("HTML error: missing attribute value at " ++ fmtPos p)
            else Right ([HpLit val], Just val, advanceStr p val, rest)

takeQuoted ::
    Char -> Pos -> Pos -> String -> String -> Either String (String, Pos, String)
takeQuoted _ openP _ _ [] =
    Left ("HTML error: unclosed attribute quote opened at " ++ fmtPos openP)
takeQuoted q _ p acc (c : rest)
    | c == q = Right (reverse acc, advancePos p c, rest)
    | otherwise = takeQuoted q p (advancePos p c) (c : acc) rest

isTagChar :: Char -> Bool
isTagChar c = isAlphaNum c || c == '-' || c == ':'

isAttrChar :: Char -> Bool
isAttrChar c = not (isSpace c) && c `notElem` ("\"'>/=\\" :: String)

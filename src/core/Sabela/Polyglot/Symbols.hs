{-# LANGUAGE OverloadedStrings #-}

{- | Pure top-level symbol extraction (defs and free uses) for Python and R
cells, used by "Sabela.Polyglot" and "Sabela.Topo".
-}
module Sabela.Polyglot.Symbols (
    emptySymbols,
    pythonCellSymbols,
    rCellSymbols,
    isSafeHaskellBinder,
) where

import Data.Char (isAlpha, isAlphaNum, isLower)
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Sabela.Parse (CellSymbols (..))

emptySymbols :: CellSymbols
emptySymbols = CellSymbols S.empty S.empty S.empty S.empty S.empty S.empty

pythonCellSymbols :: Text -> CellSymbols
pythonCellSymbols src =
    let cleaned = stripHashCommentsAndStrings src
        defs = S.fromList (concatMap pyTopDefs (T.lines cleaned))
        uses = extractIdents isPyIdentStart isPyIdentChar cleaned `S.difference` (defs <> pyKeywords)
     in emptySymbols{csDefs = defs, csUses = uses}

rCellSymbols :: Text -> CellSymbols
rCellSymbols src =
    let cleaned = stripHashCommentsAndStrings src
        defs = S.fromList (concatMap rTopDefs (T.lines cleaned))
        uses = extractIdents isRIdentStart isRIdentChar cleaned `S.difference` (defs <> rKeywords)
     in emptySymbols{csDefs = defs, csUses = uses}

pyTopDefs :: Text -> [Text]
pyTopDefs line
    | T.null line || T.head line == ' ' || T.head line == '\t' = []
    | Just rest <- T.stripPrefix "def " line = takeIdent isPyIdentChar rest
    | Just rest <- T.stripPrefix "async def " line = takeIdent isPyIdentChar rest
    | Just rest <- T.stripPrefix "class " line = takeIdent isPyIdentChar rest
    | Just rest <- T.stripPrefix "import " line = pyImportDefs rest
    | Just rest <- T.stripPrefix "from " line = pyFromImportDefs rest
    | otherwise = pyAssignDefs line

pyImportDefs :: Text -> [Text]
pyImportDefs rest =
    [ aliasOf (T.strip item)
    | item <- T.splitOn "," rest
    , not (T.null (T.strip item))
    ]
  where
    aliasOf item = case T.splitOn " as " item of
        [_, a] -> T.takeWhile isPyIdentChar (T.strip a)
        _ -> T.takeWhile isPyIdentChar (T.strip item)

pyFromImportDefs :: Text -> [Text]
pyFromImportDefs rest = case T.splitOn " import " rest of
    [_, rhs] -> pyImportDefs (T.filter (`notElem` ("()" :: String)) rhs)
    _ -> []

pyAssignDefs :: Text -> [Text]
pyAssignDefs line = case splitSingleEq line of
    Nothing -> []
    Just lhs ->
        let lhsBase = T.takeWhile (/= ':') lhs
         in [ n
            | part <- T.splitOn "," lhsBase
            , let n = T.strip part
            , isValidIdent isPyIdentStart isPyIdentChar n
            , not (S.member n pyKeywords)
            ]

rTopDefs :: Text -> [Text]
rTopDefs line
    | T.null line || T.head line == ' ' || T.head line == '\t' = []
    | Just lhs <- splitArrowAssign line = rLhsIdent lhs
    | Just lhs <- splitSingleEq line = rLhsIdent lhs
    | otherwise = []
  where
    rLhsIdent lhs =
        let n = T.strip lhs
         in [n | isValidIdent isRIdentStart isRIdentChar n, not (S.member n rKeywords)]

splitArrowAssign :: Text -> Maybe Text
splitArrowAssign t =
    case T.breakOn "<-" t of
        (lhs, rhs)
            | not (T.null rhs) ->
                Just (fromMaybe lhs (T.stripSuffix "<" lhs))
        _ -> Nothing

splitSingleEq :: Text -> Maybe Text
splitSingleEq t = go 0
  where
    len = T.length t
    go i
        | i >= len = Nothing
        | T.index t i == '=' =
            let prev = if i > 0 then T.index t (i - 1) else ' '
                next = if i + 1 < len then T.index t (i + 1) else ' '
             in if prev `elem` ("=!<>+-*/%&|^:" :: String) || next == '='
                    then go (i + 1)
                    else Just (T.take i t)
        | otherwise = go (i + 1)

takeIdent :: (Char -> Bool) -> Text -> [Text]
takeIdent p t =
    let n = T.takeWhile p (T.stripStart t)
     in [n | not (T.null n)]

isPyIdentStart, isPyIdentChar, isRIdentStart, isRIdentChar :: Char -> Bool
isPyIdentStart c = isAlpha c || c == '_'
isPyIdentChar c = isAlphaNum c || c == '_'
isRIdentStart c = isAlpha c || c == '_' || c == '.'
isRIdentChar c = isAlphaNum c || c == '_' || c == '.'

isValidIdent :: (Char -> Bool) -> (Char -> Bool) -> Text -> Bool
isValidIdent pStart pChar t = case T.uncons t of
    Just (c, rest) -> pStart c && T.all pChar rest
    Nothing -> False

isSafeHaskellBinder :: Text -> Bool
isSafeHaskellBinder t =
    not (S.member t hsKeywords) && case T.uncons t of
        Just (c, rest) -> isLower c && T.all (\x -> isAlphaNum x || x == '_') rest
        Nothing -> False

extractIdents :: (Char -> Bool) -> (Char -> Bool) -> Text -> S.Set Text
extractIdents pStart pChar = S.fromList . go
  where
    go t = case T.uncons t of
        Nothing -> []
        Just (c, _)
            | pStart c ->
                let (tok, rest) = T.span pChar t
                 in tok : go rest
            | otherwise -> go (T.dropWhile (not . pStart) t)

-- | Blank out string literals and @# ...@ comments while preserving newlines.
stripHashCommentsAndStrings :: Text -> Text
stripHashCommentsAndStrings = T.pack . go . T.unpack
  where
    go [] = []
    go ('#' : cs) = let (_, rest) = break (== '\n') cs in go rest
    go ('"' : '"' : '"' : cs) = ' ' : skipTriple '"' cs
    go ('\'' : '\'' : '\'' : cs) = ' ' : skipTriple '\'' cs
    go ('"' : cs) = ' ' : skipQuoted '"' cs
    go ('\'' : cs) = ' ' : skipQuoted '\'' cs
    go (c : cs) = c : go cs

    skipTriple _ [] = []
    skipTriple q (a : b : c : rest)
        | a == q && b == q && c == q = ' ' : go rest
    skipTriple q ('\n' : rest) = '\n' : skipTriple q rest
    skipTriple q (_ : rest) = skipTriple q rest

    skipQuoted _ [] = []
    skipQuoted q ('\\' : _ : rest) = skipQuoted q rest
    skipQuoted q (c : rest)
        | c == q = ' ' : go rest
        | c == '\n' = '\n' : go rest
        | otherwise = skipQuoted q rest

hsKeywords, pyKeywords, rKeywords :: S.Set Text
hsKeywords =
    S.fromList $
        T.words
            "case class data default deriving do else forall foreign hiding if \
            \import in infix infixl infixr instance let mdo module newtype of \
            \proc qualified rec then type where"
pyKeywords =
    S.fromList $
        T.words
            "False None True and as assert async await break class continue def \
            \del elif else except finally for from global if import in is lambda \
            \nonlocal not or pass raise return try while with yield print len \
            \range list dict set tuple str int float bool sum min max abs zip \
            \map filter enumerate sorted round"
rKeywords =
    S.fromList $
        T.words
            "if else repeat while function for in next break TRUE FALSE NULL \
            \Inf NaN NA T F c list data.frame library require return print cat \
            \paste paste0 sprintf seq rep mean sum sqrt abs min max range length \
            \names summary predict plot lines points abline grid par rug"

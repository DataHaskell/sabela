{-# LANGUAGE OverloadedStrings #-}

{- | Turning a chart expression into a function of its table and columns.
A builder chart is one expression over one table, with every column written
as @(DT.col \@"name")@. Lifted out as it stands it would only fit a table
with those exact columns, so the table, each column and the title become
arguments, and the notebook keeps a call that passes back what it had.
-}
module Sabela.Components.ExtractChart (
    ChartFunction (..),
    chartFunction,
    functionNameFor,
) where

import Data.Char (isAlphaNum, isLower, toLower)
import Data.Text (Text)
import qualified Data.Text as T
import Sabela.Api.Viz.Source (chartOperand)

data ChartFunction = ChartFunction
    { cfName :: Text
    , cfDefinition :: [Text]
    , cfCall :: Text
    , cfParams :: [Text]
    -- ^ @-- Sabela: param=…@ header lines: name, kind, and the value it had.
    }
    deriving (Eq, Show)

-- | @Components.Charts.Revenue@ is called as @revenue@.
functionNameFor :: Text -> Text
functionNameFor modName = case T.uncons (last ("chart" : T.splitOn "." modName)) of
    Just (c, rest) -> T.cons (toLower c) rest
    Nothing -> "chart"

-- | An argument lifted out of the expression: its name, kind and old value.
data Param = Param {pName :: Text, pKind :: Text, pValue :: Text}

{- | The function for an expression that starts @C.chart table@, or Nothing
when the lines are some other expression.
-}
chartFunction :: Text -> [Text] -> Maybe ChartFunction
chartFunction name ls = case ls of
    (l : rest)
        | Just after <- T.stripPrefix "C.chart " (T.stripStart l)
        , let table = T.strip (chartOperand after)
        , isTable table ->
            Just
                (build name table (("C.chart tbl" <> T.drop (T.length table) after) : rest))
    _ -> Nothing
  where
    -- A binding, or a parenthesised expression such as a table with its
    -- filters; the filters stay with the caller, who passes the result in.
    isTable t = case T.uncons t of
        Just (c, _) -> isLower c || c == '_' || (c == '(' && ")" `T.isSuffixOf` t)
        Nothing -> False

build :: Text -> Text -> [Text] -> ChartFunction
build name table ls =
    ChartFunction
        { cfName = name
        , cfDefinition =
            describe name params
                ++ T.unwords (name : map pName params ++ ["tbl ="])
                : map ("    " <>) (filter (not . T.null . T.strip) body)
        , cfCall = T.unwords (name : map argOf params ++ [table])
        , cfParams =
            [ "-- Sabela: param=" <> T.unwords [pName p, kindOf p, pValue p]
            | p <- params ++ [Param "tbl" "table" table]
            ]
        }
  where
    (params, body) = foldl liftLine ([], []) ls
    summed = summedChannels ls
    needsNumber p = pKind p == "column" && pName p `elem` map fst summed
    kindOf p = case lookup (pName p) summed of
        Just how | pKind p == "column" -> "column:number:" <> how
        _ -> pKind p
    argOf p
        | pKind p == "column" = "(DT.col @" <> quoted (pValue p) <> ")"
        | otherwise = quoted (pValue p)
    describe _ ps =
        ["{- | Draws this chart from any table.", ""]
            ++ map argDoc ps
            ++ ["* @tbl@: the table to draw from (was @" <> table <> "@)", "-}"]
    argDoc p
        | pKind p == "text" = "* @" <> pName p <> "@: the chart's title"
        | needsNumber p =
            "* @"
                <> pName p
                <> "@: a column of numbers, which the chart adds up or averages (was @"
                <> pValue p
                <> "@)"
        | otherwise = "* @" <> pName p <> "@: a column (was @" <> pValue p <> "@)"

{- | The arguments a chart combines with arithmetic, and how:
@C.aggregateOn C.Y C.Sum@ makes @yCol@ one, summed. A count works on
anything, so it does not.
-}
summedChannels :: [Text] -> [(Text, Text)]
summedChannels ls =
    [ (T.toLower (T.take 1 chan) <> T.drop 1 chan <> "Col", T.toLower (T.drop 2 agg))
    | l <- ls
    , (_, rest) <- [T.breakOn mark l]
    , not (T.null rest)
    , (chan : agg : _) <- [T.words (T.drop (T.length mark) rest)]
    , agg `elem` ["C.Sum", "C.Mean", "C.Median", "C.Min", "C.Max"]
    ]
  where
    mark = "C.aggregateOn C."

quoted :: Text -> Text
quoted t = "\"" <> T.replace "\"" "\\\"" (T.replace "\\" "\\\\" t) <> "\""

-- | Lift one line's columns and title, keeping the arguments in order.
liftLine :: ([Param], [Text]) -> Text -> ([Param], [Text])
liftLine (params, done) l = case T.breakOn titleMark l of
    (before, rest)
        | not (T.null rest)
        , Just title <- stringLiteral (T.drop (T.length titleMark) rest) ->
            (params ++ [Param "title" "text" title], done ++ [before <> "C.title title"])
    _ ->
        let (params', l') = liftColumns (channelOf l) params l
         in (params', done ++ [l'])
  where
    titleMark = "C.title "

-- | The text of a leading string literal, without its quotes.
stringLiteral :: Text -> Maybe Text
stringLiteral t = case T.uncons (T.strip t) of
    Just ('"', rest) | "\"" `T.isSuffixOf` rest -> Just (T.replace "\\\"" "\"" (T.dropEnd 1 rest))
    _ -> Nothing

-- | @C.enc C.X …@ names its argument @xCol@; any other line says @col@.
channelOf :: Text -> Text
channelOf l = case T.breakOn "C.enc C." l of
    (_, rest)
        | not (T.null rest) ->
            let chan = T.takeWhile isAlphaNum (T.drop (T.length "C.enc C.") rest)
             in T.toLower (T.take 1 chan) <> T.drop 1 chan <> "Col"
    _ -> "col"

-- | Replace each @(DT.col \@"name")@ on a line with a fresh argument.
liftColumns :: Text -> [Param] -> Text -> ([Param], Text)
liftColumns base params l = case T.breakOn colMark l of
    (before, rest)
        | not (T.null rest)
        , (col, after) <- T.breakOn "\")" (T.drop (T.length colMark) rest)
        , not (T.null after) ->
            let p = Param (freshName base params) "column" col
                (params', tailText) = liftColumns base (params ++ [p]) (T.drop 2 after)
             in (params', before <> pName p <> tailText)
    _ -> (params, l)
  where
    colMark = "(DT.col @\""

freshName :: Text -> [Param] -> Text
freshName base params =
    case filter (`notElem` map pName params) candidates of
        (n : _) -> n
        [] -> base
  where
    candidates = base : [base <> T.pack (show i) | i <- [2 :: Int ..]]

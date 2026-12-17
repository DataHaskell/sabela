{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

{- | Typed relational join planner and canonical @DataFrame.Typed@ codegen.
Resolves key guessing, collision-free table-suffixed renames, and join source
generation in pure Haskell shared by the Visualize panel and @siza@.
-}
module Sabela.Api.Viz.Join (
    JoinKind (..),
    JoinPlanRequest (..),
    JoinPlanResult (..),
    joinKindFn,
    joinSharedPairs,
    guessJoinKeys,
    joinLeftRenames,
    joinRightRenames,
    joinHeadlinePair,
    renderJoinSource,
    planJoin,
) where

import Data.Aeson (
    FromJSON (..),
    ToJSON (..),
    Value (String),
    object,
    withObject,
    withText,
    (.!=),
    (.:),
    (.:?),
    (.=),
 )
import Data.Char (isAlphaNum, isAsciiLower)
import Data.List (find, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Sabela.Api.Viz.Filter (hsStringLit)
import Sabela.Api.Viz.Role

data JoinKind = InnerJoin | LeftJoin | RightJoin | FullOuterJoin
    deriving (Eq, Generic, Show)

joinKindFn :: JoinKind -> Text
joinKindFn InnerJoin = "innerJoin"
joinKindFn LeftJoin = "leftJoin"
joinKindFn RightJoin = "rightJoin"
joinKindFn FullOuterJoin = "fullOuterJoin"

instance ToJSON JoinKind where
    toJSON = String . joinKindFn

instance FromJSON JoinKind where
    parseJSON = withText "JoinKind" $ \case
        "innerJoin" -> pure InnerJoin
        "leftJoin" -> pure LeftJoin
        "rightJoin" -> pure RightJoin
        "fullOuterJoin" -> pure FullOuterJoin
        other -> fail ("unknown join kind: " <> T.unpack other)

data JoinPlanRequest = JoinPlanRequest
    { jprLeft :: !Text
    , jprRight :: !Text
    , jprLeftCols :: ![ColumnProfile]
    , jprRightCols :: ![ColumnProfile]
    , jprKeys :: ![(Text, Text)]
    , jprKind :: !JoinKind
    , jprName :: !Text
    }
    deriving (Eq, Generic, Show)

instance FromJSON JoinPlanRequest where
    parseJSON = withObject "JoinPlanRequest" $ \o ->
        JoinPlanRequest
            <$> o .: "left"
            <*> o .: "right"
            <*> o .:? "leftCols" .!= []
            <*> o .:? "rightCols" .!= []
            <*> o .:? "keys" .!= []
            <*> o .:? "how" .!= InnerJoin
            <*> o .:? "name" .!= "joined"

instance ToJSON JoinPlanRequest where
    toJSON r =
        object
            [ "left" .= jprLeft r
            , "right" .= jprRight r
            , "leftCols" .= jprLeftCols r
            , "rightCols" .= jprRightCols r
            , "keys" .= jprKeys r
            , "how" .= jprKind r
            , "name" .= jprName r
            ]

data JoinPlanResult = JoinPlanResult
    { jpKeys :: ![(Text, Text)]
    , jpLeftRenames :: ![(Text, Text)]
    , jpRightRenames :: ![(Text, Text)]
    , jpHeadlinePair :: ![Text]
    , jpSource :: !Text
    , jpProblem :: !(Maybe Text)
    }
    deriving (Eq, Generic, Show)

instance ToJSON JoinPlanResult where
    toJSON r =
        object
            [ "keys" .= jpKeys r
            , "leftRenames" .= jpLeftRenames r
            , "rightRenames" .= jpRightRenames r
            , "headlinePair" .= jpHeadlinePair r
            , "source" .= jpSource r
            , "problem" .= jpProblem r
            ]

instance FromJSON JoinPlanResult where
    parseJSON = withObject "JoinPlanResult" $ \o ->
        JoinPlanResult
            <$> o .: "keys"
            <*> o .: "leftRenames"
            <*> o .: "rightRenames"
            <*> o .: "headlinePair"
            <*> o .: "source"
            <*> o .:? "problem"

normColName :: ColumnProfile -> Text
normColName = T.filter isAlphaNum . T.toLower . cpName

joinSharedPairs ::
    [ColumnProfile] -> [ColumnProfile] -> [(ColumnProfile, ColumnProfile)]
joinSharedPairs ls rs =
    [ (a, b)
    | a <- ls
    , b <- rs
    , normColName a == normColName b
    , baseType a == baseType b
    ]

roleRank :: ColumnRole -> Int
roleRank RoleLabel = 0
roleRank RoleCategory = 1
roleRank RoleIdentifier = 2
roleRank RoleTime = 3
roleRank RoleConstant = 8
roleRank RoleMeasure = 9

guessJoinKeys :: [ColumnProfile] -> [ColumnProfile] -> [(Text, Text)]
guessJoinKeys ls rs = case rankedShared of
    ((a, b) : _) -> [(cpName a, cpName b)]
    [] -> case textFallback of
        ((a, b) : _) -> [(cpName a, cpName b)]
        [] -> case (ls, rs) of
            (a : _, b : _) -> [(cpName a, cpName b)]
            _ -> []
  where
    rankedShared =
        sortOn (roleRank . columnRole . fst) $
            filter ((/= RoleMeasure) . columnRole . fst) (joinSharedPairs ls rs)
    textFallback =
        [ (a, b)
        | a <- ls
        , columnKind a == KindText
        , Just b <-
            [find (\d -> baseType d == baseType a && columnRole d /= RoleConstant) rs]
        ]

joinSuffixed :: [Text] -> Text -> Set Text -> ([(Text, Text)], Set Text)
joinSuffixed names table = go names []
  where
    go [] acc taken = (reverse acc, taken)
    go (n : ns) acc taken =
        let to = freshName (n <> "_" <> table) taken
         in go ns ((n, to) : acc) (S.insert to taken)
    freshName cand taken
        | S.member cand taken = freshName (cand <> "_") taken
        | otherwise = cand

joinLeftRenames ::
    Text -> [ColumnProfile] -> [ColumnProfile] -> [(Text, Text)] -> [(Text, Text)]
joinLeftRenames leftTbl lCols rCols keys = fst (joinSuffixed clashes leftTbl taken)
  where
    keysAll = S.fromList (map fst keys ++ map snd keys)
    rNames = S.fromList (map cpName rCols)
    taken = S.fromList (map cpName lCols ++ map cpName rCols)
    clashes =
        [ cpName c
        | c <- lCols
        , S.member (cpName c) rNames
        , not (S.member (cpName c) keysAll)
        ]

joinRightRenames ::
    Text ->
    Text ->
    [ColumnProfile] ->
    [ColumnProfile] ->
    [(Text, Text)] ->
    [(Text, Text)]
joinRightRenames leftTbl rightTbl lCols rCols keys =
    suffixed ++ [(b, a) | (a, b) <- keys, a /= b]
  where
    lNames = S.fromList (map cpName lCols)
    rKeys = S.fromList (map snd keys)
    leftRens = joinLeftRenames leftTbl lCols rCols keys
    taken = S.fromList (map cpName lCols ++ map cpName rCols ++ map snd leftRens)
    clashes =
        [ cpName c
        | c <- rCols
        , S.member (cpName c) lNames
        , not (S.member (cpName c) rKeys)
        ]
    (suffixed, _) = joinSuffixed clashes rightTbl taken

joinOperand :: Text -> [(Text, Text)] -> Text -> Text
joinOperand table [] _ = table
joinOperand table renames indent =
    "( " <> table <> "\n" <> T.intercalate "\n" steps <> "\n" <> indent <> ")"
  where
    step (f, t) = indent <> "    |> DT.rename @" <> hsStringLit f <> " @" <> hsStringLit t
    steps = map step renames

renderJoinSource :: JoinPlanRequest -> [(Text, Text)] -> Text
renderJoinSource req keys =
    if null leftRens && null rightRens
        then
            headImport
                <> "\n"
                <> safeName
                <> " <- pure ("
                <> fn
                <> " "
                <> l
                <> " "
                <> r
                <> ")"
        else
            T.intercalate
                "\n"
                [ headImport <> "import DataFrame ((|>))\n"
                , safeName <> " <-"
                , "    pure $"
                , "        " <> fn
                , pad <> joinOperand l leftRens pad
                , pad <> joinOperand r rightRens pad
                ]
  where
    safeIdent fb t = case T.uncons t of
        Just (c, r')
            | (isAsciiLower c || c == '_')
                && T.all (\x -> isAlphaNum x || x == '_' || x == '\'') r' ->
                t
        _ -> fb
    safeName = safeIdent "joined" (jprName req)
    (l, r) = (safeIdent "leftTbl" (jprLeft req), safeIdent "rightTbl" (jprRight req))
    leftRens = joinLeftRenames l (jprLeftCols req) (jprRightCols req) keys
    rightRens = joinRightRenames l r (jprLeftCols req) (jprRightCols req) keys
    keyLits = T.intercalate ", " (map (hsStringLit . fst) keys)
    headImport = "import qualified DataFrame.Typed as DT\n"
    fn = "DT." <> joinKindFn (jprKind req) <> " @'[" <> keyLits <> "]"
    pad = "          "

joinHeadlinePair ::
    Text -> Text -> [ColumnProfile] -> [ColumnProfile] -> [(Text, Text)] -> [Text]
joinHeadlinePair leftTbl rightTbl lCols rCols keys =
    case (headMeasure lCols (map fst keys), headMeasure rCols (map snd keys)) of
        (Just l, Just r) ->
            [ fromMaybe (cpName l) (M.lookup (cpName l) leftMap)
            , fromMaybe (cpName r) (M.lookup (cpName r) rightMap)
            ]
        _ -> []
  where
    leftMap = M.fromList (joinLeftRenames leftTbl lCols rCols keys)
    rightMap = M.fromList (joinRightRenames leftTbl rightTbl lCols rCols keys)
    headMeasure cols ks =
        let ksSet = S.fromList ks
            ms = [c | c <- cols, columnRole c == RoleMeasure, not (S.member (cpName c) ksSet)]
         in case headlineFirst ms of
                (x : _) -> Just x
                [] -> Nothing

planJoin :: JoinPlanRequest -> JoinPlanResult
planJoin req = JoinPlanResult keys leftRens rightRens pair src problem
  where
    (l, r, lc, rc) = (jprLeft req, jprRight req, jprLeftCols req, jprRightCols req)
    keys = if null (jprKeys req) then guessJoinKeys lc rc else jprKeys req
    leftRens = joinLeftRenames l lc rc keys
    rightRens = joinRightRenames l r lc rc keys
    pair = joinHeadlinePair l r lc rc keys
    src = if null keys then "" else renderJoinSource req keys
    problem
        | l == r = Just "Choose two different tables."
        | null keys = Just "Pick at least one key column to match on."
        | otherwise = Nothing

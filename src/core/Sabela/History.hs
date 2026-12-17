{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What changed in a notebook between two moments, and how to take it back.
An action (a load, a join, a change of chart type, a saved component) is
recorded as the changes it made: cells edited, added or removed, and
component files written or deleted. Undoing applies those changes backwards,
to the cells and files the action touched and nothing else, so work done
since is kept; where something since has changed the same cell, that is a
conflict to report rather than a thing to overwrite.

Cells are found by what they say as well as by their id, because ids are
handed out afresh each time a notebook is opened and a history kept on disk
must still apply after a restart.
-}
module Sabela.History (
    CellSnap (..),
    Snapshot (..),
    Change (..),
    Patch (..),
    Action (..),
    Conflict (..),
    diffSnapshots,
    diffPatch,
    invertChange,
    invertPatch,
    applyChanges,
    applyPatch,
    restartNeeded,
    laterStepsOn,
) where

import Data.Aeson (FromJSON, ToJSON)
import qualified Data.IntSet as IS
import Data.List (find)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

-- | A cell as history sees it: what it is and what it says, not its output.
data CellSnap = CellSnap
    { csId :: Int
    , csType :: Text
    , csLang :: Text
    , csSource :: Text
    }
    deriving (Eq, Generic, Show)

instance ToJSON CellSnap
instance FromJSON CellSnap

-- | The cells in order, and the component files by path.
data Snapshot = Snapshot
    { snCells :: [CellSnap]
    , snFiles :: M.Map FilePath Text
    }
    deriving (Eq, Show)

data Change
    = Edited {chId :: Int, chBefore :: Text, chAfter :: Text}
    | -- | A cell added after the anchor cell (at the top when there is none).
      Inserted {chCell :: CellSnap, chAnchor :: Maybe CellSnap}
    | Removed {chCell :: CellSnap, chAnchor :: Maybe CellSnap}
    | FileChanged
        {chPath :: FilePath, chFileBefore :: Maybe Text, chFileAfter :: Maybe Text}
    deriving (Eq, Generic, Show)

instance ToJSON Change
instance FromJSON Change

data Action = Action
    { acId :: Int
    , acLabel :: Text
    , acKey :: Text
    -- ^ Actions with the same non-empty key, close together in time, are one step.
    , acTime :: Double
    -- ^ Seconds since the epoch.
    , acChanges :: [Change]
    , acUndone :: Bool
    }
    deriving (Eq, Generic, Show)

instance ToJSON Action
instance FromJSON Action

-- | Why a change could not be applied as recorded.
newtype Conflict = Conflict {cfMessage :: Text}
    deriving (Eq, Generic, Show)

instance ToJSON Conflict

-- | The changes that turn the first snapshot into the second.
diffSnapshots :: Snapshot -> Snapshot -> [Change]
diffSnapshots before after = removed ++ inserted ++ edited ++ files
  where
    beforeIds = IS.fromList (map csId (snCells before))
    afterIds = IS.fromList (map csId (snCells after))
    beforeById = M.fromList [(csId c, c) | c <- snCells before]
    withAnchors cs = zip cs (Nothing : map Just cs)
    removed =
        [ Removed c anchor
        | (c, anchor) <- withAnchors (snCells before)
        , not (IS.member (csId c) afterIds)
        ]
    inserted =
        [ Inserted c anchor
        | (c, anchor) <- withAnchors (snCells after)
        , not (IS.member (csId c) beforeIds)
        ]
    edited =
        [ Edited (csId c) (csSource b) (csSource c)
        | c <- snCells after
        , Just b <- [M.lookup (csId c) beforeById]
        , csSource b /= csSource c
        ]
    files =
        [ FileChanged p b a
        | p <- M.keys (M.union (snFiles before) (snFiles after))
        , let b = M.lookup p (snFiles before)
        , let a = M.lookup p (snFiles after)
        , a /= b
        ]

-- | A composable sequence of notebook changes forming an involutive monoid.
newtype Patch = Patch {unPatch :: [Change]}
    deriving (Eq, Generic, Show)

instance Semigroup Patch where
    Patch a <> Patch b = Patch (a ++ b)

instance Monoid Patch where
    mempty = Patch []

diffPatch :: Snapshot -> Snapshot -> Patch
diffPatch before after = Patch (diffSnapshots before after)

invertPatch :: Patch -> Patch
invertPatch = Patch . reverse . map invertChange . unPatch

applyPatch :: Bool -> [Int] -> Patch -> Snapshot -> Either [Conflict] Snapshot
applyPatch force fresh (Patch cs) = applyChanges force fresh cs

-- | The change that takes this one back.
invertChange :: Change -> Change
invertChange ch = case ch of
    Edited i b a -> Edited i a b
    Inserted c anchor -> Removed c anchor
    Removed c anchor -> Inserted c anchor
    FileChanged p b a -> FileChanged p a b

{- | Apply changes to a snapshot. Unforced, a change whose starting point is
no longer what it recorded is reported and nothing is applied. Forced, such a
change is applied where it still can be and skipped where it cannot. Fresh
ids are for cells put back when their old id has since been given away.
-}
applyChanges ::
    Bool -> [Int] -> [Change] -> Snapshot -> Either [Conflict] Snapshot
applyChanges force fresh changes s0
    | null revConflicts || force = Right final
    | otherwise = Left (reverse revConflicts)
  where
    (final, revConflicts, _) = L.foldl' step (s0, [], fresh) changes
    step (s, cs, ids) ch = case applyOne force ids ch s of
        (s', Nothing, ids') -> (s', cs, ids')
        (s', Just c, ids') -> (s', c : cs, ids')

applyOne ::
    Bool -> [Int] -> Change -> Snapshot -> (Snapshot, Maybe Conflict, [Int])
applyOne force ids ch s = case ch of
    Edited i b a -> case locate i b (snCells s) of
        Just c -> (setSource (csId c) a, Nothing, ids)
        Nothing
            | alreadySays i a (snCells s) -> (s, Nothing, ids)
            | force
            , isJust (find ((== i) . csId) (snCells s)) ->
                (setSource i a, Nothing, ids)
            | otherwise -> (s, Just (changedSince b), ids)
    Removed c _ -> case locate (csId c) (csSource c) (snCells s) of
        Just found -> (s{snCells = filter ((/= csId found) . csId) (snCells s)}, Nothing, ids)
        Nothing -> case find ((== csId c) . csId) (snCells s) of
            Just found
                | force ->
                    (s{snCells = filter ((/= csId found) . csId) (snCells s)}, Nothing, ids)
                | otherwise -> (s, Just (changedSince (csSource c)), ids)
            Nothing -> (s, Nothing, ids)
    Inserted c anchor ->
        let taken = csId c `elem` map csId (snCells s)
            (c', ids') = case ids of
                (n : rest) | taken -> (c{csId = n}, rest)
                _ -> (c, ids)
         in (s{snCells = insertAfter anchor c' (snCells s)}, Nothing, ids')
    FileChanged p b a
        | M.lookup p (snFiles s) == b || force ->
            (s{snFiles = M.alter (const a) p (snFiles s)}, Nothing, ids)
        | M.lookup p (snFiles s) == a -> (s, Nothing, ids)
        | otherwise ->
            (s, Just (Conflict (T.pack p <> " has been changed since.")), ids)
  where
    setSource i src =
        s{snCells = [if csId c == i then c{csSource = src} else c | c <- snCells s]}
    changedSince src =
        Conflict
            ( "The cell that starts \8220"
                <> T.take 60 (firstLine src)
                <> "\8221 has been edited since this step."
            )
    firstLine t = case filter (not . T.null . T.strip) (T.lines t) of
        (l : _) -> T.strip l
        [] -> "(empty cell)"

{- | The cell a recorded change is about. It is the cell with that id, if
the notebook has one: then it must still say what was recorded, and a
different cell that happens to say the same (a copy of a chart) is not it.
Only when no cell has the id, because the notebook was opened afresh and ids
were handed out again, is the cell found by what it says.
-}
locate :: Int -> Text -> [CellSnap] -> Maybe CellSnap
locate i src cells = case find ((== i) . csId) cells of
    Just c
        | csSource c == src -> Just c
        | otherwise -> Nothing
    Nothing -> find ((== src) . csSource) cells

-- | Whether the cell a change is about already says this, found the same way.
alreadySays :: Int -> Text -> [CellSnap] -> Bool
alreadySays i src = isJust . locate i src

insertAfter :: Maybe CellSnap -> CellSnap -> [CellSnap] -> [CellSnap]
insertAfter anchor c cells = case anchor >>= \a -> locate (csId a) (csSource a) cells of
    Just a ->
        let (before, rest) = break ((== csId a) . csId) cells
         in before ++ take 1 rest ++ [c] ++ drop 1 rest
    Nothing -> case anchor of
        Nothing -> c : cells
        Just _ -> cells ++ [c]

{- | Do these changes alter what the kernel is built from? A component file,
or a cell that declares packages or extensions, means a restart; anything
else only needs its cells run again.
-}
restartNeeded :: [Change] -> Bool
restartNeeded = any needs
  where
    needs ch = case ch of
        FileChanged{} -> True
        Edited _ b a -> declares b || declares a
        Inserted c _ -> declares (csSource c)
        Removed c _ -> declares (csSource c)
    declares = any (T.isPrefixOf "-- cabal:" . T.strip) . T.lines

-- | The cells a step changed, by id.
touchedCells :: Action -> [Int]
touchedCells a = concatMap ids (acChanges a)
  where
    ids ch = case ch of
        Edited i _ _ -> [i]
        Inserted c _ -> [csId c]
        Removed c _ -> [csId c]
        FileChanged{} -> []

{- | The steps recorded after this one, and not undone, that changed a cell
it changed, oldest first. When a step cannot be taken back because the cell
has moved on, these are why: undoing them first, newest to oldest, brings
the cell back to where this step left it.
-}
laterStepsOn :: Action -> [Action] -> [Action]
laterStepsOn target actions =
    [ a
    | a <- drop 1 (dropWhile ((/= acId target) . acId) actions)
    , not (acUndone a)
    , any (`elem` touchedCells target) (touchedCells a)
    ]

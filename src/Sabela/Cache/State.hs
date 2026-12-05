{- | What the server remembers about the persistent cell cache between a plan
starting and its cells running: the opened cache, the keys and verified hits
the plan computed, and which cells an explicit Run asked to recompute.
-}
module Sabela.Cache.State (
    CellCacheState (..),
    PlanCache (..),
    newCellCacheState,
) where

import Data.IORef (IORef, newIORef)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)

import Sabela.Cache.Disk (CacheRoot, Manifest)

data PlanCache = PlanCache
    { pcGen :: Int
    , pcRoot :: CacheRoot
    , pcKeys :: M.Map Int Text
    -- ^ Every Haskell code cell's key.
    , pcExtras :: M.Map Int Text
    -- ^ The outside inputs each key was computed from, to re-check after a run.
    , pcPersist :: S.Set Int
    -- ^ Cells marked @-- cache: persist@.
    , pcHits :: M.Map Int (FilePath, Manifest)
    -- ^ Verified entries for persist cells this plan runs.
    , pcBypass :: S.Set Int
    -- ^ Cells an explicit Run asked this plan to recompute.
    , pcNotes :: IORef (M.Map Int Text)
    {- ^ Why a cell's entry could not be used (damaged, refused by the kernel),
    shown with the outcome of the run that replaced it.
    -}
    }

data CellCacheState = CellCacheState
    { ccsRoot :: IORef (Maybe CacheRoot)
    , ccsPlan :: IORef (Maybe PlanCache)
    , ccsBypass :: IORef (S.Set Int)
    {- ^ Cells an explicit Run must recompute rather than restore; the next plan
    takes the set over, so it is consumed exactly once.
    -}
    , ccsKernelCrashed :: IORef Bool
    {- ^ Set when the kernel crashes. A plan that restored entries discards them
    if it is set by the end, so a value that crashes its decoder is computed
    afresh next time instead of crashing every replay.
    -}
    }

newCellCacheState :: IO CellCacheState
newCellCacheState =
    CellCacheState
        <$> newIORef Nothing
        <*> newIORef Nothing
        <*> newIORef S.empty
        <*> newIORef False

{-# LANGUAGE DeriveGeneric #-}

{- | Wire types for the notebook's history: opening and closing an action,
listing the steps, and undoing or redoing one.
-}
module Sabela.Api.History (
    HistoryBegin (..),
    ActionInfo (..),
    UndoRequest (..),
    UndoResult (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)

-- | An action is starting: what to call it, and its key for coalescing.
data HistoryBegin = HistoryBegin
    { hbLabel :: Text
    , hbKey :: Maybe Text
    }
    deriving (Eq, Generic, Show)

instance ToJSON HistoryBegin
instance FromJSON HistoryBegin

data ActionInfo = ActionInfo
    { aiId :: Int
    , aiLabel :: Text
    , aiTime :: Double
    , aiUndone :: Bool
    , aiCells :: Int
    -- ^ How many cells the step touched.
    , aiFiles :: Int
    }
    deriving (Eq, Generic, Show)

instance ToJSON ActionInfo
instance FromJSON ActionInfo

{- | Undo (or redo) a step: the latest when no id is given. Forced, it goes
ahead where cells it touched have changed since.
-}
data UndoRequest = UndoRequest
    { urId :: Maybe Int
    , urForce :: Bool
    , urRedo :: Bool
    }
    deriving (Eq, Generic, Show)

instance ToJSON UndoRequest
instance FromJSON UndoRequest

data UndoResult = UndoResult
    { urOk :: Bool
    , urLabel :: Text
    , urConflicts :: [Text]
    , urRestarted :: Bool
    , urLater :: [(Int, Text)]
    {- ^ When refused: the later steps that changed the same cell, oldest
    first. Undoing those first makes this one possible.
    -}
    }
    deriving (Eq, Generic, Show)

instance ToJSON UndoResult
instance FromJSON UndoResult

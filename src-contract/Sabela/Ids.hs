{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Sabela.Ids (
    TurnId (..),
    EditId (..),
    ToolCallId (..),
    Generation (..),
    KernelEpoch (..),
) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Text (Text)

newtype TurnId = TurnId Int
    deriving (Eq, Ord, Show)

instance ToJSON TurnId where
    toJSON (TurnId n) = toJSON n

newtype EditId = EditId Int
    deriving (Eq, Ord, Show)

instance ToJSON EditId where
    toJSON (EditId n) = toJSON n

newtype ToolCallId = ToolCallId Text
    deriving (Eq, Show)

instance ToJSON ToolCallId where
    toJSON (ToolCallId t) = toJSON t

newtype Generation = Generation {unGeneration :: Int}
    deriving (Eq, Ord, Show, Num, Enum, ToJSON, FromJSON)

newtype KernelEpoch = KernelEpoch {unKernelEpoch :: Int}
    deriving (Eq, Ord, Show, Num, Enum, ToJSON, FromJSON)

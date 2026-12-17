{-# LANGUAGE OverloadedStrings #-}

module Sabela.LLM.Ollama.Client.Types (
    ToolCall (..),
    Turn (..),
    rawWithCalls,
) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import Data.Text (Text)

data ToolCall = ToolCall
    { tcName :: Text
    , tcArgs :: Value
    }
    deriving (Eq, Show)

data Turn = Turn
    { turnRaw :: Value
    , turnContent :: Text
    , turnCalls :: [ToolCall]
    }
    deriving (Show)

rawWithCalls :: Value -> [ToolCall] -> Value
rawWithCalls (Object m) calls
    | not (null calls) =
        Object (KM.insert "tool_calls" (toJSON (zipWith callJson origIds calls)) m)
  where
    origIds = existingIds m ++ repeat Nothing
    callJson mId (ToolCall n a) =
        object $
            ["id" .= cid | Just cid <- [mId]]
                ++ ["function" .= object ["name" .= n, "arguments" .= a]]
rawWithCalls v _ = v

existingIds :: KM.KeyMap Value -> [Maybe Text]
existingIds m = case KM.lookup "tool_calls" m of
    Just (Array arr) -> map callIdOf (toList arr)
    _ -> []
  where
    callIdOf (Object c) = case KM.lookup "id" c of
        Just (String s) -> Just s
        _ -> Nothing
    callIdOf _ = Nothing

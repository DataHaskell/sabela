module Sabela.LLM.Tool (ToolSpec (..)) where

import Data.Aeson (Value)
import Data.Text (Text)

data ToolSpec = ToolSpec
    { toolName :: Text
    , toolDescription :: Text
    , toolSchema :: Value
    }
    deriving (Eq, Show)

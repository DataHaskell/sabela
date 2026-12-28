module Sabela.AI.Capabilities.Tools (chatTools, chatToolSpecs) where

import Sabela.AI.Capabilities.Tools.Notebook (notebookTools)
import Sabela.AI.Capabilities.Tools.Query (queryTools)
import Sabela.AI.Capabilities.Tools.Viz (vizTools)
import Sabela.AI.Capabilities.Tools.World (worldTools)
import Sabela.Anthropic.Types (CacheControl (..), ToolDef (..))
import Sabela.LLM.Tool (ToolSpec (..))

allToolDefs :: [ToolDef]
allToolDefs = notebookTools ++ vizTools ++ queryTools ++ worldTools

chatTools :: [ToolDef]
chatTools = withLastCached allToolDefs

withLastCached :: [ToolDef] -> [ToolDef]
withLastCached xs = case reverse xs of
    [] -> []
    (t : rest) -> reverse (t{tdCacheControl = Just EphemeralHour} : rest)

chatToolSpecs :: [ToolSpec]
chatToolSpecs =
    [ToolSpec (tdName td) (tdDescription td) (tdInputSchema td) | td <- allToolDefs]

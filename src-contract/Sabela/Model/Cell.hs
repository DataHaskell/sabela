{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | Core notebook and cell domain types, shared across wire, core, and runtime.
module Sabela.Model.Cell (
    CellId,
    Generation (..),
    KernelEpoch (..),
    OutputItem (..),
    MimeType (..),
    mimeIndicator,
    textToMime,
    Notebook (..),
    Cell (..),
    CellSpine (..),
    notebookToSpine,
    CellType (..),
    CellContent (..),
    CodeCell (..),
    cellContent,
    fromCellContent,
    proseCell,
    codeCell,
    RunMode (..),
    runModeTag,
    parseRunMode,
    CellError (..),
    bareCellError,
    lookupCell,
    cellLangOf,
    overCells,
    overCell,
    overCodeCells,
) where

import Data.Aeson (
    FromJSON (..),
    ToJSON (..),
    object,
    withObject,
    (.:),
    (.=),
 )
import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Sabela.Ids (Generation (..), KernelEpoch (..))
import Sabela.SessionTypes (CellLang (..))
import ScriptHs.Markdown (MimeType (..))

type CellId = Int

data OutputItem = OutputItem
    { oiMime :: MimeType
    , oiOutput :: Text
    }
    deriving (Eq, Generic, Show)

mimeIndicator :: MimeType -> Text
mimeIndicator m = case m of
    MimeHtml -> "text/html"
    MimeMarkdown -> "text/markdown"
    MimeSvg -> "image/svg+xml"
    MimeLatex -> "text/latex"
    MimeJson -> "application/json"
    MimeImage t -> t <> ";base64"
    MimePlain -> "text/plain"

textToMime :: Text -> MimeType
textToMime m
    | Just t <- T.stripSuffix ";base64" m = MimeImage t
    | otherwise = case m of
        "text/html" -> MimeHtml
        "text/markdown" -> MimeMarkdown
        "image/svg+xml" -> MimeSvg
        "text/latex" -> MimeLatex
        "application/json" -> MimeJson
        _ -> MimePlain

instance ToJSON OutputItem where
    toJSON oi =
        object
            [ "oiMime" .= mimeIndicator (oiMime oi)
            , "oiOutput" .= oiOutput oi
            ]

instance FromJSON OutputItem where
    parseJSON = withObject "OutputItem" $ \o -> do
        mime <- o .: "oiMime"
        output <- o .: "oiOutput"
        pure (OutputItem (textToMime mime) output)

data Notebook = Notebook
    { nbTitle :: Text
    , nbCells :: [Cell]
    }
    deriving (Eq, Generic, Show)

instance ToJSON Notebook
instance FromJSON Notebook

data Cell = Cell
    { cellId :: Int
    , cellType :: CellType
    , cellLang :: CellLang
    , cellSource :: Text
    , cellOutputs :: [OutputItem]
    , cellError :: Maybe Text
    , cellDirty :: Bool
    }
    deriving (Eq, Generic, Show)

data CellType = CodeCell | ProseCell
    deriving (Eq, Generic, Show)

instance ToJSON Cell
instance FromJSON Cell
instance ToJSON CellType
instance FromJSON CellType

data CodeCell = CodeCellData
    { ccLang :: !CellLang
    , ccSource :: !Text
    , ccOutputs :: ![OutputItem]
    , ccError :: !(Maybe Text)
    , ccDirty :: !Bool
    }
    deriving (Eq, Generic, Show)

-- | Sum-type view of a cell so prose cells cannot hold execution state.
data CellContent
    = ProseContent !Text
    | CodeContent !CodeCell
    deriving (Eq, Generic, Show)

cellContent :: Cell -> CellContent
cellContent c = case cellType c of
    ProseCell -> ProseContent (cellSource c)
    CodeCell ->
        CodeContent
            CodeCellData
                { ccLang = cellLang c
                , ccSource = cellSource c
                , ccOutputs = cellOutputs c
                , ccError = cellError c
                , ccDirty = cellDirty c
                }

fromCellContent :: CellId -> CellContent -> Cell
fromCellContent cid (ProseContent src) = proseCell cid src
fromCellContent cid (CodeContent cc) =
    Cell
        { cellId = cid
        , cellType = CodeCell
        , cellLang = ccLang cc
        , cellSource = ccSource cc
        , cellOutputs = ccOutputs cc
        , cellError = ccError cc
        , cellDirty = ccDirty cc
        }

proseCell :: CellId -> Text -> Cell
proseCell cid src =
    Cell
        { cellId = cid
        , cellType = ProseCell
        , cellLang = Haskell
        , cellSource = src
        , cellOutputs = []
        , cellError = Nothing
        , cellDirty = False
        }

codeCell :: CellId -> CellLang -> Text -> Cell
codeCell cid lang src =
    Cell
        { cellId = cid
        , cellType = CodeCell
        , cellLang = lang
        , cellSource = src
        , cellOutputs = []
        , cellError = Nothing
        , cellDirty = False
        }

data CellSpine = CellSpine
    { csId :: !CellId
    , csType :: !CellType
    , csLang :: !CellLang
    , csSource :: !Text
    , csDirty :: !Bool
    , csHasOutputs :: !Bool
    }
    deriving (Eq, Generic, Show)

instance ToJSON CellSpine
instance FromJSON CellSpine

-- | Lightweight structural projection omitting untouched output blobs.
notebookToSpine :: Notebook -> (Text, [CellSpine])
notebookToSpine nb = (nbTitle nb, map toSpine (nbCells nb))
  where
    toSpine c =
        CellSpine
            { csId = cellId c
            , csType = cellType c
            , csLang = cellLang c
            , csSource = cellSource c
            , csDirty = cellDirty c
            , csHasOutputs = not (null (cellOutputs c)) || isJust (cellError c)
            }

data RunMode = RunReactive | RunDeferred
    deriving (Eq, Generic, Show)

runModeTag :: RunMode -> Text
runModeTag RunReactive = "reactive"
runModeTag RunDeferred = "deferred"

parseRunMode :: Text -> Maybe RunMode
parseRunMode "reactive" = Just RunReactive
parseRunMode "deferred" = Just RunDeferred
parseRunMode _ = Nothing

data CellError = CellError
    { ceLine :: Maybe Int
    , ceCol :: Maybe Int
    , ceMessage :: Text
    , ceCode :: Maybe Int
    }
    deriving (Eq, Generic, Show)

instance ToJSON CellError
instance FromJSON CellError

bareCellError :: Maybe Int -> Maybe Int -> Text -> CellError
bareCellError l c m = CellError l c m Nothing

lookupCell :: Int -> Notebook -> Maybe Cell
lookupCell cid nb = find (\c -> cellId c == cid) (nbCells nb)

cellLangOf :: Int -> Notebook -> CellLang
cellLangOf cid nb = maybe Haskell cellLang (lookupCell cid nb)

-- | Map a transformation over every cell in the notebook.
overCells :: (Cell -> Cell) -> Notebook -> Notebook
overCells f nb = nb{nbCells = map f (nbCells nb)}

-- | Map a transformation over the cell matching @cid@, leaving all others unchanged.
overCell :: CellId -> (Cell -> Cell) -> Notebook -> Notebook
overCell cid f = overCells (\c -> if cellId c == cid then f c else c)

-- | Map a transformation over code cells only, leaving prose cells untouched.
overCodeCells :: (Cell -> Cell) -> Notebook -> Notebook
overCodeCells f = overCells (\c -> if cellType c == CodeCell then f c else c)

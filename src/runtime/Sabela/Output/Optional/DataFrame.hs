{-# LANGUAGE OverloadedStrings #-}

{- | Display instances for @dataframe@ and @dataframe-core@ frames, injected
beside the prelude when a notebook declares either package.
-}
module Sabela.Output.Optional.DataFrame (
    dataFrameCoreDefs,
    dataFrameDefs,
    typedDataFrameDefs,
) where

import Data.Text (Text)
import qualified Data.Text as T

{- | The table view for a @dataframe-core@ frame without the umbrella
@dataframe@ package: reads column names, types, rows and dimensions directly
from @DataFrame.Internal.*@.
-}
dataFrameCoreDefs :: Text
dataFrameCoreDefs =
    T.unlines
        [ ":{"
        , "import qualified DataFrame.Internal.Column as SabelaDFCol"
        , "import qualified DataFrame.Internal.DataFrame as SabelaDFCore"
        , "import qualified Data.Text as SabelaDFText"
        , ":}"
        , ":{"
        , "_sabelaDFCoreTypes :: SabelaDFCore.DataFrame -> [SabelaBase.String]"
        , "_sabelaDFCoreTypes df ="
        , "    SabelaBase.map"
        , "        (\\n -> SabelaBase.maybe \"\" SabelaDFCol.columnTypeString (SabelaDFCore.getColumn n df))"
        , "        (SabelaDFCore.columnNames df)"
        , ":}"
        , ":{"
        , "instance {-# OVERLAPPING #-} Display SabelaDFCore.DataFrame where"
        , "    display df ="
        , "        let rows = case SabelaDFCore.dataframeDimensions df of (r, _) -> r"
        , "            shown ="
        , "                [ SabelaBase.map SabelaDFText.unpack (SabelaDFCore.getRowAsText df i)"
        , "                | i <- [0 .. SabelaBase.min _sabelaRowCap rows SabelaBase.- 1]"
        , "                ]"
        , "         in _sabelaFrameSlot df SabelaBase.>>= \\slot -> display"
        , "                ( _sabelaTableWith \"_sabelaDataFrameQuery\" slot"
        , "                    (SabelaBase.map SabelaDFText.unpack (SabelaDFCore.columnNames df))"
        , "                    (_sabelaDFCoreTypes df)"
        , "                    shown"
        , "                    rows"
        , "                )"
        , "_sabelaDataFrameQuery :: (Display b) => SabelaBase.String -> (SabelaDFCore.DataFrame -> b) -> SabelaBase.IO ()"
        , "_sabelaDataFrameQuery = _sabelaFrameQuery"
        , ":}"
        ]

{- | The table view for a real dataframe: the frame's own column names and
column types, its rows as text, and the row count that survives capping,
handed to the same grid every other table uses.
-}
dataFrameDefs :: Text
dataFrameDefs =
    T.unlines
        [ ":{"
        , "import qualified DataFrame as SabelaDF"
        , "import qualified Data.Text as SabelaDFText"
        , ":}"
        , ":{"
        , "_sabelaDFTypes :: SabelaDF.DataFrame -> [SabelaBase.String]"
        , "_sabelaDFTypes df ="
        , "    SabelaBase.map"
        , "        (\\n -> SabelaBase.maybe \"\" SabelaBase.id (SabelaBase.lookup n described))"
        , "        (SabelaDF.columnNames df)"
        , "  where"
        , "    described ="
        , "        [ (SabelaDFText.pack (cell \"Column Name\" row), cell \"Type\" row)"
        , "        | row <- SabelaDF.toRowList (SabelaDF.describeColumns df)"
        , "        ]"
        , "    cell k row ="
        , "        SabelaBase.maybe \"\" SabelaBase.show (SabelaBase.lookup (SabelaDFText.pack k) row)"
        , ":}"
        , ":{"
        , "instance {-# OVERLAPPING #-} Display SabelaDF.DataFrame where"
        , "    display df ="
        , "        _sabelaFrameSlot df SabelaBase.>>= \\slot -> display"
        , "            ( _sabelaTableWith \"_sabelaDataFrameQuery\" slot"
        , "                (SabelaBase.map SabelaDFText.unpack (SabelaDF.columnNames df))"
        , "                (_sabelaDFTypes df)"
        , "                ( SabelaBase.map"
        , "                    (SabelaBase.map (\\cell -> case cell of (_, v) -> SabelaBase.show v))"
        , "                    (SabelaDF.toRowList (SabelaDF.take _sabelaRowCap df))"
        , "                )"
        , "                (case SabelaDF.dimensions df of (rows, _) -> rows)"
        , "            )"
        , "_sabelaDataFrameQuery :: (Display b) => SabelaBase.String -> (SabelaDF.DataFrame -> b) -> SabelaBase.IO ()"
        , "_sabelaDataFrameQuery = _sabelaFrameQuery"
        , ":}"
        ]

{- | The same table for a schema-typed frame, which is the untyped frame at
runtime. It renders through the instance above, so this block is offered after
it, and a dataframe too old to have @DataFrame.Typed@ loses only this one.
-}
typedDataFrameDefs :: Text
typedDataFrameDefs =
    T.unlines
        [ ":{"
        , "import qualified DataFrame.Typed as SabelaDFTyped"
        , ":}"
        , ":{"
        , "instance {-# OVERLAPPING #-} Display (SabelaDFTyped.TypedDataFrame cols) where"
        , "    display tdf = display (SabelaDFTyped.thaw tdf)"
        , ":}"
        ]

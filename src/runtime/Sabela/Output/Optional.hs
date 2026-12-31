{-# LANGUAGE OverloadedStrings #-}

{- | Display for types the prelude cannot name. An instance for a package's
type only compiles in a session that has the package, so these are injected
beside the prelude rather than inside it: offered to the sessions that can
take them, and never able to fail the prelude for the sessions that cannot.
-}
module Sabela.Output.Optional (
    OptionalDisplay (..),
    optionalDisplays,
    lazyCacheDisplays,
    lazyVizProfileDisplays,
    wantedBy,
    wantedByDeps,
    declaresPackage,
) where

import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Sabela.Deps (collectMetadata)
import Sabela.Model (Notebook (..))
import Sabela.Output.Optional.DataFrame (
    dataFrameCoreDefs,
    dataFrameDefs,
    typedDataFrameDefs,
 )
import Sabela.Output.Optional.DataFrameEdit (dataFrameEditDefs)
import Sabela.Output.Optional.Polyglot (
    arrowPythonDefs,
    arrowRDefs,
    inlinePythonPolyglotDefs,
    inlineRDefs,
    pyRBridgeDefs,
 )
import Sabela.Output.Optional.Viz (
    vizChartDefs,
    vizChartDefsLegacy,
    vizProfileDefs,
 )
import ScriptHs.Parser (CabalMeta (..))

data OptionalDisplay = OptionalDisplay
    { odName :: Text
    -- ^ The package this display is for, as the debug log names it.
    , odDeclared :: Bool
    {- ^ Whether the notebook must declare that package to be offered it. The
    support library is added to every session by the harness, so it need
    not be declared; anything else must be.
    -}
    , odDefs :: Text
    -- ^ The block, injected after the prelude it extends.
    , odFallback :: Maybe Text
    -- ^ Optional legacy fallback block offered only if 'odDefs' fails.
    }

optionalDisplays :: [OptionalDisplay]
optionalDisplays =
    [ OptionalDisplay "sabela-notebook" False notebookDefs Nothing
    , OptionalDisplay "dataframe-core" True dataFrameCoreDefs Nothing
    , OptionalDisplay
        "dataframe"
        True
        (dataFrameDefs <> "\n" <> dataFrameEditDefs)
        (Just dataFrameDefs)
    , OptionalDisplay "dataframe" True typedDataFrameDefs Nothing
    , OptionalDisplay "dataframe" True vizChartDefs (Just vizChartDefsLegacy)
    , OptionalDisplay "dataframe-sql" True dataframeSqlDefs Nothing
    , OptionalDisplay "inline-python" True (inlinePythonDefs <> "\n" <> inlinePythonPolyglotDefs) (Just inlinePythonDefs)
    , OptionalDisplay "inline-r" True inlineRDefs Nothing
    , OptionalDisplay "dataframe-arrow-bridge" True arrowPythonDefs Nothing
    , OptionalDisplay "dataframe-arrow-bridge" True arrowRDefs Nothing
    , OptionalDisplay "inline-r" True pyRBridgeDefs Nothing
    ]

-- | Heavy cell-cache codecs loaded lazily only when a notebook has persist cells.
lazyCacheDisplays :: [OptionalDisplay]
lazyCacheDisplays =
    [ OptionalDisplay "dataframe" True dataFrameCacheDefs Nothing
    , OptionalDisplay "dataframe" True typedDataFrameCacheDefs Nothing
    , OptionalDisplay "dataframe" True exprCacheDefs Nothing
    ]

-- | Chart-builder frame profiler helpers loaded lazily on first profile request.
lazyVizProfileDisplays :: [OptionalDisplay]
lazyVizProfileDisplays =
    [ OptionalDisplay "dataframe" True vizProfileDefs Nothing
    ]

-- | Whether a notebook is offered one of these displays.
wantedBy :: Notebook -> OptionalDisplay -> Bool
wantedBy = wantedByDeps S.empty

-- | Whether a notebook or its ambient global dependencies want this display.
wantedByDeps :: S.Set Text -> Notebook -> OptionalDisplay -> Bool
wantedByDeps globalDeps nb od =
    not (odDeclared od)
        || declaresPackage nb (odName od)
        || any (matchesPkg (odName od)) (S.toList globalDeps)

{- | Whether a notebook's cells ask for a package. A dependency is written
with its bounds attached (including @^>=@), so only the package name is compared.
-}
declaresPackage :: Notebook -> Text -> Bool
declaresPackage nb pkg =
    any (matchesPkg pkg) (metaDeps (collectMetadata nb))

matchesPkg :: Text -> Text -> Bool
matchesPkg pkg raw =
    let name = T.takeWhile (\c -> c `notElem` (" ><=^,()" :: String)) (T.strip raw)
     in name == pkg

{- | What a session using @dataframe-sql@ needs before a cell can run SQL
quasiquotes: @QuasiQuotes@, the qualified @DuckDB@ backend plus unqualified
@sql@/@sqlFrag@, and a shared in-memory DuckDB connection registered as the
session default so @ATTACH@ and @CREATE TEMP TABLE@ persist across cells.
-}
dataframeSqlDefs :: Text
dataframeSqlDefs =
    T.unlines
        [ ":set -XQuasiQuotes"
        , ":{"
        , "import qualified DataFrame.Sql.DuckDB as DuckDB"
        , "import DataFrame.Sql.DuckDB (sql, sqlFrag)"
        , ":}"
        , "_sabelaDuckDB <- DuckDB.open \":memory:\""
        , "DuckDB.setDefaultConnection _sabelaDuckDB"
        ]

{- | What a session embedding Python through @inline-python@ needs before a
cell can use it, so no notebook has to spell it out: the quasiquote extension,
a started interpreter, the interpreter's library made visible to the C modules
Python loads (GHCi opens it privately, and @math@ or numpy then fail on its
symbols), and @print@ written through at once so it lands in the cell that
made it. @unix@ is added to the session for the same notebooks; see
'Sabela.Session.Project.impliedDeps'.
-}
inlinePythonDefs :: Text
inlinePythonDefs =
    T.unlines
        [ ":set -XQuasiQuotes"
        , ":{"
        , "import qualified Python.Inline as SabelaPy"
        , "import qualified Python.Inline.QQ as SabelaPyQQ"
        , "import qualified System.Posix.DynamicLinker as SabelaDL"
        , ":}"
        , "SabelaPy.initializePython"
        , ":{"
        , "SabelaPy.runPy (SabelaPy.fromPy' SabelaBase.=<< [SabelaPyQQ.pye| __import__(\"sysconfig\").get_config_var(\"INSTSONAME\") |])"
        , "    SabelaBase.>>= \\so -> SabelaDL.dlopen so [SabelaDL.RTLD_NOW, SabelaDL.RTLD_GLOBAL]"
        , "    SabelaBase.>> SabelaBase.pure ()"
        , ":}"
        , "SabelaPy.runPy [SabelaPyQQ.pymain| import sys; sys.stdout.reconfigure(line_buffering=True, write_through=True) |]"
        ]

{- | The notebook vocabulary's own renderables: a picture (which is what every
chart is), and the two markup wrappers it hands back.
-}
notebookDefs :: Text
notebookDefs =
    T.unlines
        [ ":{"
        , "import qualified Sabela.Notebook.Picture as SabelaPicture"
        , "import qualified Sabela.Notebook.Markup as SabelaMarkup"
        , "import qualified Sabela.Notebook.Widget as SabelaWidget"
        , "import qualified Sabela.Notebook.AnyWidget as SabelaAnyWidget"
        , ":}"
        , ":{"
        , "instance Display SabelaPicture.Picture where"
        , "    display p ="
        , "        display"
        , "            ( svg"
        , "                ( SabelaMarkup.unSvg"
        , "                    (SabelaPicture.renderSvg SabelaPicture.defaultCanvas p)"
        , "                )"
        , "            )"
        , "instance Display SabelaMarkup.Svg where"
        , "    display v = display (svg (SabelaMarkup.unSvg v))"
        , "instance Display SabelaMarkup.Html where"
        , "    display v = display (html (SabelaMarkup.unHtml v))"
        , "buildWidget :: SabelaBase.String -> SabelaWidget.WidgetBuilder a -> Widget a"
        , "buildWidget name prog = htmlWidget name (SabelaWidget.renderWidget prog)"
        , "instance Display (SabelaWidget.WidgetBuilder ()) where"
        , "    display prog = showWidget (buildWidget \"ui\" prog)"
        , "buildAnyWidget :: (SabelaAnyWidget.WidgetCodec a) => SabelaAnyWidget.AnyWidgetBuilder a -> Widget a"
        , "buildAnyWidget b = htmlWidget (SabelaAnyWidget.awbName b) (SabelaAnyWidget.renderAnyWidgetBuilder _sabelaAnyWidgetJs b)"
        , "anyWidget :: (SabelaAnyWidget.WidgetCodec a) => SabelaBase.String -> a -> SabelaMarkup.Js -> Widget a"
        , "anyWidget name initial esm = buildAnyWidget (SabelaAnyWidget.anyWidgetBuilder name initial esm)"
        , "_sabelaMountDataEditor :: SabelaAnyWidget.AnyWidgetBuilder SabelaWidget.GridPatch -> Widget SabelaWidget.GridPatch"
        , "_sabelaMountDataEditor b = let w = buildAnyWidget b in w { widgetHtml = SabelaBase.fmap (\\h -> \"<script>\" SabelaBase.++ _sabelaGridJs SabelaBase.++ \"</script>\" SabelaBase.++ h) (widgetHtml w) }"
        , "_sabelaMountScatter :: SabelaAnyWidget.AnyWidgetBuilder [SabelaBase.Int] -> Widget [SabelaBase.Int]"
        , "_sabelaMountScatter b = let w = buildAnyWidget b in w { widgetHtml = SabelaBase.fmap (\\h -> \"<script>\" SabelaBase.++ _sabelaScatterJs SabelaBase.++ \"</script>\" SabelaBase.++ h) (widgetHtml w) }"
        , "scatterSelect :: SabelaBase.String -> [(SabelaBase.Double, SabelaBase.Double)] -> Widget [SabelaBase.Int]"
        , "scatterSelect name pts = _sabelaMountScatter (SabelaWidget.scatterBuilder name SabelaWidget.defaultScatterConfig pts)"
        , "scatterSelectWith :: SabelaBase.String -> ScatterOpts -> [(SabelaBase.Double, SabelaBase.Double)] -> Widget [SabelaBase.Int]"
        , "scatterSelectWith name opts pts = _sabelaMountScatter (SabelaWidget.scatterBuilder name (SabelaWidget.ScatterConfig (soWidth opts) (soHeight opts) (soColor opts) (soAlpha opts) (soRadius opts) (soSelColor opts) (soTitle opts) (soXLabel opts) (soYLabel opts) (soXBounds opts) (soYBounds opts) (soColorBy opts) (soEqualAspect opts)) pts)"
        , "editTable :: SabelaBase.String -> [SabelaBase.String] -> [[SabelaBase.String]] -> Widget [[SabelaBase.String]]"
        , "editTable name hs rows = SabelaBase.fmap (\\p -> let ops = SabelaWidget.gpOps p in if SabelaBase.null ops then rows else SabelaWidget.applyGridOps (SabelaBase.length hs) rows ops) (_sabelaMountDataEditor (SabelaWidget.dataEditorBuilder name hs [] (SabelaBase.take _sabelaRowCap rows) (SabelaBase.length rows)))"
        , ":}"
        ]

{- | How the persistent cell cache stores a data frame: as Parquet, checked once
by reading it back (shape, names and column types) before the entry is kept.
Its own block, so a failure here never takes the frame's display with it.
-}
dataFrameCacheDefs :: Text
dataFrameCacheDefs =
    T.unlines
        [ ":{"
        , "import qualified Sabela.Notebook.Cache"
        , ":}"
        , ":{"
        , "instance Sabela.Notebook.Cache.CellCodec SabelaDF.DataFrame where"
        , "    codecName _ = \"parquet\""
        , "    encodeTo = SabelaDF.writeParquet"
        , "    decodeFrom = SabelaDF.readParquet"
        , "    fromRaw = Data.Dynamic.fromDynamic"
        , "    roundTrips path df = do"
        , "        back <- SabelaDF.readParquet path"
        , "        SabelaBase.pure"
        , "            ( SabelaDF.dimensions back SabelaBase.== SabelaDF.dimensions df"
        , "                SabelaBase.&& SabelaDF.columnNames back SabelaBase.== SabelaDF.columnNames df"
        , "                SabelaBase.&& _sabelaDFTypes back SabelaBase.== _sabelaDFTypes df"
        , "            )"
        , ":}"
        , "Sabela.Notebook.Cache.registerRawDecoder \"parquet\" (\\p -> SabelaBase.fmap Data.Dynamic.toDyn (SabelaDF.readParquet p))"
        ]

{- | A typed frame is stored as its untyped Parquet (the typed Parquet IO is an
optional part of dataframe) and re-checked against its schema on the way back.
-}
typedDataFrameCacheDefs :: Text
typedDataFrameCacheDefs =
    T.unlines
        [ ":{"
        , "import qualified Sabela.Notebook.Cache"
        , ":}"
        , ":{"
        , "instance (SabelaDFTyped.KnownSchema cols, Data.Typeable.Typeable cols) =>"
        , "         Sabela.Notebook.Cache.CellCodec (SabelaDFTyped.TypedDataFrame cols) where"
        , "    codecName _ = \"parquet\""
        , "    encodeTo path = SabelaDF.writeParquet path SabelaBase.. SabelaDFTyped.thaw"
        , "    decodeFrom path = do"
        , "        df <- SabelaDF.readParquet path"
        , "        SabelaBase.maybe (SabelaBase.fail \"stored frame no longer fits its schema\") SabelaBase.pure (SabelaDFTyped.freeze df)"
        , "    fromRaw d = Data.Dynamic.fromDynamic d SabelaBase.>>= SabelaDFTyped.freeze"
        , ":}"
        ]

{- | How the persistent cell cache stores an expression: through dataframe's
own expression serializer, read back at the stored type. Every fitted model in
dataframe-learn predicts through an 'Expr', so a cell that binds a model's
expression is cacheable. An expression the serializer cannot write (one that
lifts an arbitrary Haskell function) fails here, and the cell is left uncached
rather than stored wrong.
-}
exprCacheDefs :: Text
exprCacheDefs =
    T.unlines $
        [ ":{"
        , "import qualified Sabela.Notebook.Cache"
        , "import qualified DataFrame.Expr.Serialize"
        , "import qualified Data.Either as SabelaEither"
        , "import qualified Data.Text as SabelaText"
        , ":}"
        ]
            <> concatMap
                exprCodecFor
                ["SabelaBase.Double", "SabelaBase.Int", "SabelaBase.Bool", "SabelaText.Text"]

{- | One instance per element type: the general @Columnable a@ instance needs
UndecidableInstances, which would have to be switched on for the user's whole
session. These four cover every prediction a dataframe-learn model makes.
-}
exprCodecFor :: Text -> [Text]
exprCodecFor ty =
    [ ":{"
    , "instance Sabela.Notebook.Cache.CellCodec (SabelaDF.Expr " <> ty <> ") where"
    , "    codecName _ = \"expr\""
    , "    encodeTo path e = do"
    , "        r <- DataFrame.Expr.Serialize.saveExprToFile path e"
    , "        SabelaEither.either SabelaBase.fail SabelaBase.pure r"
    , "    decodeFrom path = do"
    , "        r <- DataFrame.Expr.Serialize.loadExprAtFromFile path"
    , "        SabelaEither.either SabelaBase.fail SabelaBase.pure r"
    , "    fromRaw _ = SabelaBase.Nothing"
    , "    roundTrips path e = do"
    , "        back <- DataFrame.Expr.Serialize.loadExprAtFromFile path"
    , "        SabelaBase.pure"
    , "            ( case SabelaBase.fmap (\\e' -> [e', e]) back of"
    , "                SabelaEither.Right [x, y] -> SabelaBase.show x SabelaBase.== SabelaBase.show y"
    , "                _ -> SabelaBase.False"
    , "            )"
    , ":}"
    ]

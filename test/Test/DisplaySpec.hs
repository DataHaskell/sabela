{-# LANGUAGE OverloadedStrings #-}

{- | What a cell's trailing expression does now that GHCi prints it through
the injected 'Display' class: a value that opted in renders itself, and every
value that did not prints exactly as it printed before.
-}
module Test.DisplaySpec (spec) where

import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import System.Process (readProcessWithExitCode)
import Test.Hspec

import Sabela.Diagnose (Guidance (..), diagnoseWith)
import Sabela.Errors (parseErrors)
import Sabela.Errors.Json (parseJsonInteractive)
import Sabela.Model (
    Cell (..),
    CellError (..),
    CellType (..),
    Notebook (..),
 )
import Sabela.Output (displayPrelude)
import Sabela.Output.Display (
    displayPragmas,
    interactivePrintName,
    interactivePrintSetting,
 )
import Sabela.Output.Optional (
    OptionalDisplay (..),
    declaresPackage,
    optionalDisplays,
    wantedBy,
    wantedByDeps,
 )
import Sabela.Parse.QuasiSpan (extractQuasiSpans, extractSpliceExprs, qsBody, qsQuoter)
import Sabela.SessionTypes (CellLang (..))
import Test.Live (liveSpecs, requireExecutable)

spec :: Spec
spec = describe "type-directed display" $ do
    assemblySpec
    printerNameSpec
    dataFrameOfferSpec
    liveSpecs renderingSpec

{- | A display for a package's type can only compile where the package is, so
each is offered by what the notebook declared — except the support library,
which the harness puts in every session itself.
-}
dataFrameOfferSpec :: Spec
dataFrameOfferSpec = describe "the displays offered beside the prelude" $ do
    it "sees a declared package through whatever bounds it carries" $
        map ((`declaresPackage` "dataframe") . declaring) pinnedSpellings
            `shouldBe` map (const True) pinnedSpellings
    it "does not take one package's name for another's" $
        declaresPackage (declaring "build-depends: dataframe-viz, text") "dataframe"
            `shouldBe` False
    it "offers the dataframe table view only to a notebook that asked" $ do
        map odName (offered (declaring "build-depends: dataframe"))
            `shouldContain` ["dataframe"]
        map odName (offered (Notebook "n" [])) `shouldNotContain` ["dataframe"]
    it "offers the dataframe-core table view only to a notebook that asked" $ do
        let coreNb = declaring "build-depends: dataframe-core >=2.8.2.1 && <2.9"
        map odName (offered coreNb) `shouldContain` ["dataframe-core"]
        map odName (offered coreNb) `shouldNotContain` ["dataframe"]
        map odName (offered (declaring "build-depends: dataframe"))
            `shouldNotContain` ["dataframe-core"]
        map odName (offered (Notebook "n" [])) `shouldNotContain` ["dataframe-core"]
    it "starts embedded Python only for a notebook that asked for inline-python" $ do
        map odName (offered (declaring "build-depends: inline-python, containers"))
            `shouldContain` ["inline-python"]
        map odName (offered (declaring "build-depends: dataframe"))
            `shouldNotContain` ["inline-python"]
    it "offers the notebook vocabulary to every session" $
        map odName (offered (Notebook "n" [])) `shouldContain` ["sabela-notebook"]
    it "offers dataframe displays when dataframe is in ambient globalDeps" $
        map odName (filter (wantedByDeps (S.singleton "dataframe") (Notebook "n" [])) optionalDisplays)
            `shouldContain` ["dataframe"]
    it "offers dataframe-core display when dataframe-core is in ambient globalDeps" $
        map odName (filter (wantedByDeps (S.singleton "dataframe-core") (Notebook "n" [])) optionalDisplays)
            `shouldContain` ["dataframe-core"]
    it "marks DataFrame and TypedDataFrame Display instances OVERLAPPING" $ do
        let dfBlocks = [odDefs od | od <- optionalDisplays, odName od == "dataframe"]
            coreBlocks = [odDefs od | od <- optionalDisplays, odName od == "dataframe-core"]
        any (T.isInfixOf "instance {-# OVERLAPPING #-} Display SabelaDF.DataFrame") dfBlocks
            `shouldBe` True
        any (T.isInfixOf "instance {-# OVERLAPPING #-} Display (SabelaDFTyped.TypedDataFrame cols)") dfBlocks
            `shouldBe` True
        any (T.isInfixOf "instance {-# OVERLAPPING #-} Display SabelaDFCore.DataFrame") coreBlocks
            `shouldBe` True
        any (T.isInfixOf "import qualified DataFrame as") coreBlocks
            `shouldBe` False
    it "offers dataEditor alongside the dataframe table view" $ do
        let dfBlocks = [odDefs od | od <- optionalDisplays, odName od == "dataframe"]
        any (T.isInfixOf "dataEditor :: SabelaBase.String -> SabelaDF.DataFrame") dfBlocks
            `shouldBe` True
    it "offers dataframe-sql with QuasiQuotes and a session DuckDB connection only when declared" $ do
        let sqlNb = declaring "build-depends: dataframe, dataframe-sql"
        map odName (offered sqlNb) `shouldContain` ["dataframe-sql"]
        map odName (offered (declaring "build-depends: dataframe"))
            `shouldNotContain` ["dataframe-sql"]
        let sqlBlocks = [odDefs od | od <- optionalDisplays, odName od == "dataframe-sql"]
        any (T.isInfixOf ":set -XQuasiQuotes") sqlBlocks `shouldBe` True
        any (T.isInfixOf "import qualified DataFrame.Sql.DuckDB as DuckDB") sqlBlocks `shouldBe` True
        any (T.isInfixOf "DuckDB.setDefaultConnection _sabelaDuckDB") sqlBlocks `shouldBe` True
    it "extracts reactive #{...} splices from [sql| ... |] quasiquotes" $ do
        let cellSrc =
                T.unlines
                    [ "res <- DuckDB.query [sql|"
                    , "    SELECT * FROM #{df}"
                    , "    WHERE x > #{minWidth}"
                    , "|]"
                    ]
            spans = extractQuasiSpans cellSrc
        map qsQuoter spans `shouldBe` ["sql"]
        concatMap (extractSpliceExprs . qsBody) spans `shouldBe` ["df", "minWidth"]
  where
    offered nb = filter (wantedBy nb) optionalDisplays

pinnedSpellings :: [Text]
pinnedSpellings =
    [ "build-depends: dataframe"
    , "build-depends: dataframe, text"
    , "build-depends: dataframe == 3.3.0.0, text"
    , "build-depends: text, dataframe >= 3 && < 4"
    , "build-depends: dataframe^>=3.10, text"
    ]

declaring :: Text -> Notebook
declaring meta =
    Notebook
        "n"
        [Cell 1 CodeCell Haskell ("-- cabal: " <> meta <> "\nx = 1") [] Nothing False]

{- | The printer is ours, but the diagnostics about it are the user's. GHCi
names whatever printed a value it could not show, and a reader — the advice
rules included — has to find the name it has always found there.
-}
printerNameSpec :: Spec
printerNameSpec = describe "a value the session cannot show" $ do
    it "is reported against the printer a stock session names" $ do
        let msgs = map ceMessage (parseErrors unshowable)
        msgs `shouldSatisfy` any (T.isInfixOf "a use of \8216print\8217")
        msgs `shouldSatisfy` (not . any (T.isInfixOf interactivePrintName))
    it "still earns the advice that names the wrapper to reach for" $ do
        let advice =
                concatMap
                    (diagnoseWith Nothing "pic" . ceMessage)
                    (parseErrors unshowable)
        map gCategory advice `shouldBe` ["unshowable-result"]
    it "keeps the full diagnostic when GHC emits ASCII backtick quotes in JSON" $ do
        let (errs, _, _) = parseJsonInteractive unshowableJson
            msgs = map ceMessage errs
        msgs `shouldSatisfy` any (T.isInfixOf "No instance for `Typeable l0'")
        msgs `shouldSatisfy` any (T.isInfixOf "a use of `print'")
        msgs `shouldSatisfy` (not . any (T.isInfixOf interactivePrintName))

unshowableJson :: Text
unshowableJson =
    "{\"version\":\"1.0\",\"ghcVersion\":\"ghc-9.10.3\","
        <> "\"span\":{\"file\":\"<interactive>\",\"start\":{\"line\":3,\"column\":1},\"end\":{\"line\":3,\"column\":21}},"
        <> "\"severity\":\"Error\",\"code\":39999,"
        <> "\"message\":["
        <> "\"No instance for `Typeable l0'\\n  arising from a use of `"
        <> interactivePrintName
        <> "'\","
        <> "\"In a stmt of an interactive GHCi command: "
        <> interactivePrintName
        <> " it\"],"
        <> "\"hints\":[]}"

unshowable :: Text
unshowable =
    T.unlines
        [ "<interactive>:9:1: error: [GHC-39999]"
        , "    \8226 No instance for \8216Show Picture\8217"
        , "        arising from a use of \8216" <> interactivePrintName <> "\8217"
        , "    \8226 In a stmt of an interactive GHCi command: "
            <> interactivePrintName
            <> " it"
        ]

{- | The two orderings the injection depends on: the extensions are set before
the block that needs them, and printing is handed over only once the printer
exists.
-}
assemblySpec :: Spec
assemblySpec = describe "the injected block" $ do
    it "sets its extensions before the block that needs them" $ do
        displayPragmas `shouldNotBe` []
        [p | p <- displayPragmas, indexOf p > indexOf ":{"] `shouldBe` []
    it "hands GHCi the printer only after the block that defines it" $
        indexOf interactivePrintSetting `shouldSatisfy` (> indexOf ":}")
  where
    indexOf needle =
        length (takeWhile (not . T.isPrefixOf needle) (T.lines displayPrelude))

renderingSpec :: Spec
renderingSpec =
    describe "a trailing expression in a real GHCi" $
        it "renders what opted in, and nothing else" $ do
            requireExecutable "ghci"
            out <- probe
            report out (checks out)

checks :: Text -> [(String, Bool)]
checks out =
    [ ("an opted-in record rendered as a grid of its fields", hasAll grid)
    , ("a value carrying its own MIME type rendered as that type", hasAll markdown)
    , ("a list of scalars printed as it always did", hasAll ["[1,2,3]"])
    , ("a string printed as it always did", hasAll ["\"a string\""])
    , ("a record that did not opt in printed as it always did", hasAll untouched)
    , ("editTable renders editable grid and applies JSON op-log", hasAll edited)
    , ("composable Input layout and form combinators evaluate cleanly", hasAll formOut)
    , ("nothing errored", not (hasAll ["error:"]))
    ]
  where
    hasAll = all (`T.isInfixOf` out)
    formOut = ["sw-form", "sw-panel", "sw-hstack", "sw-grid", "sw-collapse", "sw-tabs", "sw-heading", "sw-caption", "sw-divider", "(25,\"sgd\")"]
    edited =
        [ "data-edit-widget=\"ed\""
        , "[[\"1\",\"a\"],[\"2\",\"f x =\\n  x + 1\"],[\"3\",\"c\"]]"
        ]
    grid =
        [ "<!-- MIME:text/html -->"
        , "class=\"sabela-grid\""
        , "\"cols\":[\"city\",\"temp\"]"
        , "sabelaGridMountAll()"
        ]
    markdown = ["<!-- MIME:text/markdown -->", "# heading"]
    untouched = ["[Untabulated 1]"]

report :: Text -> [(String, Bool)] -> Expectation
report out results = case [label | (label, ok) <- results, not ok] of
    [] -> pure ()
    failed ->
        expectationFailure
            (unlines failed <> "\nghci said:\n" <> T.unpack out)

{- | One session that injects the real prelude and then evaluates one
expression per claim, so the answers are the compiler's and not a model of it.
-}
probe :: IO Text
probe = do
    (_, out, err) <-
        readProcessWithExitCode "ghci" ["-v0", "-ignore-dot-ghci"] (T.unpack script)
    pure (T.pack out <> T.pack err)

script :: Text
script =
    T.unlines
        [ displayPrelude
        , ":{"
        , "import GHC.Generics (Generic)"
        , ":}"
        , ":{"
        , "data Reading = Reading"
        , "    { city :: SabelaBase.String"
        , "    , temp :: SabelaBase.Double"
        , "    }"
        , "    deriving (SabelaBase.Show, Generic, Tabular)"
        , "data Untabulated = Untabulated SabelaBase.Int deriving (SabelaBase.Show)"
        , ":}"
        , "[Reading \"Bulawayo\" 27.5]"
        , "md \"# heading\""
        , "[1, 2, 3 :: SabelaBase.Int]"
        , "\"a string\""
        , "[Untabulated 1]"
        , "showInput (editTable \"ed\" [\"id\",\"code\"] [[\"1\",\"a\"],[\"2\",\"b\"]])"
        , "SabelaIORef.writeIORef _sabelaWidgetRef [(\"ed\",\"{\\\"ops\\\":[{\\\"op\\\":\\\"set\\\",\\\"row\\\":1,\\\"col\\\":1,\\\"val\\\":\\\"f x =\\\\n  x + 1\\\"},{\\\"op\\\":\\\"dup\\\",\\\"row\\\":0},{\\\"op\\\":\\\"del\\\",\\\"row\\\":0},{\\\"op\\\":\\\"add\\\",\\\"values\\\":[\\\"3\\\",\\\"c\\\"]}]}\")]"
        , "currentValue (editTable \"ed\" [\"id\",\"code\"] [[\"1\",\"a\"],[\"2\",\"b\"]])"
        , "let cfg = form \"Apply\" (panel \"Cfg\" (vstack (heading \"Run\" SabelaBase.*> caption \"Tune params\" SabelaBase.*> divider SabelaBase.*> grid 2 (collapsible \"Adv\" (tabs ((,) SabelaBase.<$> tab \"A\" (hstack (labeled \"N\" (slider \"n\" (10 :: SabelaBase.Int) 1 50))) SabelaBase.<*> tab \"B\" (labeled \"Opt\" (dropdown \"opt\" [\"adam\",\"sgd\"] \"adam\"))))))))"
        , "showInput cfg"
        , "SabelaIORef.writeIORef _sabelaWidgetRef [(\"form:Apply\",\"{\\\"n\\\":\\\"25\\\",\\\"opt\\\":\\\"sgd\\\"}\")]"
        , "currentValue cfg"
        ]

{-# LANGUAGE OverloadedStrings #-}

{- | Components: what a module says about itself, the cabal file the
package regenerates, and what extracting cells makes of them.
-}
module Test.ComponentsSpec (spec) where

import qualified Data.Text as T
import Test.Hspec

import Sabela.Components (
    Header (..),
    parseHeader,
    replSupportFor,
    validComponentModule,
 )
import Sabela.Components.Extract (
    Extraction (..),
    extractModule,
    extractModuleIn,
    promptOnlyLines,
 )
import Sabela.Model (Cell (..), CellType (..))
import Sabela.Session.Project (ReplSupport (..))
import qualified Sabela.SessionTypes as ST

cell :: Int -> T.Text -> Cell
cell i src = Cell i CodeCell ST.Haskell src [] Nothing False

spec :: Spec
spec = do
    describe "component modules" $ do
        it "live under Components with capitalised segments" $ do
            validComponentModule "Components.Retention" `shouldBe` True
            validComponentModule "Components.Charts.Revenue" `shouldBe` True
            validComponentModule "Retention" `shouldBe` False
            validComponentModule "Components.lower" `shouldBe` False
            validComponentModule "Components." `shouldBe` False

        it "read their purpose, kind, deps and exports from the header" $ do
            let h =
                    parseHeader
                        ( T.unlines
                            [ "{- | Retention by cohort. -}"
                            , "-- Sabela: kind=chart"
                            , "-- cabal: build-depends: dataframe, text"
                            , "module Components.Retention ("
                            , "    retention,"
                            , "    Cohort (..),"
                            , ") where"
                            ]
                        )
            hdPurpose h `shouldBe` "Retention by cohort."
            hdKind h `shouldBe` "chart"
            hdDeps h `shouldBe` ["dataframe", "text"]
            hdExports h `shouldBe` ["retention", "Cohort"]

        it "join the session's support when the overlay is among the packages" $ do
            replSupportFor ["/w/components"]
                `shouldBe` WithNotebookAnd ["sabela-components"]
            replSupportFor ["/w/other"] `shouldBe` WithNotebookSupport

    describe "extractModule" $ do
        let cells =
                [ cell
                    1
                    ( T.unlines
                        [ "-- cabal: build-depends: text"
                        , "{-# LANGUAGE ScopedTypeVariables #-}"
                        , "import qualified Data.Text as T"
                        , ""
                        , "shout :: String -> String"
                        , "shout = map succ"
                        , ""
                        , "greeting = shout \"hello\""
                        , ""
                        , "putStrLn greeting"
                        ]
                    )
                ]
            ex = extractModule "Components.Shout" "Shouting." cells

        it "hoists pragmas, imports and deps and exports the definitions" $ do
            let src = exSource ex
            T.isPrefixOf "{-# LANGUAGE ScopedTypeVariables #-}" src `shouldBe` True
            T.isInfixOf "{- | Shouting. -}" src `shouldBe` True
            T.isInfixOf "-- cabal: build-depends: text" src `shouldBe` True
            T.isInfixOf "module Components.Shout (" src `shouldBe` True
            T.isInfixOf "import qualified Data.Text as T" src `shouldBe` True
            exExports ex `shouldMatchList` ["shout", "greeting"]
            T.isInfixOf "putStrLn greeting" src `shouldBe` False

        it "leaves the trailing expression in the notebook behind an import" $
            exReplacement ex `shouldBe` "import Components.Shout\n\nputStrLn greeting\n"

        it "keeps an indented continuation with its declaration" $ do
            let ex2 =
                    extractModule
                        "Components.Rows"
                        ""
                        [ cell
                            1
                            "rows = V.fromRows [\"a\"]\n  [[\"1\"], [\"2\"]]\n\nV.chart rows\n  [V.mark V.Bar]\n"
                        ]
            T.isInfixOf "  [[\"1\"], [\"2\"]]" (exSource ex2) `shouldBe` True
            exReplacement ex2
                `shouldBe` "import Components.Rows\n\nV.chart rows\n  [V.mark V.Bar]\n"

        it "warns about prompt-only names and top-level binds" $ do
            let ex3 =
                    extractModule
                        "Components.W"
                        ""
                        [cell 1 "n <- mkWidget (slider \"n\" 1 0 9)\nf x = x + n\nf 2\n"]
            exWarnings ex3 `shouldSatisfy` any (T.isInfixOf "<-")
            exWarnings ex3 `shouldSatisfy` any (T.isInfixOf "mkWidget")

    describe "extracting a chart" $ do
        let deps =
                cell
                    1
                    "-- cabal: build-depends: dataframe, text\n-- cabal: default-extensions: DataKinds, TypeApplications\n"
            chart =
                cell
                    2
                    ( T.unlines
                        [ "import qualified DataFrame.Typed as DT"
                        , "import qualified DataFrame.Display.Web.Chart.Typed as C"
                        , ""
                        , "C.chart arrests"
                        , "  |> C.mark C.Point"
                        , "  |> C.enc C.X (DT.col @\"Murder\")"
                        , "  |> C.enc C.Y (DT.col @\"Assault\")"
                        , "  |> C.title \"Murder vs Assault\""
                        ]
                    )
            ex = extractModuleIn [deps, chart] "Components.MurderPlot" "" [chart]
            src = exSource ex

        it "takes the notebook's packages and extensions, declared in another cell" $ do
            T.isInfixOf "-- cabal: build-depends: dataframe, text" src `shouldBe` True
            T.isPrefixOf "{-# LANGUAGE DataKinds, TypeApplications #-}" src `shouldBe` True

        it "makes the chart a function of its columns, title and table" $ do
            exExports ex `shouldBe` ["murderPlot"]
            exWarnings ex `shouldBe` []
            T.isInfixOf "-- Sabela: kind=chart" src `shouldBe` True
            T.isInfixOf "-- Sabela: param=xCol column Murder" src `shouldBe` True
            T.isInfixOf "murderPlot xCol yCol title tbl =" src `shouldBe` True
            T.isInfixOf "|> C.enc C.X xCol" src `shouldBe` True
            T.isInfixOf "arrests\n" (T.replace "table arrests" "" src) `shouldBe` False

        it "records that a summed part needs a column of numbers" $ do
            let summed =
                    cell
                        3
                        "C.chart arrests\n  |> C.enc C.X (DT.col @\"State\")\n  |> C.enc C.Y (DT.col @\"Murder\")\n  |> C.aggregateOn C.Y C.Sum\n"
                src2 = exSource (extractModuleIn [deps, summed] "Components.Total" "" [summed])
            T.isInfixOf "-- Sabela: param=yCol column:number:sum Murder" src2
                `shouldBe` True
            T.isInfixOf "-- Sabela: param=xCol column State" src2 `shouldBe` True
            T.isInfixOf "@yCol@: a column of numbers" src2 `shouldBe` True

        it "keeps a chart's filters with the caller, who passes the filtered table in" $ do
            let filteredChart =
                    cell
                        4
                        "C.chart (gdp |> DT.filterBy (`notElem` [\"World\"]) (DT.col @\"Country Name\"))\n  |> C.enc C.X (DT.col @\"Year\")\n"
                ex4 = extractModuleIn [deps, filteredChart] "Components.Trend" "" [filteredChart]
            T.isInfixOf "trend xCol tbl =" (exSource ex4) `shouldBe` True
            T.isInfixOf "C.chart tbl" (exSource ex4) `shouldBe` True
            T.isInfixOf "C.chart (gdp" (exSource ex4) `shouldBe` False
            last (T.lines (exReplacement ex4))
                `shouldBe` "trend (DT.col @\"Year\") (gdp |> DT.filterBy (`notElem` [\"World\"]) (DT.col @\"Country Name\"))"

        it
            "leaves a note written beside the chart in the notebook, not in the component" $ do
            let noted =
                    cell
                        5
                        "C.chart arrests\n  |> C.mark C.Bar\n-- checked against the 1973 report\n"
                ex5 = extractModuleIn [deps, noted] "Components.Bars" "" [noted]
            T.isInfixOf "1973 report" (exSource ex5) `shouldBe` False
            T.isInfixOf "-- checked against the 1973 report" (exReplacement ex5)
                `shouldBe` True

        it "leaves the notebook a call that passes back what the chart had" $
            last (T.lines (exReplacement ex))
                `shouldBe` "murderPlot (DT.col @\"Murder\") (DT.col @\"Assault\") \"Murder vs Assault\" arrests"

        it "keeps an expression out of the module wherever it stands in the cell" $ do
            let ex2 =
                    extractModule
                        "Components.Bar"
                        ""
                        [cell 1 "C.chart arrests\n  |> C.mark C.Bar\n\nbar tbl = C.chart tbl\n"]
            T.isInfixOf "C.chart arrests" (exSource ex2) `shouldBe` False
            T.isInfixOf "bar tbl = C.chart tbl" (exSource ex2) `shouldBe` True
            T.isInfixOf "C.chart arrests" (exReplacement ex2) `shouldBe` True

        it
            "names the lines a module cannot hold, so a component that would not build is refused"
            $ do
                promptOnlyLines "import X\n\npopulation <- TCSV.readCsv @P \"p.csv\"\nf x = x\n"
                    `shouldBe` ["population <- TCSV.readCsv @P \"p.csv\""]
                promptOnlyLines
                    "f xs = [y | x <- xs, y <- x]\n  where g = do\n          a <- pure 1\n          pure a\n"
                    `shouldBe` []

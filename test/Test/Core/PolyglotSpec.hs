{-# LANGUAGE OverloadedStrings #-}

{- | Pure Arrange-Act-Assert specs for hosted polyglot analysis and lowering.
Runs in microseconds with zero IO.
-}
module Test.Core.PolyglotSpec (spec) where

import qualified Data.Set as S
import qualified Data.Text as T
import Sabela.Model (Cell (..), Notebook (..), codeCell)
import Sabela.Parse (CellSymbols (..))
import Sabela.Polyglot (
    isHostedPolyglot,
    lowerHostedCell,
    polyglotImpliedDeps,
    pythonCellSymbols,
    rCellSymbols,
 )
import qualified Sabela.SessionTypes as ST
import qualified Sabela.Topo as Topo
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Core: Sabela.Polyglot (pure AAA)" $ do
    it "extracts top-level Python defs and free uses while ignoring comments" $ do
        let src =
                T.unlines
                    [ "# comment mentioning ignored_var"
                    , "import numpy as np"
                    , "preds = model.predict(testDf)"
                    ]

        let syms = pythonCellSymbols src

        csDefs syms `shouldBe` S.fromList ["np", "preds"]
        S.member "testDf" (csUses syms) `shouldBe` True
        S.member "ignored_var" (csUses syms) `shouldBe` False

    it "extracts top-level R defs and free uses" $ do
        let src =
                T.unlines
                    [ "# fit gam"
                    , "gam_preds <- predict(grid_gam, newdata = testDf)"
                    ]

        let syms = rCellSymbols src

        csDefs syms `shouldBe` S.fromList ["gam_preds"]
        S.member "testDf" (csUses syms) `shouldBe` True

    it "enables hosted mode and implies Arrow deps for Haskell + R + Python" $ do
        let nb =
                Notebook
                    "poly.md"
                    [ codeCell 1 ST.Haskell "-- cabal: build-depends: dataframe\ntrainDf = undefined"
                    , codeCell 2 ST.R "gam_preds <- trainDf$x"
                    , codeCell 3 ST.Python "rf_preds = trainDf['x']"
                    ]

        let hosted = isHostedPolyglot nb
            deps = polyglotImpliedDeps nb

        hosted `shouldBe` True
        deps `shouldSatisfy` elem "inline-python >= 0.3.0.0"
        deps `shouldSatisfy` elem "inline-r >= 1.0"
        deps `shouldSatisfy` elem "dataframe-arrow-bridge"

    it "keeps legacy exportBridge Python notebooks out of hosted mode" $ do
        let nb =
                Notebook
                    "bridge.md"
                    [ codeCell 1 ST.Haskell "exportBridge \"x\" \"42\""
                    , codeCell 2 ST.Python "print(_bridge_x)"
                    ]

        let hosted = isHostedPolyglot nb

        hosted `shouldBe` False

    it "lowers Python and R cells with inbound marshalling and Haskell exports" $ do
        let c1 = codeCell 1 ST.Haskell "trainDf = undefined"
            c2 = codeCell 2 ST.Python "preds = trainDf['y']"
            c3 = codeCell 3 ST.Haskell "out = preds"
            nb = Notebook "poly.md" [c1, c2, c3]

        let lowered = lowerHostedCell nb c2
            (topo, _) = Topo.computeTopoOrder [c3, c2, c1]

        T.isInfixOf "_sabelaPySet \"trainDf\" trainDf" lowered `shouldBe` True
        T.isInfixOf "_sabelaPyExec 2 " lowered `shouldBe` True
        T.isInfixOf "let preds = _sabelaPyRead \"preds\"" lowered `shouldBe` True
        map cellId (Topo.trOrdered topo) `shouldBe` [1, 2, 3]

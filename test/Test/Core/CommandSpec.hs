{-# LANGUAGE OverloadedStrings #-}

{- | Pure Arrange-Act-Assert specs for the notebook functional core.
Tests 'stepNotebook' and 'CellContent' in microseconds with zero IO or sleeps.
-}
module Test.Core.CommandSpec (spec) where

import Sabela.Core.Command (
    NotebookCommand (..),
    RuntimeEffect (..),
    stepNotebook,
 )
import Sabela.Model (
    Cell (..),
    CellContent (..),
    Notebook (..),
    RunMode (..),
    cellContent,
    codeCell,
    fromCellContent,
    proseCell,
 )
import Sabela.Reactivity (RestartMode (..))
import qualified Sabela.SessionTypes as ST
import Test.Hspec (Spec, describe, it, shouldBe)

mkNotebook :: [Cell] -> Notebook
mkNotebook = Notebook "test.md"

dirtyIds :: Notebook -> [Int]
dirtyIds nb = [cellId c | c <- nbCells nb, cellDirty c]

effectTags :: [RuntimeEffect] -> [String]
effectTags = map tag
  where
    tag EffBroadcastNotebookState = "broadcastState"
    tag (EffBroadcast _) = "broadcast"
    tag (EffRunAffected cid _) = "runAffected:" ++ show cid
    tag (EffRunSingle cid _) = "runSingle:" ++ show cid
    tag EffRunAll = "runAll"
    tag (EffRestartKernel m) = "restart:" ++ show m

spec :: Spec
spec = describe "Core: Sabela.Core.Command (pure AAA)" $ do
    it "a reactive edit marks dependents dirty and schedules execution" $ do
        let initial =
                mkNotebook
                    [ codeCell 1 ST.Haskell "x = 1"
                    , codeCell 2 ST.Haskell "y = x + 1"
                    ]

        let (nextNb, effects) =
                stepNotebook False True RunReactive (CmdEditCell 1 "x = 2") initial

        dirtyIds nextNb `shouldBe` [1, 2]
        effectTags effects `shouldBe` ["broadcastState", "runAffected:1"]

    it "a deferred edit marks dependents dirty without scheduling execution" $ do
        let initial =
                mkNotebook
                    [ codeCell 1 ST.Haskell "x = 1"
                    , codeCell 2 ST.Haskell "y = x + 1"
                    ]

        let (nextNb, effects) =
                stepNotebook False True RunDeferred (CmdEditCell 1 "x = 2") initial

        dirtyIds nextNb `shouldBe` [1, 2]
        effectTags effects `shouldBe` ["broadcastState"]

    it "a comment-only edit updates source without marking dirty or running" $ do
        let initial = mkNotebook [codeCell 1 ST.Haskell "x = 1"]

        let (nextNb, effects) =
                stepNotebook False True RunReactive (CmdEditCell 1 "x = 1 -- note") initial

        dirtyIds nextNb `shouldBe` []
        effectTags effects `shouldBe` ["broadcastState"]

    it "editing a prose cell never marks it dirty or schedules a run" $ do
        let initial = mkNotebook [proseCell 1 "# Title"]

        let (nextNb, effects) =
                stepNotebook False True RunReactive (CmdEditCell 1 "# Updated") initial

        dirtyIds nextNb `shouldBe` []
        effectTags effects `shouldBe` ["broadcastState"]

    it "CmdRunAll on a dirty notebook schedules a single runAll effect" $ do
        let c1 = (codeCell 1 ST.Haskell "x = 2"){cellDirty = True}
            initial = mkNotebook [c1]

        let (_, effects) =
                stepNotebook False True RunDeferred CmdRunAll initial

        effectTags effects `shouldBe` ["runAll"]

    it "CmdRunAll while a build is in flight skips execution" $ do
        let c1 = (codeCell 1 ST.Haskell "x = 2"){cellDirty = True}
            initial = mkNotebook [c1]

        let (_, effects) =
                stepNotebook True True RunReactive CmdRunAll initial

        effectTags effects `shouldBe` ["broadcast"]

    it "CellContent round-trips Prose cells with zero execution state" $ do
        let original = proseCell 7 "Some markdown"

        let roundTripped = fromCellContent 7 (cellContent original)

        cellContent original `shouldBe` ProseContent "Some markdown"
        roundTripped `shouldBe` original

    it "CmdRestart marks only code cells dirty and schedules kernel restart" $ do
        let initial =
                mkNotebook
                    [ proseCell 1 "# Intro"
                    , codeCell 2 ST.Haskell "x = 1"
                    ]

        let (nextNb, effects) =
                stepNotebook False True RunReactive (CmdRestart RestartOnly) initial

        dirtyIds nextNb `shouldBe` [2]
        effectTags effects
            `shouldBe` ["broadcastState", "broadcast", "restart:RestartOnly"]

{-# LANGUAGE OverloadedStrings #-}

{- | The notebook's history: what an action is recorded as, what undoing it
puts back, what it leaves alone, and that it survives being read back from
disk; and how a build log is read for a component that does not build.
-}
module Test.Runtime.HistorySpec (spec) where

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Sabela.Components.Failure (componentFailureIn, fingerprintOf)
import Sabela.History
import Sabela.History.Store

cell :: Int -> T.Text -> CellSnap
cell i = CellSnap i "CodeCell" "Haskell"

snap :: [CellSnap] -> Snapshot
snap cs = Snapshot cs M.empty

undo :: [Change] -> Snapshot -> Either [Conflict] Snapshot
undo changes = applyChanges False [100 ..] (map invertChange (reverse changes))

spec :: Spec
spec = do
    describe "history: an action's changes" $ do
        let before = snap [cell 1 "load", cell 2 "chart bar"]
            joined =
                snap [cell 1 "load", cell 2 "chart bar", cell 3 "join", cell 4 "chart joined"]

        it "records cells added, with where they stood" $
            diffSnapshots before joined
                `shouldBe` [ Inserted (cell 3 "join") (Just (cell 2 "chart bar"))
                           , Inserted (cell 4 "chart joined") (Just (cell 3 "join"))
                           ]

        it "undoes a step that added two cells as one" $
            undo (diffSnapshots before joined) joined `shouldBe` Right before

        it "puts an edited cell back to what it said" $ do
            let after = snap [cell 1 "load", cell 2 "chart scatter"]
            undo (diffSnapshots before after) after `shouldBe` Right before

        it "puts a removed cell back where it was" $ do
            let after = snap [cell 2 "chart bar"]
            undo (diffSnapshots before after) after `shouldBe` Right before

        it "restores and removes component files" $ do
            let with =
                    Snapshot
                        (snCells before)
                        (M.fromList [("components/Components/A.hs", "module A")])
                changes = diffSnapshots before with
            changes
                `shouldBe` [FileChanged "components/Components/A.hs" Nothing (Just "module A")]
            undo changes with `shouldBe` Right before
            restartNeeded changes `shouldBe` True

    describe "history: undo is selective" $ do
        let before = snap [cell 1 "load", cell 2 "chart bar"]
            after = snap [cell 1 "load", cell 2 "chart scatter"]
            changes = diffSnapshots before after

        it "keeps later work on other cells" $ do
            let later = snap [cell 1 "load", cell 2 "chart scatter", cell 3 "notes"]
            undo changes later
                `shouldBe` Right (snap [cell 1 "load", cell 2 "chart bar", cell 3 "notes"])

        it "reports a conflict when the same cell was edited since, and changes nothing" $ do
            let later = snap [cell 1 "load", cell 2 "chart scatter, by hand"]
            case undo changes later of
                Left [Conflict m] -> do
                    m `shouldSatisfy` T.isInfixOf "edited since"
                    m `shouldSatisfy` T.isInfixOf "chart scatter"
                other -> expectationFailure (show other)

        it "goes ahead when forced" $ do
            let later = snap [cell 1 "load", cell 2 "chart scatter, by hand"]
            applyChanges True [] (map invertChange changes) later `shouldBe` Right before

        it "finds its cells by what they say when their ids have changed" $ do
            let reopened = snap [cell 7 "load", cell 8 "chart scatter"]
            undo changes reopened
                `shouldBe` Right (snap [cell 7 "load", cell 8 "chart bar"])

        it "does not ask for a restart when only a chart changed" $
            restartNeeded changes `shouldBe` False

    describe "history: undoing an older step" $ do
        let edit i b a = Action i ("step " <> T.pack (show i)) "" 0 [Edited 2 b a] False
            first = edit 1 "chart" "chart, filtered"
            second = edit 2 "chart, filtered" "chart, filtered, bar"
            elsewhere = Action 3 "notes" "" 0 [Inserted (cell 9 "notes") Nothing] False
            final = snap [cell 1 "load", cell 2 "chart, filtered, bar", cell 9 "notes"]

        it "names the later steps that changed the same cell, and no others" $
            map acId (laterStepsOn first [first, second, elsewhere]) `shouldBe` [2]

        it "leaves out later steps already undone" $
            laterStepsOn first [first, second{acUndone = True}, elsewhere] `shouldBe` []

        it
            "comes back to before the step when those are undone first, keeping other work"
            $ do
                let back steps s = foldl (\acc a -> acc >>= undo (acChanges a)) (Right s) steps
                back [second, first] final
                    `shouldBe` Right (snap [cell 1 "load", cell 2 "chart", cell 9 "notes"])

        it "still reports a cell edited by hand, which no later step explains" $ do
            let byHand = snap [cell 1 "load", cell 2 "chart, filtered -- mine"]
            undo (acChanges first) byHand `shouldSatisfy` either (const True) (const False)
            laterStepsOn first [first] `shouldBe` []

    describe "history: a copy of a cell is not that cell" $ do
        let before = snap [cell 4 "chart", cell 5 "chart"]
            after = snap [cell 4 "chart, bar", cell 5 "chart"]
            changes = diffSnapshots before after

        it
            "refuses an undo whose cell was edited since, though a copy still says the old text"
            $ do
                let byHand = snap [cell 4 "chart, bar -- mine", cell 5 "chart"]
                undo changes byHand `shouldSatisfy` either (const True) (const False)

        it "undoes on the cell itself and leaves the copy alone" $
            undo changes after `shouldBe` Right before

        it "does not take a copy that already says the target for the cell" $ do
            let moved = snap [cell 4 "chart, pie", cell 5 "chart"]
            undo changes moved `shouldSatisfy` either (const True) (const False)

    describe "history: the store" $ do
        let s0 = snap [cell 1 "load"]
            s1 = snap [cell 1 "load", cell 2 "chart bar"]
            s2 = snap [cell 1 "load", cell 2 "chart scatter"]
            s3 = snap [cell 1 "load", cell 2 "chart pie"]

        it "groups what happened inside an action into one step, and keeps it on disk" $
            withSystemTempDirectory "sabela-history" $ \dir -> do
                store <- newHistoryStore dir
                beginAction store "nb.md" "Charted load" "" s0

                Just a <- commitAction store "nb.md" s1
                hasIgnore <- doesFileExist (dir </> ".sabela" </> "history" </> ".gitignore")
                reopened <- newHistoryStore dir
                labels <- map acLabel <$> listActions reopened "nb.md"

                acLabel a `shouldBe` "Charted load"
                hasIgnore `shouldBe` True
                labels `shouldBe` ["Charted load"]

        it "folds a run of tweaks with one key into one step" $
            withSystemTempDirectory "sabela-history" $ \dir -> do
                store <- newHistoryStore dir
                beginAction store "nb.md" "Charted load" "" s0
                _ <- commitAction store "nb.md" s1
                beginAction store "nb.md" "Changed chart" "chart:2" s1
                _ <- commitAction store "nb.md" s2
                beginAction store "nb.md" "Changed chart" "chart:2" s2
                _ <- commitAction store "nb.md" s3
                actions <- listActions store "nb.md"
                map acLabel actions `shouldBe` ["Charted load", "Changed chart"]
                acChanges (last actions) `shouldBe` [Edited 2 "chart bar" "chart pie"]

        it
            "makes a join and the chart drawn from it one step, which one undo takes back"
            $ withSystemTempDirectory "sabela-history"
            $ \dir -> do
                store <- newHistoryStore dir
                let joined = snap [cell 1 "load", cell 2 "join"]
                    charted = snap [cell 1 "load", cell 2 "join", cell 3 "chart joined"]
                beginAction store "nb.md" "Joined a and b" "join:a_b" s0
                _ <- commitAction store "nb.md" joined
                beginAction store "nb.md" "Added a chart of a_b" "join:a_b" joined
                _ <- commitAction store "nb.md" charted
                [a] <- listActions store "nb.md"
                acLabel a `shouldBe` "Joined a and b"
                applyChanges False [] (map invertChange (reverse (acChanges a))) charted
                    `shouldBe` Right s0

        it "merges one sitting across an hour gap into a single step" $
            withSystemTempDirectory "sabela-history" $ \dir -> do
                store <- newHistoryStore dir
                let k = "sitting:filter:2:c:1"
                beginAction store "nb.md" "Filtered rows by c" k s1
                _ <- commitAction store "nb.md" s2
                [a] <- listActions store "nb.md"
                ageLastAction store 3600

                beginAction store "nb.md" "Filtered rows by c" k s2
                _ <- commitAction store "nb.md" s3
                merged <- listActions store "nb.md"

                map acId merged `shouldBe` [acId a]

        it "starts a fresh sitting step after a different action interrupts it" $
            withSystemTempDirectory "sabela-history" $ \dir -> do
                store <- newHistoryStore dir
                let k = "sitting:filter:2:c:1"
                beginAction store "nb.md" "Filtered rows by c" k s1
                _ <- commitAction store "nb.md" s2
                beginAction store "nb.md" "Changed chart" "chart:2" s2
                _ <- commitAction store "nb.md" s3

                beginAction store "nb.md" "Filtered rows by c" k s3
                _ <- commitAction store "nb.md" s1
                actions <- listActions store "nb.md"

                length actions `shouldBe` 3

        it "keeps steps with different keys apart" $
            withSystemTempDirectory "sabela-history" $ \dir -> do
                store <- newHistoryStore dir
                beginAction store "nb.md" "Changed chart" "chart:2" s1
                _ <- commitAction store "nb.md" s2
                beginAction store "nb.md" "Filtered rows" "filter:2:c" s2
                _ <- commitAction store "nb.md" s3
                length <$> listActions store "nb.md" `shouldReturn` 2

        it "picks up a change made outside any action as a step of its own" $
            withSystemTempDirectory "sabela-history" $ \dir -> do
                store <- newHistoryStore dir
                flushAmbient store "nb.md" s1
                flushAmbient store "nb.md" s2
                map acLabel <$> listActions store "nb.md" `shouldReturn` ["Edited a cell"]

        it "takes a notebook read from disk as its starting point, not as an edit" $
            withSystemTempDirectory "sabela-history" $ \dir -> do
                store <- newHistoryStore dir
                flushAmbient store "nb.md" s1
                rebaseOn store "nb.md" s3
                flushAmbient store "nb.md" s3
                listActions store "nb.md" `shouldReturn` []

        it "offers the latest committed step as undoable" $
            withSystemTempDirectory "sabela-history" $ \dir -> do
                store <- newHistoryStore dir
                beginAction store "nb.md" "Charted load" "" s0

                Just a <- commitAction store "nb.md" s1
                undoable <- fmap acId <$> latestUndoable store

                undoable `shouldBe` Just (acId a)

        it "moves an undone step from undoable to redoable" $
            withSystemTempDirectory "sabela-history" $ \dir -> do
                store <- newHistoryStore dir
                beginAction store "nb.md" "Charted load" "" s0
                Just a <- commitAction store "nb.md" s1

                markUndone store (acId a) True s0
                undoable <- latestUndoable store
                redoable <- fmap acId <$> latestRedoable store

                undoable `shouldBe` Nothing
                redoable `shouldBe` Just (acId a)

    describe "a component that does not build" $ do
        let failing =
                T.unlines
                    [ "Building library for sabela-components-0.1.0.0..."
                    , "Components/PopGdpScatter.hs:18:12: error: [GHC-58481]"
                    , "    parse error on input `<-'"
                    , "   |"
                    , "18 | population <- TCSV.readCsv"
                    , "Error: [Cabal-7125]"
                    , "Failed to build sabela-components-0.1.0.0."
                    ]

        it "is named from the build log, with the reason" $
            case componentFailureIn failing of
                Just (m, why) -> do
                    m `shouldBe` "Components.PopGdpScatter"
                    why `shouldSatisfy` T.isInfixOf "parse error"
                Nothing -> expectationFailure "no failure found"

        it "is not blamed for a failure elsewhere" $
            componentFailureIn
                "src/Main.hs:3:1: error: oops\nFailed to build sabela-repl-0."
                `shouldBe` Nothing

        it "has a fingerprint that changes when a source changes" $
            fingerprintOf [("A.hs", "one")] `shouldNotBe` fingerprintOf [("A.hs", "two")]

{-# LANGUAGE OverloadedStrings #-}

module Test.CellCacheSpec (spec) where

import Control.Exception (bracket)
import Data.Either (isLeft)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import System.Directory (doesDirectoryExist)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Sabela.Cache.Directive (CacheDirective (..), cacheDirective)
import Sabela.Cache.Disk
import Sabela.Cache.Key (ambientText, cellKeys, literalPaths)
import Sabela.Cache.Rewrite
import Sabela.Handlers.CellCache (prefetchOrder)
import Test.CellFixture (mkCell)

spec :: Spec
spec = describe "persistent cell cache" $ do
    directiveSpec
    analyseSpec
    hitSourceSpec
    typesSpec
    keySpec
    diskSpec
    prefetchSpec

directiveSpec :: Spec
directiveSpec = describe "the -- cache: directive" $ do
    it "persist opts in" $
        cdPersist (cacheDirective "-- cache: persist\nx <- f") `shouldBe` True
    it "an ordinary cell is not cached" $
        cdPersist (cacheDirective "x <- f") `shouldBe` False
    it "off wins" $
        cdPersist (cacheDirective "-- cache: persist\n-- cache: off") `shouldBe` False
    it "watch collects paths" $
        cdWatch (cacheDirective "-- cache: watch data/a.csv\n-- cache: watch b.txt")
            `shouldBe` ["data/a.csv", "b.txt"]

analyseSpec :: Spec
analyseSpec = describe "which cells can be restored" $ do
    it "numbers monadic and pure binders in source order" $
        analyseCell "df <- D.readCsv \"a.csv\"\nn :: Int\nn = 3\nlet m = n + 1\nprint m"
            `shouldBe` Right
                [ Binder "df" "v0" Monadic
                , Binder "n" "v1" Pure
                , Binder "m" "v2" Pure
                ]
    it "a strict bind is still a name" $
        analyseCell "!xs <- pure [1, 2, 3 :: Int]" `shouldBe` Right [Binder "xs" "v0" Monadic]
    it "functions and types are declarations, not values" $
        analyseCell "f x = x + 1\ndata T = T Int\ng :: Int -> Int\ng = (* 2)"
            `shouldBe` Right [Binder "g" "v0" Pure]
    it "a cell with only output caches its output" $
        analyseCell "print (sum [1 .. 10 :: Int])" `shouldBe` Right []
    it "refuses a pattern bind" $
        analyseCell "(a, b) <- pure (1, 2)" `shouldSatisfy` isLeft
    it "refuses a splice" $
        analyseCell "$(deriveStuff ''T)" `shouldSatisfy` isLeft
    it "refuses a name bound twice" $
        analyseCell "x <- f\nx <- g x" `shouldSatisfy` isLeft
    it "refuses a value that refers to itself" $
        analyseCell "xs = 1 : xs" `shouldSatisfy` isLeft
    it "refuses a value a declaration above it uses" $
        analyseCell "f n = n + total\ntotal = 10" `shouldSatisfy` isLeft
    it "accepts a value a declaration below it uses" $
        analyseCell "total = 10\nf n = n + total" `shouldBe` Right [Binder "total" "v0" Pure]

hitSourceSpec :: Spec
hitSourceSpec = describe "the cell as it runs on a hit" $ do
    let stored = M.fromList [("df", ("/c/v0.parquet", "DataFrame")), ("n", ("/c/v1.bin", "Int"))]
        src = "import qualified DataFrame as D\ndf <- D.readCsv \"a.csv\"\nn :: Int\nn = D.nRows df\nprint n"
        hit = hitSource src stored False
    it "restores a monadic binder with the action as its type witness" $
        hit `shouldSatisfy` T.isInfixOf "df <- Sabela.Notebook.Cache.restore \"/c/v0.parquet\" \"DataFrame\" $ D.readCsv \"a.csv\""
    it "renames a pure binder and its signature to a witness, then restores it" $ do
        hit `shouldSatisfy` T.isInfixOf "sabelaWitness_n :: Int"
        hit `shouldSatisfy` T.isInfixOf "sabelaWitness_n = D.nRows df"
        hit `shouldSatisfy` T.isInfixOf "n <- Sabela.Notebook.Cache.restore \"/c/v1.bin\" \"Int\" (pure sabelaWitness_n)"
    it "keeps imports and drops expressions" $ do
        hit `shouldSatisfy` T.isInfixOf "import qualified DataFrame as D"
        hit `shouldNotSatisfy` T.isInfixOf "print n"
    it "keeps expressions when their output must be live" $
        hitSource src stored True `shouldSatisfy` T.isInfixOf "print n"
    it "writes the store statement for every binder" $
        storeStatement "/s" [Binder "df" "v0" Monadic, Binder "n" "v1" Pure]
            `shouldBe` "Sabela.Notebook.Cache.store \"/s\" [Sabela.Notebook.Cache.slot \"v0\" df, Sabela.Notebook.Cache.slot \"v1\" n]"

typesSpec :: Spec
typesSpec = describe "only single-typed values are stored" $ do
    it "accepts concrete types" $ do
        monomorphicType "Int" `shouldBe` True
        monomorphicType "M.Map Text [Double]" `shouldBe` True
        monomorphicType "TypedDataFrame '[Column \"amount\" Double]" `shouldBe` True
    it "refuses type variables and contexts" $ do
        monomorphicType "[a]" `shouldBe` False
        monomorphicType "Num a => a" `shouldBe` False
        monomorphicType "forall b. b -> b" `shouldBe` False

keySpec :: Spec
keySpec = describe "cache keys" $ do
    let cells srcB =
            [ mkCell 1 "import qualified Data.Map as M"
            , mkCell 2 "base = 10 :: Int"
            , mkCell 3 srcB
            , mkCell 4 "-- cache: persist\ntotal <- pure (scaled * 2)"
            ]
        keysOf cs = cellKeys "env" (ambientText cs) M.empty cs
        k4 cs = M.lookup 4 (keysOf cs)
    it "a comment edit keeps every key" $
        k4 (cells "scaled = base * 3") `shouldBe` k4 (cells "scaled = base * 3 -- triple")
    it "an upstream edit changes the downstream key" $
        k4 (cells "scaled = base * 3") `shouldNotBe` k4 (cells "scaled = base * 4")
    it "an instance anywhere changes every key" $ do
        let withInstance = cells "scaled = base * 3" ++ [mkCell 5 "instance Show (Int -> Int) where show _ = \"f\""]
        k4 withInstance `shouldNotBe` k4 (cells "scaled = base * 3")
    it "a new import changes every key" $ do
        let extra = mkCell 0 "import qualified Data.Set as S" : cells "scaled = base * 3"
        k4 extra `shouldNotBe` k4 (cells "scaled = base * 3")
    it "the environment is part of every key" $ do
        let cs = cells "scaled = base * 3"
        M.lookup 4 (cellKeys "env-a" (ambientText cs) M.empty cs)
            `shouldNotBe` M.lookup 4 (cellKeys "env-b" (ambientText cs) M.empty cs)
    it "reordering a compiled type's fields invalidates its users, and nothing else" $ do
        let nb fields =
                [ mkCell 1 ("-- compile: Px\ndata Px = Px { " <> fields <> " }")
                , mkCell 2 "-- compile: Px\nmkPx :: Int -> Px\nmkPx i = Px (fromIntegral i) i"
                , mkCell 3 "-- cache: persist\nbook <- pure (map mkPx [1 .. 10])"
                , mkCell 4 "-- cache: persist\nunrelated <- pure (42 :: Int)"
                ]
            before = keysOf (nb "bid :: Double, qty :: Int")
            after = keysOf (nb "qty :: Int, bid :: Double")
        M.lookup 3 before `shouldNotBe` M.lookup 3 after
        M.lookup 4 before `shouldBe` M.lookup 4 after
    it "finds file paths written in the cell" $
        literalPaths "df <- D.readCsv \"data/train.csv\"\nlet name = \"plain\"" `shouldBe` ["data/train.csv"]

diskSpec :: Spec
diskSpec = describe "the on-disk store" $ do
    it "commits an entry that reads back verified" $ withCache $ \root -> do
        writeEntry root "k1" "hello"
        r <- lookupEntry root "k1"
        fmap (mStdout . snd) r `shouldBe` Right "out"
    it "discards an entry whose value file was changed" $ withCache $ \root -> do
        dir <- writeEntry root "k2" "hello"
        BS.writeFile (dir </> "v0.bin") "HELLO"
        lookupEntry root "k2" >>= (`shouldSatisfy` isLeft)
        doesDirectoryExist dir `shouldReturn` False
    it "ignores an entry signed with another key" $ withCache $ \root -> do
        _ <- writeEntry root "k3" "hello"
        withSystemTempDirectory "sabela-cache-key" $ \other -> do
            setEnv "XDG_CONFIG_HOME" other
            stranger <- openCacheRoot (rootPath root </> ".." </> ".." </> "..")
            lookupEntry stranger "k3" >>= (`shouldSatisfy` isLeft)
    it "a second commit of the same key keeps the first" $ withCache $ \root -> do
        _ <- writeEntry root "k4" "first"
        st <- newStaging root "k4"
        BS.writeFile (stDir st </> "v0.bin") "second"
        now <- getCurrentTime
        commitEntry root st (manifest "k4" now) `shouldReturn` False
  where
    withCache act =
        withSystemTempDirectory "sabela-cache-spec" $ \dir -> do
            saved <- lookupEnv "XDG_CONFIG_HOME"
            bracket
                (setEnv "XDG_CONFIG_HOME" (dir </> "config") >> openCacheRoot (dir </> "work"))
                (const (maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME") saved))
                act
    writeEntry root key body = do
        st <- newStaging root key
        BS.writeFile (stDir st </> "v0.bin") body
        now <- getCurrentTime
        ok <- commitEntry root st (manifest key now)
        ok `shouldBe` True
        either (const "") fst <$> lookupEntry root key
    manifest key now =
        Manifest
            { mFormat = 0
            , mKey = key
            , mNotebook = "nb"
            , mCellId = 1
            , mSlots = [SlotMeta "v0" "x" "bin" "Int" 0 ""]
            , mStdout = "out"
            , mRuntimeMs = 1000
            , mBytes = 0
            , mCreatedAt = now
            , mHmac = ""
            }

prefetchSpec :: Spec
prefetchSpec = describe "prefetch order" $
    it "decodes what a recomputing cell reads first, then the rest in run order" $ do
        now <- getCurrentTime
        let cells =
                [ mkCell 1 "a <- pure 1"
                , mkCell 2 "b <- pure 2"
                , mkCell 3 "c <- pure 3"
                , mkCell 4 "d = b + 1"
                ]
            hit cid = (show cid, manifestFor cid now)
            hits = M.fromList [(cid, hit cid) | cid <- [1, 2, 3]]
        map fst (prefetchOrder cells cells hits) `shouldBe` ["2", "1", "3"]
  where
    manifestFor cid now =
        Manifest 1 (T.pack (show (cid :: Int))) "nb" cid [] "" 0 0 now ""

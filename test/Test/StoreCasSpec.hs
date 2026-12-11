{-# LANGUAGE OverloadedStrings #-}

module Test.StoreCasSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Sabela.Session (SessionConfig (..))
import Sabela.Session.FastRepl (directGhciArgs)
import Sabela.Session.Project (
    HaddockScope (..),
    ProjectBuildPolicy (..),
    readProjectBuildPolicy,
    renderProjectTail,
    stripIndexStateFromProject,
 )
import Sabela.Session.StoreCas (
    CasPlan (..),
    CasUnit (..),
    casObjectRelPath,
    packStoreUnit,
    parsePlanFile,
    rewriteConfToPkgroot,
    sha256Hex,
    unpackStoreUnit,
 )
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = describe "StoreCas, FastRepl & ProjectBuildPolicy" $ do
    describe "rewriteConfToPkgroot" $ do
        it "replaces absolute store compiler dir with ${pkgroot}" $ do
            let storeDir = "/home/user/.cabal/store/ghc-9.10.3-1be3"
                raw =
                    TE.encodeUtf8 $
                        T.unlines
                            [ "import-dirs: /home/user/.cabal/store/ghc-9.10.3-1be3/foo-1.0-abc/lib"
                            , "library-dirs: /home/user/.cabal/store/ghc-9.10.3-1be3/foo-1.0-abc/lib"
                            , "dynamic-library-dirs: /home/user/.cabal/store/ghc-9.10.3-1be3/foo-1.0-abc/lib"
                            ]
                out = TE.decodeUtf8 (rewriteConfToPkgroot storeDir raw)
            out `shouldSatisfy` T.isInfixOf "${pkgroot}/foo-1.0-abc/lib"
            out `shouldNotSatisfy` T.isInfixOf "/home/user/.cabal/store"

        it "handles trailing slash on store compiler dir" $ do
            let storeDir = "/tmp/store/ghc-9.12.2-cd4b/"
                raw = "import-dirs: /tmp/store/ghc-9.12.2-cd4b/bar-2.0/lib\n"
                out = TE.decodeUtf8 (rewriteConfToPkgroot storeDir raw)
            out `shouldBe` "import-dirs: ${pkgroot}/bar-2.0/lib\n"

    describe "packStoreUnit / unpackStoreUnit" $ do
        it "round-trips a store unit with relocated .conf into a fresh store dir" $
            withSystemTempDirectory "sabela-cas-test" $ \tmp -> do
                let srcStore = tmp </> "src-store" </> "ghc-9.10.3-1be3"
                    dstStore = tmp </> "dst-store" </> "ghc-9.10.3-1be3"
                    uid = "demo-pkg-1.0.0-deadbeef"
                    archive = tmp </> "cas" </> (uid ++ ".tar.gz")
                createDirectoryIfMissing True (srcStore </> uid </> "lib")
                createDirectoryIfMissing True (srcStore </> "package.db")
                BS.writeFile (srcStore </> uid </> "lib" </> "Demo.hi") "fake-hi-bytes"
                BS.writeFile
                    (srcStore </> "package.db" </> (uid ++ ".conf"))
                    (TE.encodeUtf8 ("import-dirs: " <> T.pack srcStore <> "/" <> T.pack uid <> "/lib\n"))

                packed <- packStoreUnit srcStore uid archive
                packed `shouldBe` True
                doesFileExist archive `shouldReturn` True

                unpacked <- unpackStoreUnit archive dstStore uid
                unpacked `shouldBe` True
                BS.readFile (dstStore </> uid </> "lib" </> "Demo.hi") `shouldReturn` "fake-hi-bytes"
                confBytes <- BS.readFile (dstStore </> "package.db" </> (uid ++ ".conf"))
                TE.decodeUtf8 confBytes `shouldBe` ("import-dirs: ${pkgroot}/" <> T.pack uid <> "/lib\n")

    describe "sha256Hex & casObjectRelPath" $ do
        it "computes standard SHA-256 hex digest" $ do
            sha256Hex "" `shouldBe` "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
            sha256Hex "abc" `shouldBe` "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

        it "builds versioned CAS object paths" $ do
            let rel = casObjectRelPath "ghc-9.10.3-1be3" "vector-0.13.2.0-abc"
            T.pack rel `shouldSatisfy` T.isPrefixOf "v1/"
            T.pack rel `shouldSatisfy` T.isSuffixOf "/ghc-9.10.3-1be3/vector-0.13.2.0-abc.tar.gz"

    describe "parsePlanFile" $ do
        it "extracts transitive global library closure, excludes unreferenced exes and boot pkgs" $
            withSystemTempDirectory "sabela-plan-test" $ \tmp -> do
                let planPath = tmp </> "plan.json"
                BS.writeFile
                    planPath
                    ( TE.encodeUtf8 $
                        T.unlines
                            [ "{"
                            , "  \"compiler-id\": \"ghc-9.10.3\","
                            , "  \"os\": \"linux\","
                            , "  \"arch\": \"x86_64\","
                            , "  \"install-plan\": ["
                            , "    {\"id\": \"base-4.20.2.0-9cd7\", \"pkg-name\": \"base\", \"style\": \"global\", \"type\": \"pre-existing\", \"depends\": []},"
                            , "    {\"id\": \"dataframe-core-2.8.2.0-bbbb\", \"pkg-name\": \"dataframe-core\", \"style\": \"global\", \"type\": \"configured\", \"depends\": [\"base-4.20.2.0-9cd7\"]},"
                            , "    {\"id\": \"dataframe-3.10.0.0-aaaa\", \"pkg-name\": \"dataframe\", \"style\": \"global\", \"type\": \"configured\", \"depends\": [\"dataframe-core-2.8.2.0-bbbb\"]},"
                            , "    {\"id\": \"dataframe-3.10.0.0-e-bench-cccc\", \"pkg-name\": \"dataframe\", \"style\": \"global\", \"type\": \"configured\", \"component-name\": \"exe:bench\", \"depends\": []},"
                            , "    {\"id\": \"sabela-repl-0.1.0.0-inplace\", \"pkg-name\": \"sabela-repl\", \"style\": \"local\", \"type\": \"configured\","
                            , "      \"components\": {\"exe:main\": {\"depends\": [\"base-4.20.2.0-9cd7\", \"dataframe-3.10.0.0-aaaa\"]}}}"
                            , "  ]"
                            , "}"
                            ]
                    )
                ePlan <- parsePlanFile planPath
                case ePlan of
                    Left err -> expectationFailure err
                    Right p -> do
                        cpCompilerId p `shouldBe` "ghc-9.10.3"
                        cpHasLocalLibs p `shouldBe` False
                        cpDirectExeDeps p `shouldBe` ["base-4.20.2.0-9cd7", "dataframe-3.10.0.0-aaaa"]
                        map cuId (cpGlobalUnits p) `shouldMatchList` ["dataframe-3.10.0.0-aaaa", "dataframe-core-2.8.2.0-bbbb"]

    describe "renderProjectTail & stripIndexStateFromProject" $ do
        it "defaults readProjectBuildPolicy to unpinned index-state, dynamic-only, scoped haddock" $ do
            pol <- readProjectBuildPolicy
            pbpIndexState pol `shouldBe` Nothing
            pbpDynamicOnly pol `shouldBe` True
            pbpHaddockScope pol `shouldBe` HaddockDirectAndSatellites

        it "renders optional index-state, dynamic-only, and scoped haddock with dataframe satellites" $ do
            let pol =
                    ProjectBuildPolicy
                        { pbpIndexState = Just "2026-12-11T01:00:00Z"
                        , pbpDynamicOnly = True
                        , pbpHaddockScope = HaddockDirectAndSatellites
                        }
                tailTxt = T.pack (renderProjectTail pol ["dataframe >= 3.10", "text"])
            tailTxt `shouldSatisfy` T.isInfixOf "index-state: 2026-12-11T01:00:00Z"
            tailTxt `shouldSatisfy` T.isInfixOf "  library-vanilla: False"
            tailTxt `shouldSatisfy` T.isInfixOf "package dataframe-operations"
            tailTxt `shouldSatisfy` T.isInfixOf "package text"
            tailTxt `shouldNotSatisfy` T.isInfixOf "package *\n  ghc-options: -haddock"

        it "renders package * for HaddockAll and omits haddock for HaddockNone" $ do
            let polAll = ProjectBuildPolicy Nothing False HaddockAll
                polNone = ProjectBuildPolicy Nothing False HaddockNone
            T.pack (renderProjectTail polAll ["text"]) `shouldSatisfy` T.isInfixOf "package *"
            T.pack (renderProjectTail polNone ["text"]) `shouldBe` ""

        it "strips index-state line cleanly for unpinned solver retry" $
            withSystemTempDirectory "sabela-strip-idx" $ \tmp -> do
                writeFile (tmp </> "cabal.project") "packages: .\nindex-state: 2026-12-11T01:00:00Z\nshared: True\n"
                removed <- stripIndexStateFromProject tmp
                removed `shouldBe` True
                afterStrip <- readFile (tmp </> "cabal.project")
                afterStrip `shouldBe` "packages: .\nshared: True\n"
                removedAgain <- stripIndexStateFromProject tmp
                removedAgain `shouldBe` False

    describe "directGhciArgs" $ do
        it "includes package-db, hide-all-packages, unit package-ids, and json diagnostics" $ do
            let cfg =
                    SessionConfig
                        { scProjectDir = "/tmp/proj"
                        , scWorkDir = "/tmp/work"
                        , scCabalStoreDir = Nothing
                        , scExecutionTimeoutUs = 60000000
                        , scResyncTimeoutUs = 30000000
                        , scJsonDiagnostics = True
                        }
                args =
                    directGhciArgs
                        cfg
                        "/store/ghc-9.10.3/package.db"
                        ["base-4.20", "dataframe-3.10"]
                        ["OverloadedStrings"]
                        ["-Wall"]
                        "+RTS -N2 -RTS"
            args `shouldContain` ["--interactive", "-v0", "-hide-all-packages"]
            args `shouldContain` ["-package-db", "/store/ghc-9.10.3/package.db"]
            args `shouldContain` ["-package-id", "dataframe-3.10"]
            args `shouldContain` ["-fdiagnostics-as-json"]
            args `shouldContain` ["-XOverloadedStrings"]
            args `shouldContain` ["-Wall"]

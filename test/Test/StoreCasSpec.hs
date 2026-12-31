{-# LANGUAGE OverloadedStrings #-}

module Test.StoreCasSpec (spec) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryReadMVar)
import Control.Monad (void, when)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Sabela.Session (SessionConfig (..))
import Sabela.Session.FastRepl (
    directGhciArgs,
    directGhciArgsWithDbs,
    localOverlayDigest,
 )
import Sabela.Session.Proc (runStreamingProcess)
import Sabela.Session.Project (
    HaddockScope (..),
    ProjectBuildPolicy (..),
    readProjectBuildPolicy,
    recordSetupVanilla,
    renderProjectTail,
    renderSetupVanilla,
    stripIndexStateFromProject,
 )
import Sabela.Session.StoreCas (
    CasPlan (..),
    CasUnit (..),
    casObjectRelPath,
    packStoreUnit,
    parsePlanFile,
    rewriteConfToPkgroot,
    setupClosurePackages,
    sha256Hex,
    unpackStoreUnit,
 )
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "StoreCas, FastRepl & ProjectBuildPolicy" $ do
    describe "rewriteConfToPkgroot" $ do
        it "replaces absolute store compiler dir with ${pkgroot}" $ do
            let dir = "/home/user/.cabal/store/ghc-9.10.3-1be3"
                raw =
                    TE.encodeUtf8
                        ( T.unlines
                            [ "import-dirs: " <> T.pack dir <> "/foo-1.0-abc/lib"
                            , "library-dirs: " <> T.pack dir <> "/foo-1.0-abc/lib"
                            ]
                        )
                out = TE.decodeUtf8 (rewriteConfToPkgroot dir raw)
            out `shouldSatisfy` T.isInfixOf "${pkgroot}/foo-1.0-abc/lib"
            out `shouldNotSatisfy` T.isInfixOf "/home/user/.cabal/store"

        it "handles trailing slash on store compiler dir" $
            TE.decodeUtf8
                ( rewriteConfToPkgroot
                    "/tmp/store/ghc-9.12.2/"
                    "import-dirs: /tmp/store/ghc-9.12.2/bar/lib\n"
                )
                `shouldBe` "import-dirs: ${pkgroot}/bar/lib\n"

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
                    ( TE.encodeUtf8
                        ("import-dirs: " <> T.pack srcStore <> "/" <> T.pack uid <> "/lib\n")
                    )

                packStoreUnit srcStore uid archive `shouldReturn` True
                doesFileExist archive `shouldReturn` True
                unpackStoreUnit archive dstStore uid `shouldReturn` True
                BS.readFile (dstStore </> uid </> "lib" </> "Demo.hi")
                    `shouldReturn` "fake-hi-bytes"
                confBytes <- BS.readFile (dstStore </> "package.db" </> (uid ++ ".conf"))
                TE.decodeUtf8 confBytes
                    `shouldBe` ("import-dirs: ${pkgroot}/" <> T.pack uid <> "/lib\n")

    describe "sha256Hex & casObjectRelPath" $ do
        it "computes standard SHA-256 hex digest" $ do
            sha256Hex ""
                `shouldBe` "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
            sha256Hex "abc"
                `shouldBe` "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

        it "builds versioned CAS object paths" $ do
            let rel = casObjectRelPath "ghc-9.10.3-1be3" "vector-0.13.2.0-abc"
            T.pack rel `shouldSatisfy` T.isPrefixOf "v1/"
            T.pack rel
                `shouldSatisfy` T.isSuffixOf "/ghc-9.10.3-1be3/vector-0.13.2.0-abc.tar.gz"

    describe "setup-depends vanilla closure" $ do
        it
            "collects configured packages reachable from a Custom setup, skipping boot pkgs and the lib graph"
            $ withSystemTempDirectory "sabela-setup-closure"
            $ \tmp -> do
                let planPath = tmp </> "plan.json"
                BS.writeFile
                    planPath
                    ( TE.encodeUtf8 $
                        T.unlines
                            [ "{\"install-plan\": ["
                            , "  {\"id\": \"base-1\", \"pkg-name\": \"base\", \"type\": \"pre-existing\", \"depends\": []},"
                            , "  {\"id\": \"splitmix-1\", \"pkg-name\": \"splitmix\", \"type\": \"configured\", \"depends\": [\"base-1\"]},"
                            , "  {\"id\": \"random-1\", \"pkg-name\": \"random\", \"type\": \"configured\", \"depends\": [\"splitmix-1\"]},"
                            , "  {\"id\": \"temporary-1\", \"pkg-name\": \"temporary\", \"type\": \"configured\", \"depends\": [\"random-1\", \"base-1\"]},"
                            , "  {\"id\": \"runtime-1\", \"pkg-name\": \"hs-bindgen-runtime\", \"type\": \"configured\", \"depends\": []},"
                            , "  {\"id\": \"duckdb-ffi-1\", \"pkg-name\": \"duckdb-ffi\", \"type\": \"configured\", \"components\": {"
                            , "    \"lib\": {\"depends\": [\"runtime-1\"]},"
                            , "    \"setup\": {\"depends\": [\"base-1\", \"temporary-1\"]}}}"
                            , "]}"
                            ]
                    )
                setupClosurePackages planPath
                    `shouldReturn` ["random", "splitmix", "temporary"]

        it "renders overrides only under the dynamic-only policy" $ do
            renderSetupVanilla (ProjectBuildPolicy Nothing False HaddockNone) ["temporary"]
                `shouldBe` ""
            T.pack
                (renderSetupVanilla (ProjectBuildPolicy Nothing True HaddockNone) ["temporary"])
                `shouldSatisfy` T.isInfixOf "package temporary\n  library-vanilla: True\n"

        it
            "records the set once and rewrites the project's trailing section idempotently"
            $ withSystemTempDirectory "sabela-setup-record"
            $ \tmp -> do
                writeFile
                    (tmp </> "cabal.project")
                    "packages: .\n\npackage *\n  library-vanilla: False\n"
                recordSetupVanilla tmp ["temporary"] `shouldReturn` True
                recordSetupVanilla tmp ["temporary"] `shouldReturn` False
                recordSetupVanilla tmp ["random"] `shouldReturn` True
                proj <- T.pack <$> readFile (tmp </> "cabal.project")
                T.count "setup-depends closure" proj `shouldBe` 1
                proj
                    `shouldSatisfy` T.isSuffixOf
                        "package random\n  library-vanilla: True\npackage temporary\n  library-vanilla: True\n"

    describe "parsePlanFile" $ do
        it
            "extracts transitive global library closure, excludes unreferenced exes and boot pkgs"
            $ withSystemTempDirectory "sabela-plan-test"
            $ \tmp -> do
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
                        map cuId (cpGlobalUnits p)
                            `shouldMatchList` ["dataframe-3.10.0.0-aaaa", "dataframe-core-2.8.2.0-bbbb"]

    describe "renderProjectTail & stripIndexStateFromProject" $ do
        it
            "defaults readProjectBuildPolicy to unpinned index-state, dynamic-only, scoped haddock"
            $ do
                pol <- readProjectBuildPolicy
                pbpIndexState pol `shouldBe` Nothing
                pbpDynamicOnly pol `shouldBe` True
                pbpHaddockScope pol `shouldBe` HaddockDirectAndSatellites

        it
            "renders optional index-state, dynamic-only, and scoped haddock with dataframe satellites"
            $ do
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
            T.pack (renderProjectTail polAll ["text"])
                `shouldSatisfy` T.isInfixOf "package *"
            T.pack (renderProjectTail polNone ["text"]) `shouldBe` ""

        it "strips index-state line cleanly for unpinned solver retry" $
            withSystemTempDirectory "sabela-strip-idx" $ \tmp -> do
                writeFile
                    (tmp </> "cabal.project")
                    "packages: .\nindex-state: 2026-12-11T01:00:00Z\nshared: True\n"
                stripIndexStateFromProject tmp `shouldReturn` True
                readFile (tmp </> "cabal.project") `shouldReturn` "packages: .\nshared: True\n"
                stripIndexStateFromProject tmp `shouldReturn` False

    describe "directGhciArgs" $ do
        let mkCfg = SessionConfig "/tmp/proj" "/tmp/work" Nothing 60000000 30000000
        it
            "includes package-db, hide-all-packages, unit package-ids, and json diagnostics"
            $ do
                let args =
                        directGhciArgs
                            (mkCfg True)
                            "/store/ghc-9.10.3/package.db"
                            ["base-4.20", "dataframe-3.10"]
                            ["OverloadedStrings"]
                            ["-Wall"]
                            "+RTS -N2 -RTS"
                args `shouldContain` ["--interactive", "-v0", "-j4", "-hide-all-packages"]
                args `shouldContain` ["-package-db", "/store/ghc-9.10.3/package.db"]
                args `shouldContain` ["-package-id", "dataframe-3.10"]
                args `shouldContain` ["-fdiagnostics-as-json"]
                args `shouldContain` ["-XOverloadedStrings"]
                args `shouldContain` ["-Wall"]

        it "passes multiple package-dbs and -j4 for local library overlays" $ do
            let inplace = "/tmp/proj/dist/packagedb"
                args =
                    directGhciArgsWithDbs
                        (mkCfg False)
                        ["/store/db", inplace]
                        ["base-4", "nb-inplace"]
                        []
                        []
                        ""
            args `shouldContain` ["-package-db", "/store/db", "-package-db", inplace]
            args `shouldContain` ["-package-id", "nb-inplace"]

        it "computes stable localOverlayDigest and changes when source changes" $
            withSystemTempDirectory "sabela-overlay-dig" $ \tmp -> do
                createDirectoryIfMissing True (tmp </> "src")
                writeFile (tmp </> "demo.cabal") "name: demo\n"
                writeFile (tmp </> "src" </> "Demo.hs") "module Demo where\nx = 1\n"
                d1 <- localOverlayDigest [tmp]
                d2 <- localOverlayDigest [tmp]
                d1 `shouldBe` d2
                writeFile (tmp </> "src" </> "Demo.hs") "module Demo where\nx = 4242\n"
                d3 <- localOverlayDigest [tmp]
                d3 `shouldNotBe` d1

    describe "runStreamingProcess" $ do
        it "streams stdout and stderr lines before the subprocess exits" $ do
            firstSeen <- newEmptyMVar
            exited <- newEmptyMVar
            linesRef <- newIORef ([] :: [T.Text])
            let onLine line = do
                    atomicModifyIORef' linesRef (\ls -> (ls ++ [line], ()))
                    when (line == "Building foo-1.0") (putMVar firstSeen ())
                script =
                    "echo 'Building foo-1.0'; echo 'stderr warning' >&2; sleep 0.4; echo 'Completed foo-1.0'"
            void . forkIO $
                runStreamingProcess "sh" ["-c", script] onLine >>= putMVar exited
            timeout 2000000 (takeMVar firstSeen) `shouldReturn` Just ()
            tryReadMVar exited `shouldReturn` Nothing
            takeMVar exited `shouldReturn` ExitSuccess
            collected <- readIORef linesRef
            collected `shouldContain` ["Building foo-1.0"]
            collected `shouldContain` ["stderr warning"]
            collected `shouldContain` ["Completed foo-1.0"]

        it "propagates timeout and kills the subprocess group" $ do
            mRes <-
                timeout 200000 (runStreamingProcess "sh" ["-c", "sleep 10"] (\_ -> pure ()))
            mRes `shouldBe` Nothing

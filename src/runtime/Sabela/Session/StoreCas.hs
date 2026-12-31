{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Buck2-style 2-tier content-addressed Cabal store cache:
  * L1: Local/EFS directories (read-only shared dirs + optional writable spool)
  * L2: HTTPS S3/CDN read-through with SHA-256 verification + optional S3 publish

Each archived unit stores @<unit-id>/...@ and @package.db/<unit-id>.conf@ with
the store compiler root rewritten to @${pkgroot}@ so units relocate across any
@--store-dir@. Uses only packages already in @sabela.cabal@ (@tar@, @zlib@,
@http-client-tls@, @crypton@).
-}
module Sabela.Session.StoreCas (
    CasConfig (..),
    CasPlan (..),
    CasUnit (..),
    HydrateResult (..),
    readCasConfig,
    prepareProjectDeps,
    parsePlanFile,
    setupClosurePackages,
    discoverStoreCompilerDir,
    packStoreUnit,
    unpackStoreUnit,
    sha256Hex,
    rewriteConfToPkgroot,
    casObjectRelPath,
) where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as TarEntry
import qualified Codec.Compression.GZip as GZip
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (IOException, SomeException, bracket_, try)
import Control.Monad (forM, forM_, unless, void, when)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (Value (..), eitherDecodeFileStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.Foldable (toList)
import Data.List (isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client (
    Manager,
    Request (responseTimeout),
    httpLbs,
    parseRequest,
    responseBody,
    responseStatus,
    responseTimeoutMicro,
 )
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types.Status (statusCode)
import Sabela.Session (SessionConfig (..))
import Sabela.Session.GhcProbe (resolvedGhcPkgTarget)
import Sabela.Session.Proc (runStreamingProcess)
import Sabela.Session.Project (recordSetupVanilla, stripIndexStateFromProject)
import Sabela.Session.StartupMetrics (
    StartupMetrics (..),
    emptyMetrics,
    timedMs,
 )
import System.Directory (
    XdgDirectory (XdgCache),
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    getXdgDirectory,
    listDirectory,
    removeDirectoryRecursive,
    removeFile,
    renameDirectory,
    renameFile,
 )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (
    splitSearchPath,
    takeDirectory,
    takeFileName,
    (<.>),
    (</>),
 )
import System.Info (arch, os)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)

data CasConfig = CasConfig
    { ccEnabled :: !Bool
    , ccReadOnlyDirs :: ![FilePath]
    , ccWriteDir :: !(Maybe FilePath)
    , ccRemoteUrl :: !(Maybe String)
    , ccS3WriteUri :: !(Maybe String)
    }
    deriving (Eq, Show)

data CasUnit = CasUnit
    { cuId :: !Text
    , cuPkgName :: !Text
    , cuStyle :: !Text
    , cuType :: !Text
    }
    deriving (Eq, Show)

data CasPlan = CasPlan
    { cpCompilerId :: !Text
    , cpOs :: !Text
    , cpArch :: !Text
    , cpGlobalUnits :: ![CasUnit]
    , cpHasLocalLibs :: !Bool
    , cpLocalLibDirs :: ![FilePath]
    , cpLocalLibUnits :: ![Text]
    , cpDirectExeDeps :: ![Text]
    }
    deriving (Eq, Show)

data HydrateResult = HydrateResult
    { hrStoreCompilerDir :: !(Maybe FilePath)
    , hrPlan :: !(Maybe CasPlan)
    , hrMetrics :: !StartupMetrics
    }
    deriving (Eq, Show)

readCasConfig :: IO CasConfig
readCasConfig = do
    mOff <- lookupEnv "SABELA_CABAL_CAS"
    let disabled = case fmap (map toLower) mOff of
            Just "0" -> True
            Just "false" -> True
            Just "off" -> True
            _ -> False
    if disabled
        then pure (CasConfig False [] Nothing Nothing Nothing)
        else do
            mRo <- lookupEnv "SABELA_CABAL_CAS_RO"
            mRw <- lookupEnv "SABELA_CABAL_CAS_DIR"
            mUrl <- lookupEnv "SABELA_CABAL_CAS_URL"
            mS3 <- lookupEnv "SABELA_CABAL_CAS_S3_URI"
            let roDirs = maybe [] (filter (not . null) . splitSearchPath) mRo
            rwDir <- case mRw of
                Just "" -> pure Nothing
                Just d -> pure (Just d)
                Nothing -> do
                    r <-
                        try (getXdgDirectory XdgCache ("sabela" </> "cabal-cas")) ::
                            IO (Either SomeException FilePath)
                    pure (either (const Nothing) Just r)
            let remoteUrl = case mUrl of
                    Just u | not (null u) -> Just (dropTrailingSlash u)
                    _ -> Nothing
                s3Uri = case mS3 of
                    Just u | not (null u) -> Just (dropTrailingSlash u)
                    _ -> Nothing
            pure
                CasConfig
                    { ccEnabled = True
                    , ccReadOnlyDirs = roDirs
                    , ccWriteDir = rwDir
                    , ccRemoteUrl = remoteUrl
                    , ccS3WriteUri = s3Uri
                    }

dropTrailingSlash :: String -> String
dropTrailingSlash s
    | "/" `isSuffixOf` s = init s
    | otherwise = s

{- | Resolve plan.json (with automatic unpinned index-state retry), hydrate any
missing global store units from L1/L2 CAS, build remaining misses via Cabal,
and asynchronously publish newly compiled units back to writable L1 / S3.
-}
prepareProjectDeps ::
    CasConfig ->
    SessionConfig ->
    (Text -> IO ()) ->
    IO HydrateResult
prepareProjectDeps cas cfg onLog
    | not (ccEnabled cas) = pure (HydrateResult Nothing Nothing emptyMetrics)
    | otherwise = do
        (planMs, (planOk, unpinnedRetry)) <- timedMs (runDryRunWithFallback cfg onLog)
        if not planOk
            then
                pure
                    ( HydrateResult
                        Nothing
                        Nothing
                        emptyMetrics{smPlanMs = planMs, smUnpinnedRetry = unpinnedRetry}
                    )
            else do
                let planPath = scProjectDir cfg </> "dist-newstyle" </> "cache" </> "plan.json"
                ePlan <- parsePlanFile planPath
                case ePlan of
                    Left _ ->
                        pure
                            ( HydrateResult
                                Nothing
                                Nothing
                                emptyMetrics{smPlanMs = planMs, smUnpinnedRetry = unpinnedRetry}
                            )
                    Right plan -> do
                        storeBase <- resolveStoreBase cfg
                        mStoreComp <- discoverStoreCompilerDir storeBase (T.unpack (cpCompilerId plan))
                        case mStoreComp of
                            Nothing ->
                                pure
                                    ( HydrateResult
                                        Nothing
                                        (Just plan)
                                        emptyMetrics{smPlanMs = planMs, smUnpinnedRetry = unpinnedRetry}
                                    )
                            Just storeCompDir -> do
                                let pkgDb = storeCompDir </> "package.db"
                                    globalIds = [T.unpack (cuId u) | u <- cpGlobalUnits plan]
                                missingBefore <- filterMissingUnits pkgDb globalIds
                                (hydMs, (l1Hits, l2Hits, stillMissing)) <-
                                    timedMs (hydrateUnits cas storeCompDir missingBefore onLog)
                                when (l1Hits + l2Hits > 0) $
                                    recachePackageDb pkgDb
                                (buildMs, builtOk) <-
                                    if null stillMissing && not (cpHasLocalLibs plan)
                                        then pure (0, True)
                                        else timedMs (runBuildOnlyDeps cfg onLog)
                                when (builtOk && not (null stillMissing)) $
                                    void . forkIO $
                                        publishBuiltUnits cas storeCompDir stillMissing
                                let metrics =
                                        emptyMetrics
                                            { smPlanMs = planMs
                                            , smUnpinnedRetry = unpinnedRetry
                                            , smCasHydrateMs = hydMs
                                            , smCasL1Hits = l1Hits
                                            , smCasL2Hits = l2Hits
                                            , smCasMisses = length stillMissing
                                            , smCabalBuildMs = buildMs
                                            }
                                pure (HydrateResult (Just storeCompDir) (Just plan) metrics)

runDryRunWithFallback :: SessionConfig -> (Text -> IO ()) -> IO (Bool, Bool)
runDryRunWithFallback cfg onLog = do
    onLog "Resolving dependencies..."
    r@(ok, _) <- runDryRunUnpinnedFallback cfg onLog
    if not ok
        then pure r
        else do
            let planPath = scProjectDir cfg </> "dist-newstyle" </> "cache" </> "plan.json"
            needed <- setupClosurePackages planPath
            grew <- recordSetupVanilla (scProjectDir cfg) needed
            if not grew
                then pure r
                else do
                    onLog
                        "A Custom Setup.hs needs static libraries; re-planning its setup-depends with vanilla builds..."
                    ok2 <- runCabalDryRun cfg
                    pure (ok2, snd r)

{- | Names of the non-GHC-bundled packages a Custom @Setup.hs@ links against,
transitively. These must keep vanilla objects even under the dynamic-only
policy. Empty when the plan cannot be read.
-}
setupClosurePackages :: FilePath -> IO [Text]
setupClosurePackages path = do
    eVal <- eitherDecodeFileStrict' path
    pure $ case eVal of
        Right (Object root)
            | Just (Array arr) <- KM.lookup (Key.fromString "install-plan") root ->
                let objs = [o | Object o <- toList arr]
                    units =
                        Map.fromList
                            [ (field "id" o, (o, allDeps o))
                            | o <- objs
                            , not (T.null (field "id" o))
                            ]
                    roots = concatMap setupDeps objs
                    reach = closure units Set.empty roots
                 in Set.toList . Set.fromList $
                        [ field "pkg-name" o
                        | uid <- Set.toList reach
                        , Just (o, _) <- [Map.lookup uid units]
                        , field "type" o == "configured"
                        ]
        _ -> []
  where
    field k m = case KM.lookup (Key.fromString k) m of
        Just (String t) -> t
        _ -> ""
    textArray k m = case KM.lookup (Key.fromString k) m of
        Just (Array a) -> [t | String t <- toList a]
        _ -> []
    components o = case KM.lookup (Key.fromString "components") o of
        Just (Object cs) -> KM.toList cs
        _ -> []
    setupDeps o =
        concat
            [ textArray "depends" c | (k, Object c) <- components o, Key.toString k == "setup"
            ]
    allDeps o =
        textArray "depends" o
            <> concat
                [ textArray "depends" c | (k, Object c) <- components o, Key.toString k /= "setup"
                ]
    closure units = go
      where
        go seen [] = seen
        go seen (x : xs)
            | Set.member x seen = go seen xs
            | otherwise = go (Set.insert x seen) (maybe [] snd (Map.lookup x units) <> xs)

runDryRunUnpinnedFallback :: SessionConfig -> (Text -> IO ()) -> IO (Bool, Bool)
runDryRunUnpinnedFallback cfg onLog = do
    ok1 <- runCabalDryRun cfg
    if ok1
        then pure (True, False)
        else do
            stripped <- stripIndexStateFromProject (scProjectDir cfg)
            if not stripped
                then pure (False, False)
                else do
                    onLog
                        "Pinned index-state could not satisfy constraints; retrying with latest Hackage index..."
                    ok2 <- runCabalDryRun cfg
                    pure (ok2, True)

runCabalDryRun :: SessionConfig -> IO Bool
runCabalDryRun cfg = do
    mGhc <- lookupEnv "GHC"
    let storeArgs = maybe [] (\d -> ["--store-dir=" ++ d]) (scCabalStoreDir cfg)
        compilerArgs = maybe [] (\g -> ["--with-compiler=" ++ g]) mGhc
        args =
            storeArgs
                ++ [ "build"
                   , "--dry-run"
                   , "exe:main"
                   , "--project-dir=" ++ scProjectDir cfg
                   , "--builddir=" ++ scProjectDir cfg </> "dist-newstyle"
                   ]
                ++ compilerArgs
    r <-
        try (readProcessWithExitCode "cabal" args "") ::
            IO (Either IOException (ExitCode, String, String))
    pure $ case r of
        Right (ExitSuccess, _, _) -> True
        _ -> False

runBuildOnlyDeps :: SessionConfig -> (Text -> IO ()) -> IO Bool
runBuildOnlyDeps cfg onLog = do
    mGhc <- lookupEnv "GHC"
    let storeArgs = maybe [] (\d -> ["--store-dir=" ++ d]) (scCabalStoreDir cfg)
        compilerArgs = maybe [] (\g -> ["--with-compiler=" ++ g]) mGhc
        args =
            storeArgs
                ++ [ "build"
                   , "--only-dependencies"
                   , "exe:main"
                   , "--project-dir=" ++ scProjectDir cfg
                   , "--builddir=" ++ scProjectDir cfg </> "dist-newstyle"
                   , "-v1"
                   ]
                ++ compilerArgs
    r <-
        try (runStreamingProcess "cabal" args onLog) ::
            IO (Either IOException ExitCode)
    pure $ case r of
        Right ExitSuccess -> True
        _ -> False

resolveStoreBase :: SessionConfig -> IO FilePath
resolveStoreBase cfg = case scCabalStoreDir cfg of
    Just d -> pure d
    Nothing -> do
        r <-
            try (readProcessWithExitCode "cabal" ["path", "-z", "--store-dir"] "") ::
                IO (Either SomeException (ExitCode, String, String))
        case r of
            Right (ExitSuccess, out, _)
                | p <- T.unpack (T.strip (T.pack out)), not (null p) -> pure p
            _ -> do
                mCabal <- lookupEnv "CABAL_DIR"
                case mCabal of
                    Just c | not (null c) -> pure (c </> "store")
                    _ -> do
                        home <- fromMaybe "/root" <$> lookupEnv "HOME"
                        pure (home </> ".cabal" </> "store")

{- | Locate @<storeBase>/<compilerId>*@ (e.g. @ghc-9.12.2-cd4b@). If the target
store is brand-new/empty, mirror the matching subdir name from the default
Cabal store if present, else fall back to @<storeBase>/<compilerId>@.
-}
discoverStoreCompilerDir :: FilePath -> String -> IO (Maybe FilePath)
discoverStoreCompilerDir storeBase compilerId = do
    found <- findCompilerSubdir storeBase compilerId
    case found of
        Just d -> pure (Just d)
        Nothing -> do
            defHome <- fromMaybe "/root" <$> lookupEnv "HOME"
            mDef <- findCompilerSubdir (defHome </> ".cabal" </> "store") compilerId
            let subName = maybe compilerId takeFileName mDef
                target = storeBase </> subName
            createDirectoryIfMissing True (target </> "package.db")
            pure (Just target)

findCompilerSubdir :: FilePath -> String -> IO (Maybe FilePath)
findCompilerSubdir base compilerId = do
    exists <- doesDirectoryExist base
    if not exists
        then pure Nothing
        else do
            entries <- listDirectory base
            let matches = filter (\e -> e == compilerId || (compilerId ++ "-") `isPrefixOf` e) entries
            pure $ case matches of
                (m : _) -> Just (base </> m)
                [] -> Nothing

filterMissingUnits :: FilePath -> [String] -> IO [String]
filterMissingUnits pkgDb uids =
    fmap catMaybes . forM uids $ \uid -> do
        exists <- doesFileExist (pkgDb </> uid <.> "conf")
        pure (if exists then Nothing else Just uid)

casObjectRelPath :: String -> String -> FilePath
casObjectRelPath compSubdir uid =
    "v1" </> (arch ++ "-" ++ os) </> compSubdir </> (uid <.> "tar.gz")

data UnitHit = HitL1 | HitL2 | Miss
    deriving (Eq)

hydrateUnits ::
    CasConfig ->
    FilePath ->
    [String] ->
    (Text -> IO ()) ->
    IO (Int, Int, [String])
hydrateUnits _ _ [] _ = pure (0, 0, [])
hydrateUnits cas storeCompDir missing onLog = do
    let compSubdir = takeFileName storeCompDir
        l1Dirs = catMaybes [ccWriteDir cas] ++ ccReadOnlyDirs cas
    mMgr <- case ccRemoteUrl cas of
        Just _ -> Just <$> newTlsManager
        Nothing -> pure Nothing
    sem <- newQSem 8
    results <-
        mapConcurrentlyBounded sem (tryHydrateOne l1Dirs mMgr compSubdir) missing
    let l1Count = length [() | (_, HitL1) <- results]
        l2Count = length [() | (_, HitL2) <- results]
        misses = [uid | (uid, Miss) <- results]
    when (l1Count + l2Count > 0) $
        onLog $
            T.pack $
                "Hydrated "
                    ++ show (l1Count + l2Count)
                    ++ " prebuilt packages from CAS (L1="
                    ++ show l1Count
                    ++ ", S3="
                    ++ show l2Count
                    ++ ", to build="
                    ++ show (length misses)
                    ++ ")"
    pure (l1Count, l2Count, misses)
  where
    tryHydrateOne l1Dirs mMgr compSubdir uid = do
        let rel = casObjectRelPath compSubdir uid
        l1Hit <- tryL1 l1Dirs rel
        case l1Hit of
            Just path -> do
                ok <- unpackStoreUnit path storeCompDir uid
                pure (uid, if ok then HitL1 else Miss)
            Nothing -> case (ccRemoteUrl cas, mMgr) of
                (Just baseUrl, Just mgr) -> do
                    ok <- fetchAndUnpackL2 mgr baseUrl rel (ccWriteDir cas) storeCompDir uid
                    pure (uid, if ok then HitL2 else Miss)
                _ -> pure (uid, Miss)

    tryL1 [] _ = pure Nothing
    tryL1 (d : ds) rel = do
        let p = d </> rel
        ex <- doesFileExist p
        if ex then pure (Just p) else tryL1 ds rel

fetchAndUnpackL2 ::
    Manager ->
    String ->
    FilePath ->
    Maybe FilePath ->
    FilePath ->
    String ->
    IO Bool
fetchAndUnpackL2 mgr baseUrl rel mWriteDir storeCompDir uid = do
    let url = baseUrl ++ "/" ++ rel
        shaUrl = url ++ ".sha256"
    eBody <- httpGetBytes mgr url
    case eBody of
        Nothing -> pure False
        Just body -> do
            -- If a .sha256 sidecar exists, require an exact SHA-256 match.
            eSha <- httpGetBytes mgr shaUrl
            let shaOk = case eSha of
                    Nothing -> True
                    Just expected ->
                        T.strip (TE.decodeUtf8With (\_ _ -> Just '?') (LBS.toStrict expected))
                            == sha256Hex (LBS.toStrict body)
            if not shaOk
                then pure False
                else do
                    -- Promote into writable L1 if configured, else unpack from temp file.
                    case mWriteDir of
                        Just wDir -> do
                            let dest = wDir </> rel
                            createDirectoryIfMissing True (takeDirectory dest)
                            pid <- getProcessID
                            let tmp = dest ++ ".tmp-" ++ show pid
                            LBS.writeFile tmp body
                            renameFile tmp dest
                            unpackStoreUnit dest storeCompDir uid
                        Nothing -> do
                            pid <- getProcessID
                            let tmp = storeCompDir </> (".cas-dl-" ++ show pid ++ "-" ++ uid <.> "tar.gz")
                            LBS.writeFile tmp body
                            ok <- unpackStoreUnit tmp storeCompDir uid
                            void (try (removeFile tmp) :: IO (Either SomeException ()))
                            pure ok

httpGetBytes :: Manager -> String -> IO (Maybe LBS.ByteString)
httpGetBytes mgr url = do
    r <- try $ do
        req0 <- parseRequest url
        let req = req0{responseTimeout = responseTimeoutMicro 30000000}
        resp <- httpLbs req mgr
        pure $
            if statusCode (responseStatus resp) == 200
                then Just (responseBody resp)
                else Nothing
    pure (either (\(_ :: SomeException) -> Nothing) id r)

publishBuiltUnits :: CasConfig -> FilePath -> [String] -> IO ()
publishBuiltUnits cas storeCompDir uids =
    case ccWriteDir cas of
        Nothing -> pure ()
        Just wDir -> do
            let compSubdir = takeFileName storeCompDir
            forM_ uids $ \uid -> do
                let rel = casObjectRelPath compSubdir uid
                    dest = wDir </> rel
                exists <- doesFileExist dest
                unless exists $ do
                    ok <- packStoreUnit storeCompDir uid dest
                    when ok $ do
                        raw <- BS.readFile dest
                        let digest = sha256Hex raw
                            shaDest = dest ++ ".sha256"
                        BS.writeFile shaDest (TE.encodeUtf8 digest)
                        case ccS3WriteUri cas of
                            Nothing -> pure ()
                            Just s3Base -> do
                                let s3Obj = s3Base ++ "/" ++ rel
                                void
                                    ( try
                                        ( readProcessWithExitCode
                                            "aws"
                                            ["s3", "cp", "--only-show-errors", dest, s3Obj]
                                            ""
                                        ) ::
                                        IO (Either SomeException (ExitCode, String, String))
                                    )
                                void
                                    ( try
                                        ( readProcessWithExitCode
                                            "aws"
                                            ["s3", "cp", "--only-show-errors", shaDest, s3Obj ++ ".sha256"]
                                            ""
                                        ) ::
                                        IO (Either SomeException (ExitCode, String, String))
                                    )

{- | Pack @<storeCompDir>/<uid>@ and @package.db/<uid>.conf@ (with paths
rewritten to @${pkgroot}@) into a gzipped tarball via atomic rename.
-}
packStoreUnit :: FilePath -> String -> FilePath -> IO Bool
packStoreUnit storeCompDir uid destPath = do
    let unitDir = storeCompDir </> uid
        confPath = storeCompDir </> "package.db" </> (uid <.> "conf")
    hasDir <- doesDirectoryExist unitDir
    hasConf <- doesFileExist confPath
    if not (hasDir && hasConf)
        then pure False
        else do
            r <- try $ do
                createDirectoryIfMissing True (takeDirectory destPath)
                confBytes <- BS.readFile confPath
                let relocConf = rewriteConfToPkgroot storeCompDir confBytes
                dirEntries <- Tar.pack storeCompDir [uid]
                confTarPath <-
                    either
                        (fail . show)
                        pure
                        (TarEntry.toTarPath False ("package.db" </> (uid <.> "conf")))
                let confEntry = TarEntry.fileEntry confTarPath (LBS.fromStrict relocConf)
                    archive = GZip.compress (Tar.write (dirEntries ++ [confEntry]))
                pid <- getProcessID
                let tmpPath = destPath ++ ".tmp-" ++ show pid
                LBS.writeFile tmpPath archive
                renameFile tmpPath destPath
            pure (either (\(_ :: SomeException) -> False) (const True) r)

{- | Atomically unpack a CAS tarball into @storeCompDir@, staging the unit dir
into a temp directory first so concurrent readers never observe partial files.
-}
unpackStoreUnit :: FilePath -> FilePath -> String -> IO Bool
unpackStoreUnit archivePath storeCompDir uid = do
    r <- try $ do
        pid <- getProcessID
        let stage = storeCompDir </> (".cas-stage-" ++ show pid ++ "-" ++ uid)
            targetUnit = storeCompDir </> uid
            targetConf = storeCompDir </> "package.db" </> (uid <.> "conf")
        createDirectoryIfMissing True stage
        createDirectoryIfMissing True (storeCompDir </> "package.db")
        raw <- LBS.readFile archivePath
        Tar.unpack stage (Tar.read (GZip.decompress raw))
        let stagedUnit = stage </> uid
            stagedConf = stage </> "package.db" </> (uid <.> "conf")
        hasUnit <- doesDirectoryExist stagedUnit
        hasConf <- doesFileExist stagedConf
        unless (hasUnit && hasConf) (fail "incomplete CAS archive")
        alreadyThere <- doesDirectoryExist targetUnit
        unless alreadyThere $
            void
                (try (renameDirectory stagedUnit targetUnit) :: IO (Either SomeException ()))
        confExists <- doesFileExist targetConf
        unless confExists $ do
            let tmpConf = targetConf ++ ".tmp-" ++ show pid
            confBytes <- BS.readFile stagedConf
            BS.writeFile tmpConf confBytes
            renameFile tmpConf targetConf
        removeDirectoryRecursive stage
    pure (either (\(_ :: SomeException) -> False) (const True) r)

rewriteConfToPkgroot :: FilePath -> BS.ByteString -> BS.ByteString
rewriteConfToPkgroot storeCompDir bs =
    let needle = T.pack (dropTrailingSlash storeCompDir)
        txt = TE.decodeUtf8With (\_ _ -> Just '?') bs
     in TE.encodeUtf8 (T.replace needle "${pkgroot}" txt)

recachePackageDb :: FilePath -> IO ()
recachePackageDb pkgDb = do
    ghcPkg <- resolvedGhcPkgTarget
    void
        ( try (readProcessWithExitCode ghcPkg ["--package-db=" ++ pkgDb, "recache"] "") ::
            IO (Either SomeException (ExitCode, String, String))
        )

sha256Hex :: BS.ByteString -> Text
sha256Hex bs = T.pack (show (hash bs :: Digest SHA256))

parsePlanFile :: FilePath -> IO (Either String CasPlan)
parsePlanFile path = do
    eVal <- eitherDecodeFileStrict' path
    pure $ case eVal of
        Left err -> Left err
        Right (Object root) ->
            let compId = lookupText "compiler-id" root
                osName = lookupText "os" root
                archName = lookupText "arch" root
                planObjs = case KM.lookup (Key.fromString "install-plan") root of
                    Just (Array arr) -> toList arr
                    _ -> []
                unitMap =
                    Map.fromList
                        [ (cuId u, (u, deps))
                        | v <- planObjs
                        , Just (u, deps) <- [parseUnitWithDeps v]
                        ]
                directDeps = extractExeDeps planObjs
                reachableIds = transitiveClosure unitMap directDeps
                globals =
                    [ u
                    | uid <- Set.toList reachableIds
                    , Just (u, _) <- [Map.lookup uid unitMap]
                    , cuStyle u == "global"
                    , cuType u /= "pre-existing"
                    ]
                hasLocals = not (null localUnits)
                localUnits = [uid | (uid, d) <- localEntries, not (null d)]
                localDirs = Set.toAscList (Set.fromList (map snd localEntries))
                localEntries =
                    [ (lookupText "id" o, dir)
                    | Object o <- planObjs
                    , isLocalLib (Object o)
                    , let dir = localSrcDir o
                    ]
             in Right
                    CasPlan
                        { cpCompilerId = compId
                        , cpOs = osName
                        , cpArch = archName
                        , cpGlobalUnits = globals
                        , cpHasLocalLibs = hasLocals
                        , cpLocalLibDirs = localDirs
                        , cpLocalLibUnits = localUnits
                        , cpDirectExeDeps = directDeps
                        }
        Right _ -> Left "plan.json root is not an object"
  where
    lookupText k m = case KM.lookup (Key.fromString k) m of
        Just (String t) -> t
        _ -> ""
    parseUnitWithDeps (Object o) =
        let uid = lookupText "id" o
            pkg = lookupText "pkg-name" o
            sty = lookupText "style" o
            typ = lookupText "type" o
            deps = textArray "depends" o
         in if T.null uid then Nothing else Just (CasUnit uid pkg sty typ, deps)
    parseUnitWithDeps _ = Nothing
    transitiveClosure uMap = go Set.empty
      where
        go seen [] = seen
        go seen (x : xs)
            | Set.member x seen = go seen xs
            | otherwise =
                let nextDeps = maybe [] snd (Map.lookup x uMap)
                 in go (Set.insert x seen) (nextDeps ++ xs)
    isLocalLib (Object o) =
        lookupText "style" o == "local"
            && lookupText "pkg-name" o /= "sabela-repl"
    isLocalLib _ = False
    localSrcDir o = case KM.lookup (Key.fromString "pkg-src") o of
        Just (Object src)
            | lookupText "type" src == "local" -> T.unpack (lookupText "path" src)
        _ -> ""
    extractExeDeps objs =
        concat
            [ extractMainDeps o
            | Object o <- objs
            , lookupText "pkg-name" o == "sabela-repl"
            ]
    extractMainDeps o =
        case KM.lookup (Key.fromString "components") o of
            Just (Object comps) ->
                case KM.lookup (Key.fromString "exe:main") comps of
                    Just (Object mainObj) -> textArray "depends" mainObj
                    _ -> []
            _ -> textArray "depends" o
    textArray k m = case KM.lookup (Key.fromString k) m of
        Just (Array arr) -> [t | String t <- toList arr]
        _ -> []

mapConcurrentlyBounded :: QSem -> (a -> IO b) -> [a] -> IO [b]
mapConcurrentlyBounded sem f xs = do
    mvars <- forM xs $ \x -> do
        mv <- newEmptyMVar
        void . forkIO $
            bracket_ (waitQSem sem) (signalQSem sem) $ do
                res <- f x
                putMVar mv res
        pure mv
    mapM takeMVar mvars

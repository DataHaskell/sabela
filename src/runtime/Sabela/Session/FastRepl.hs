{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Buck2-style direct @ghc --interactive@ launcher backed by @plan.json@.
Spawns GHCi directly (~150ms) across both Cabal store units and built local
library overlays, falling back cleanly to @cabal repl@ on any source drift.
-}
module Sabela.Session.FastRepl (
    FastReplCache (..),
    tryCachedDirectSpec,
    buildDirectSpecFromPlan,
    invalidateFastReplCache,
    directGhciArgs,
    directGhciArgsWithDbs,
    localOverlayDigest,
) where

import Control.Exception (SomeException, try)
import Control.Monad (forM, void)
import Data.Aeson (
    FromJSON (..),
    ToJSON (..),
    eitherDecodeFileStrict',
    encodeFile,
    object,
    withObject,
    (.!=),
    (.:),
    (.:?),
    (.=),
 )
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Sabela.Session (SessionConfig (..))
import Sabela.Session.GhcProbe (resolvedGhcTarget, resolvedGhcVersion)
import Sabela.Session.Proc (sessionProcessSpec)
import Sabela.Session.Process.Invocation (resolveGhciCaps, rtsGhcOptions)
import Sabela.Session.StoreCas (CasPlan (..), sha256Hex)
import System.Directory (
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    getFileSize,
    getModificationTime,
    listDirectory,
    removeFile,
 )
import System.Environment (lookupEnv)
import System.FilePath (takeExtension, (<.>), (</>))
import System.IO (readFile')
import System.Process (CreateProcess, proc)

data FastReplCache = FastReplCache
    { frcProjectSha :: !Text
    , frcCabalSha :: !Text
    , frcGhcVersion :: !Text
    , frcPackageDbs :: ![FilePath]
    , frcDirectUnitIds :: ![Text]
    , frcLocalDirs :: ![FilePath]
    , frcLocalDigest :: !Text
    , frcLocalUnits :: ![Text]
    }
    deriving (Eq, Show)

instance ToJSON FastReplCache where
    toJSON c =
        object
            [ "projectSha" .= frcProjectSha c
            , "cabalSha" .= frcCabalSha c
            , "ghcVersion" .= frcGhcVersion c
            , "packageDbs" .= frcPackageDbs c
            , "directUnitIds" .= frcDirectUnitIds c
            , "localDirs" .= frcLocalDirs c
            , "localDigest" .= frcLocalDigest c
            , "localUnits" .= frcLocalUnits c
            ]

instance FromJSON FastReplCache where
    parseJSON = withObject "FastReplCache" $ \o -> do
        mDbs <- o .:? "packageDbs"
        mSingle <- o .:? "packageDb"
        let dbs = fromMaybe (maybe [] pure mSingle) mDbs
        FastReplCache
            <$> o .: "projectSha"
            <*> o .: "cabalSha"
            <*> o .: "ghcVersion"
            <*> pure dbs
            <*> o .: "directUnitIds"
            <*> o .:? "localDirs" .!= []
            <*> o .:? "localDigest" .!= ""
            <*> o .:? "localUnits" .!= []

cacheFile :: FilePath -> FilePath
cacheFile projDir = projDir </> "fast-repl.json"

fastReplEnabled :: IO Bool
fastReplEnabled = do
    m <- lookupEnv "SABELA_FAST_REPL"
    pure (fmap (map toLower) m `notElem` [Just "0", Just "false", Just "off"])

invalidateFastReplCache :: FilePath -> IO ()
invalidateFastReplCache projDir =
    void (try (removeFile (cacheFile projDir)) :: IO (Either SomeException ()))

{- | Fast-path check before invoking @cabal build --dry-run@: verifies project
files, GHC version, package DB caches, and any local overlay source digests.
-}
tryCachedDirectSpec :: SessionConfig -> IO (Maybe CreateProcess)
tryCachedDirectSpec cfg = do
    enabled <- fastReplEnabled
    let projDir = scProjectDir cfg
        cPath = cacheFile projDir
    exists <- if enabled then doesFileExist cPath else pure False
    if not exists
        then pure Nothing
        else
            either (const (pure Nothing)) (verifyAndBuild cfg projDir)
                =<< eitherDecodeFileStrict' cPath

verifyAndBuild ::
    SessionConfig -> FilePath -> FastReplCache -> IO (Maybe CreateProcess)
verifyAndBuild cfg projDir cache = do
    mShas <- currentProjectShas projDir
    ghcVer <- resolvedGhcVersion
    case mShas of
        Just (pSha, cSha)
            | pSha == frcProjectSha cache
            , cSha == frcCabalSha cache
            , ghcVer == frcGhcVersion cache
            , not (null (frcPackageDbs cache)) -> do
                dbsOk <- and <$> mapM verifyPackageDb (frcPackageDbs cache)
                localsOk <- verifyLocalOverlays projDir ghcVer cache
                if dbsOk && localsOk
                    then Just <$> mkDirectSpec cfg (frcPackageDbs cache) (frcDirectUnitIds cache)
                    else pure Nothing
        _ -> pure Nothing

verifyLocalOverlays :: FilePath -> Text -> FastReplCache -> IO Bool
verifyLocalOverlays _ _ cache
    | null (frcLocalDirs cache) && null (frcLocalUnits cache) = pure True
verifyLocalOverlays projDir ghcVer cache = do
    let inplaceDb = inplacePackageDb projDir ghcVer
    confsOk <- hasLocalConfs inplaceDb (frcLocalUnits cache)
    if not confsOk
        then pure False
        else (== frcLocalDigest cache) <$> localOverlayDigest (frcLocalDirs cache)

hasLocalConfs :: FilePath -> [Text] -> IO Bool
hasLocalConfs inplaceDb units =
    and <$> mapM (\u -> doesFileExist (inplaceDb </> T.unpack u <.> "conf")) units

{- | Persist @fast-repl.json@ after @StoreCas.prepareProjectDeps@ has ensured
store and local overlay units are built, and return a direct @CreateProcess@.
-}
buildDirectSpecFromPlan ::
    SessionConfig -> FilePath -> CasPlan -> IO (Maybe CreateProcess)
buildDirectSpecFromPlan cfg storeCompDir plan = do
    enabled <- fastReplEnabled
    if not enabled || null (cpDirectExeDeps plan)
        then pure Nothing
        else do
            let projDir = scProjectDir cfg
                storeDb = storeCompDir </> "package.db"
            ghcVer <- resolvedGhcVersion
            let inplaceDb = inplacePackageDb projDir ghcVer
                pkgDbs = if cpHasLocalLibs plan then [storeDb, inplaceDb] else [storeDb]
            dbsOk <- and <$> mapM verifyPackageDb pkgDbs
            confsOk <- hasLocalConfs inplaceDb (cpLocalLibUnits plan)
            mShas <- currentProjectShas projDir
            case (dbsOk && confsOk, mShas) of
                (True, Just (pSha, cSha)) -> do
                    locDig <- localOverlayDigest (cpLocalLibDirs plan)
                    let cache =
                            FastReplCache
                                { frcProjectSha = pSha
                                , frcCabalSha = cSha
                                , frcGhcVersion = ghcVer
                                , frcPackageDbs = pkgDbs
                                , frcDirectUnitIds = cpDirectExeDeps plan
                                , frcLocalDirs = cpLocalLibDirs plan
                                , frcLocalDigest = locDig
                                , frcLocalUnits = cpLocalLibUnits plan
                                }
                    void
                        (try (encodeFile (cacheFile projDir) cache) :: IO (Either SomeException ()))
                    Just <$> mkDirectSpec cfg pkgDbs (cpDirectExeDeps plan)
                _ -> pure Nothing

inplacePackageDb :: FilePath -> Text -> FilePath
inplacePackageDb projDir ghcVer =
    projDir </> "dist-newstyle" </> "packagedb" </> ("ghc-" ++ T.unpack ghcVer)

verifyPackageDb :: FilePath -> IO Bool
verifyPackageDb pkgDb = doesFileExist (pkgDb </> "package.cache")

{- | Fast source tree digest over local library directories (path, size, mtime)
so untouched overlays hit @fast-repl.json@ while any edit triggers a rebuild.
-}
localOverlayDigest :: [FilePath] -> IO Text
localOverlayDigest [] = pure ""
localOverlayDigest dirs = do
    trees <- forM (sort dirs) $ \d -> do
        files <- walkSourceFiles d ""
        pure (T.pack d <> "\n" <> T.unlines files)
    pure (sha256Hex (TE.encodeUtf8 (T.unlines trees)))

walkSourceFiles :: FilePath -> FilePath -> IO [Text]
walkSourceFiles root rel = do
    names <-
        either (\(_ :: SomeException) -> []) id <$> try (listDirectory (root </> rel))
    fmap concat . forM (sort names) $ \n -> do
        let relPath = if null rel then n else rel </> n
            full = root </> relPath
        isDir <- doesDirectoryExist full
        if isDir
            then
                if n `elem` skippedDirs || take 1 n == "."
                    then pure []
                    else walkSourceFiles root relPath
            else
                if takeExtension n `elem` sourceExts
                    then
                        (\sz mt -> [T.pack (relPath <> " " <> show sz <> " " <> show mt)])
                            <$> getFileSize full
                            <*> getModificationTime full
                    else pure []
  where
    skippedDirs = ["dist-newstyle", "dist", "ghci-objs", "node_modules", "_build"]
    sourceExts = [".hs", ".lhs", ".hsc", ".hs-boot", ".cabal", ".c", ".h", ".x", ".y", ".chs"]

currentProjectShas :: FilePath -> IO (Maybe (Text, Text))
currentProjectShas projDir = do
    r <- try $ do
        pBytes <- BS.readFile (projDir </> "cabal.project")
        cBytes <- BS.readFile (projDir </> "sabela-repl.cabal")
        pure (sha256Hex pBytes, sha256Hex cBytes)
    pure (either (\(_ :: SomeException) -> Nothing) Just r)

mkDirectSpec :: SessionConfig -> [FilePath] -> [Text] -> IO CreateProcess
mkDirectSpec cfg pkgDbs unitIds = do
    ghc <- resolvedGhcTarget
    mHeap <- lookupEnv "SABELA_GHCI_MAXHEAP"
    caps <- resolveGhciCaps
    (exts, opts) <-
        parseCabalExtensionsAndOpts (scProjectDir cfg </> "sabela-repl.cabal")
    createDirectoryIfMissing True (scProjectDir cfg </> "ghci-objs")
    let args = directGhciArgsWithDbs cfg pkgDbs unitIds exts opts (rtsGhcOptions caps mHeap)
    pure (sessionProcessSpec (Just (scWorkDir cfg)) (proc ghc args))

directGhciArgs ::
    SessionConfig ->
    FilePath ->
    [Text] ->
    [String] ->
    [String] ->
    String ->
    [String]
directGhciArgs cfg pkgDb = directGhciArgsWithDbs cfg [pkgDb]

directGhciArgsWithDbs ::
    SessionConfig ->
    [FilePath] ->
    [Text] ->
    [String] ->
    [String] ->
    String ->
    [String]
directGhciArgsWithDbs cfg pkgDbs unitIds exts extraOpts rtsOpts =
    ["--interactive", "-v0", "-j4", "-hide-all-packages"]
        ++ concatMap (\db -> ["-package-db", db]) pkgDbs
        ++ concatMap (\u -> ["-package-id", T.unpack u]) unitIds
        ++ ["-odir", objDir, "-hidir", objDir]
        ++ ["-fdiagnostics-as-json" | scJsonDiagnostics cfg]
        ++ map ("-X" ++) exts
        ++ extraOpts
        ++ words rtsOpts
  where
    objDir = scProjectDir cfg </> "ghci-objs"

parseCabalExtensionsAndOpts :: FilePath -> IO ([String], [String])
parseCabalExtensionsAndOpts path = do
    r <- try (readFile' path) :: IO (Either SomeException String)
    pure (either (const ([], [])) (extract . lines) r)
  where
    extract ls =
        ( concatMap
            (parseCommaList . dropField "default-extensions:")
            (filter (hasField "default-extensions:") ls)
        , concatMap
            (words . dropField "ghc-options:")
            (filter (hasField "ghc-options:") ls)
        )
    hasField p line = p `T.isPrefixOf` T.stripStart (T.pack line)
    dropField p line = T.unpack (T.strip (T.drop (T.length p) (T.stripStart (T.pack line))))
    parseCommaList s = filter (not . null) (map (T.unpack . T.strip) (T.splitOn "," (T.pack s)))

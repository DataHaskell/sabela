{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Buck2-style direct @ghc --interactive@ launcher backed by @plan.json@.
When a notebook has no local library overlays and every dependency unit is
already present in the local Cabal store, bypasses @cabal repl@ (~2.5s) and
spawns GHCi directly (~200ms), falling back cleanly to @cabal repl@ on any miss.
-}
module Sabela.Session.FastRepl (
    FastReplCache (..),
    tryCachedDirectSpec,
    buildDirectSpecFromPlan,
    invalidateFastReplCache,
    directGhciArgs,
) where

import Control.Exception (SomeException, try)
import Control.Monad (void)
import Data.Aeson (
    FromJSON (..),
    ToJSON (..),
    eitherDecodeFileStrict',
    encodeFile,
    object,
    withObject,
    (.:),
    (.=),
 )
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import Sabela.Session (SessionConfig (..))
import Sabela.Session.GhcProbe (resolvedGhcTarget, resolvedGhcVersion)
import Sabela.Session.Proc (sessionProcessSpec)
import Sabela.Session.Process.Invocation (resolveGhciCaps, rtsGhcOptions)
import Sabela.Session.StoreCas (CasPlan (..), sha256Hex)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (readFile')
import System.Process (CreateProcess, proc)

data FastReplCache = FastReplCache
    { frcProjectSha :: !Text
    , frcCabalSha :: !Text
    , frcGhcVersion :: !Text
    , frcPackageDb :: !FilePath
    , frcDirectUnitIds :: ![Text]
    }
    deriving (Eq, Show)

instance ToJSON FastReplCache where
    toJSON c =
        object
            [ "projectSha" .= frcProjectSha c
            , "cabalSha" .= frcCabalSha c
            , "ghcVersion" .= frcGhcVersion c
            , "packageDb" .= frcPackageDb c
            , "directUnitIds" .= frcDirectUnitIds c
            ]

instance FromJSON FastReplCache where
    parseJSON = withObject "FastReplCache" $ \o ->
        FastReplCache
            <$> o .: "projectSha"
            <*> o .: "cabalSha"
            <*> o .: "ghcVersion"
            <*> o .: "packageDb"
            <*> o .: "directUnitIds"

cacheFile :: FilePath -> FilePath
cacheFile projDir = projDir </> "fast-repl.json"

fastReplEnabled :: IO Bool
fastReplEnabled = do
    m <- lookupEnv "SABELA_FAST_REPL"
    pure $ case fmap (map toLower) m of
        Just "0" -> False
        Just "false" -> False
        Just "off" -> False
        _ -> True

invalidateFastReplCache :: FilePath -> IO ()
invalidateFastReplCache projDir =
    void (try (removeFile (cacheFile projDir)) :: IO (Either SomeException ()))

{- | Fast-path check before even invoking @cabal build --dry-run@: if
@fast-repl.json@ matches the current @cabal.project@, @sabela-repl.cabal@, and
GHC version, and every non-boot unit is present in @package.db@, return a
ready-to-spawn direct @ghc --interactive@ 'CreateProcess'.
-}
tryCachedDirectSpec :: SessionConfig -> IO (Maybe CreateProcess)
tryCachedDirectSpec cfg = do
    enabled <- fastReplEnabled
    if not enabled
        then pure Nothing
        else do
            let projDir = scProjectDir cfg
                cPath = cacheFile projDir
            exists <- doesFileExist cPath
            if not exists
                then pure Nothing
                else do
                    eCache <- eitherDecodeFileStrict' cPath
                    case eCache of
                        Left _ -> pure Nothing
                        Right cache -> do
                            mShas <- currentProjectShas projDir
                            ghcVer <- resolvedGhcVersion
                            case mShas of
                                Just (pSha, cSha)
                                    | pSha == frcProjectSha cache
                                    , cSha == frcCabalSha cache
                                    , ghcVer == frcGhcVersion cache -> do
                                        ok <- verifyPackageDb (frcPackageDb cache)
                                        if ok
                                            then Just <$> mkDirectSpec cfg (frcPackageDb cache) (frcDirectUnitIds cache)
                                            else pure Nothing
                                _ -> pure Nothing

{- | After @StoreCas.prepareProjectDeps@ has resolved @plan.json@ and ensured
all global units are present in @storeCompDir@, persist @fast-repl.json@ and
return a direct @ghc --interactive@ 'CreateProcess' (unless local library
overlays exist).
-}
buildDirectSpecFromPlan ::
    SessionConfig ->
    FilePath ->
    CasPlan ->
    IO (Maybe CreateProcess)
buildDirectSpecFromPlan cfg storeCompDir plan = do
    enabled <- fastReplEnabled
    if not enabled || cpHasLocalLibs plan || null (cpDirectExeDeps plan)
        then pure Nothing
        else do
            let projDir = scProjectDir cfg
                pkgDb = storeCompDir </> "package.db"
            dbOk <- verifyPackageDb pkgDb
            mShas <- currentProjectShas projDir
            case (dbOk, mShas) of
                (True, Just (pSha, cSha)) -> do
                    ghcVer <- resolvedGhcVersion
                    let cache =
                            FastReplCache
                                { frcProjectSha = pSha
                                , frcCabalSha = cSha
                                , frcGhcVersion = ghcVer
                                , frcPackageDb = pkgDb
                                , frcDirectUnitIds = cpDirectExeDeps plan
                                }
                    void (try (encodeFile (cacheFile projDir) cache) :: IO (Either SomeException ()))
                    Just <$> mkDirectSpec cfg pkgDb (cpDirectExeDeps plan)
                _ -> pure Nothing

verifyPackageDb :: FilePath -> IO Bool
verifyPackageDb pkgDb = do
    hasCache <- doesFileExist (pkgDb </> "package.cache")
    pure hasCache

currentProjectShas :: FilePath -> IO (Maybe (Text, Text))
currentProjectShas projDir = do
    r <- try $ do
        pBytes <- BS.readFile (projDir </> "cabal.project")
        cBytes <- BS.readFile (projDir </> "sabela-repl.cabal")
        pure (sha256Hex pBytes, sha256Hex cBytes)
    pure (either (\(_ :: SomeException) -> Nothing) Just r)

mkDirectSpec :: SessionConfig -> FilePath -> [Text] -> IO CreateProcess
mkDirectSpec cfg pkgDb unitIds = do
    ghc <- resolvedGhcTarget
    mHeap <- lookupEnv "SABELA_GHCI_MAXHEAP"
    caps <- resolveGhciCaps
    (exts, opts) <- parseCabalExtensionsAndOpts (scProjectDir cfg </> "sabela-repl.cabal")
    let objDir = scProjectDir cfg </> "ghci-objs"
    createDirectoryIfMissing True objDir
    let args = directGhciArgs cfg pkgDb unitIds exts opts (rtsGhcOptions caps mHeap)
    pure (sessionProcessSpec (Just (scWorkDir cfg)) (proc ghc args))

directGhciArgs ::
    SessionConfig ->
    FilePath ->
    [Text] ->
    [String] ->
    [String] ->
    String ->
    [String]
directGhciArgs cfg pkgDb unitIds exts extraOpts rtsOpts =
    [ "--interactive"
    , "-v0"
    , "-hide-all-packages"
    , "-package-db"
    , pkgDb
    ]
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
    pure $ case r of
        Left _ -> ([], [])
        Right raw ->
            let ls = lines raw
                exts =
                    concatMap
                        (parseCommaList . dropField "default-extensions:")
                        (filter (hasField "default-extensions:") ls)
                opts =
                    concatMap
                        (words . dropField "ghc-options:")
                        (filter (hasField "ghc-options:") ls)
             in (exts, opts)
  where
    hasField prefix line =
        prefix `T.isPrefixOf` T.stripStart (T.pack line)
    dropField prefix line =
        T.unpack (T.strip (T.drop (T.length prefix) (T.stripStart (T.pack line))))
    parseCommaList s =
        filter (not . null) (map (T.unpack . T.strip) (T.splitOn "," (T.pack s)))

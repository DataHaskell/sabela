{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The on-disk half of the persistent cell cache.

One cache per workdir, content-addressed by cell key:

> <workdir>/.sabela/cache/v1/
>   CACHEDIR.TAG  .gitignore  lock
>   entries/<kk>/<key>/manifest.json, v0.parquet, v1.bin   (never modified)
>   staging/<key>.<pid>.<nonce>/  + .lock                  (being written)
>   hits/<key>                                             (mtime = last hit)
>   trash/                                                 (being deleted)

An entry is written into a staging directory and committed by renaming the
whole directory into place, so a reader sees a complete entry or none. The
manifest records each value file's size and SHA-256 and is signed with a key
only this user can read, so a cache copied in with a cloned project (or
planted in a shared one) is ignored rather than decoded: the decoders are not
hardened against hostile bytes. Anything that does not check out is moved to
the trash and the cell simply runs.
-}
module Sabela.Cache.Disk (
    CacheRoot,
    rootPath,
    openCacheRoot,
    SlotMeta (..),
    Manifest (..),
    slotFileName,
    lookupEntry,
    Staging (..),
    newStaging,
    abortStaging,
    commitEntry,
    touchHit,
    evictOver,
    sweep,
    clearEntries,
    defaultMaxBytes,
    discardEntry,
) where

import Control.Exception (SomeException, bracketOnError, try)
import Control.Monad (filterM, forM, forM_, unless, void, when)
import Crypto.Hash (Digest, SHA256 (..), hashFinalize, hashInitWith, hashUpdate)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict', encode)
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import Data.Word (Word64)
import GHC.Generics (Generic)
import GHC.IO.Handle.Lock (LockMode (..), hTryLock)
import System.Directory (
    XdgDirectory (..),
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    getFileSize,
    getModificationTime,
    getXdgDirectory,
    listDirectory,
    removeDirectory,
    removeDirectoryRecursive,
    removeFile,
    renameDirectory,
    renameFile,
 )
import System.FilePath (takeDirectory, takeExtension, (<.>), (</>))
import System.IO (
    Handle,
    IOMode (..),
    hClose,
    openFile,
    withBinaryFile,
    withFile,
 )
import System.IO.Error (catchIOError)
#if !defined(mingw32_HOST_OS)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
#endif

data CacheRoot = CacheRoot
    { rootPath :: FilePath
    , rootKey :: BS.ByteString
    }

-- | Format of the manifest and layout; bump to orphan every older entry.
formatVersion :: Int
formatVersion = 1

defaultMaxBytes :: Integer
defaultMaxBytes = 2 * 1024 * 1024 * 1024

data SlotMeta = SlotMeta
    { smSlot :: Text
    , smName :: Text
    , smCodec :: Text
    , smType :: Text
    , smSize :: Integer
    , smSha256 :: Text
    }
    deriving (Eq, Generic, Show)

instance ToJSON SlotMeta
instance FromJSON SlotMeta

data Manifest = Manifest
    { mFormat :: Int
    , mKey :: Text
    , mNotebook :: Text
    , mCellId :: Int
    , mSlots :: [SlotMeta]
    , mStdout :: Text
    , mRuntimeMs :: Int
    , mBytes :: Integer
    , mCreatedAt :: UTCTime
    , mHmac :: Text
    }
    deriving (Eq, Generic, Show)

instance ToJSON Manifest
instance FromJSON Manifest

slotFileName :: SlotMeta -> FilePath
slotFileName sm = T.unpack (smSlot sm) <.> T.unpack (smCodec sm)

{- | The cache under a workdir, created on first use with its marker files, and
the per-user signing key, created on first use under the XDG config dir.
-}
openCacheRoot :: FilePath -> IO CacheRoot
openCacheRoot workDir = do
    let root = workDir </> ".sabela" </> "cache" </> "v1"
    forM_ ["entries", "staging", "hits", "trash"] $ \d ->
        createDirectoryIfMissing True (root </> d)
    ownerOnly 0o700 root
    writeIfMissing (root </> ".gitignore") "*\n"
    writeIfMissing
        (root </> "CACHEDIR.TAG")
        ( BC.unlines
            [ "Signature: 8a477f597d28d172789f06886806bc55"
            , "# Sabela cell cache: safe to delete, rebuilt on demand."
            ]
        )
    CacheRoot root <$> signingKey

writeIfMissing :: FilePath -> BS.ByteString -> IO ()
writeIfMissing path body = do
    exists <- doesFileExist path
    unless exists (BS.writeFile path body)

signingKey :: IO BS.ByteString
signingKey = do
    dir <- getXdgDirectory XdgConfig "sabela"
    createDirectoryIfMissing True dir
    ownerOnly 0o700 dir
    let path = dir </> "cache.key"
    exists <- doesFileExist path
    existing <- if exists then BS.readFile path else pure BS.empty
    if BS.length existing >= 32
        then pure existing
        else do
            fresh <- getRandomBytes 32
            BS.writeFile path fresh
            ownerOnly 0o600 path
            pure fresh

ownerOnly :: Word64 -> FilePath -> IO ()
#if !defined(mingw32_HOST_OS)
ownerOnly mode path = setFileMode path (fromIntegral mode) `catchIOError` const (pure ())
#else
ownerOnly _ _ = pure ()
#endif

entryDir :: CacheRoot -> Text -> FilePath
entryDir root key =
    rootPath root </> "entries" </> T.unpack (T.take 2 key) </> T.unpack key

-- Signing ---------------------------------------------------------------------

signature :: CacheRoot -> Manifest -> Text
signature root m =
    let body = BL.toStrict (encode m{mHmac = ""})
        mac = hmac (rootKey root) body :: HMAC SHA256
     in T.pack (show (hmacGetDigest mac))

signed :: CacheRoot -> Manifest -> Manifest
signed root m = m{mHmac = signature root m}

verified :: CacheRoot -> Manifest -> Bool
verified root m =
    BA.constEq
        (BC.pack (T.unpack (mHmac m)))
        (BC.pack (T.unpack (signature root m)))

-- Reading ---------------------------------------------------------------------

{- | The committed entry for a key, checked end to end: signature, key, format,
and every value file's size and digest. A failed check discards the entry, so
a bad entry is reported once and then simply missing.
-}
lookupEntry :: CacheRoot -> Text -> IO (Either Text (FilePath, Manifest))
lookupEntry root key = do
    let dir = entryDir root key
    present <- doesFileExist (dir </> "manifest.json")
    if not present
        then pure (Left "no entry")
        else do
            checked <- try (check dir)
            case checked of
                Right (Right m) -> pure (Right (dir, m))
                Right (Left why) -> discardEntry root key >> pure (Left why)
                Left (e :: SomeException) ->
                    discardEntry root key >> pure (Left (T.pack (show e)))
  where
    check dir = do
        raw <- BS.readFile (dir </> "manifest.json")
        case eitherDecodeStrict' raw of
            Left err -> pure (Left ("unreadable manifest: " <> T.pack err))
            Right m
                | mFormat m /= formatVersion -> pure (Left "older cache format")
                | mKey m /= key -> pure (Left "manifest is for another key")
                | not (verified root m) -> pure (Left "manifest signature does not match")
                | otherwise -> do
                    bad <- filterM (fmap not . slotIntact dir) (mSlots m)
                    pure $ case bad of
                        [] -> Right m
                        (s : _) -> Left ("value file " <> smSlot s <> " is damaged")

slotIntact :: FilePath -> SlotMeta -> IO Bool
slotIntact dir sm = do
    let path = dir </> slotFileName sm
    exists <- doesFileExist path
    if not exists
        then pure False
        else do
            size <- getFileSize path
            if size /= smSize sm
                then pure False
                else (== smSha256 sm) <$> fileDigest path

fileDigest :: FilePath -> IO Text
fileDigest path = withBinaryFile path ReadMode $ \h ->
    let go !ctx = do
            chunk <- BS.hGetSome h (1024 * 1024)
            if BS.null chunk
                then pure (T.pack (show (hashFinalize ctx :: Digest SHA256)))
                else go (hashUpdate ctx chunk)
     in go (hashInitWith SHA256)

touchHit :: CacheRoot -> Text -> IO ()
touchHit root key =
    void
        ( try (BS.writeFile (rootPath root </> "hits" </> T.unpack key) "") ::
            IO (Either SomeException ())
        )

-- Writing ---------------------------------------------------------------------

data Staging = Staging
    { stDir :: FilePath
    , stKey :: Text
    , stLockPath :: FilePath
    , stLock :: Handle
    }

{- | A fresh, locked staging directory for one entry. The lock is held by this
server process for as long as the write is in flight, so 'sweep' can tell a
dead writer's leftovers from a live one's.
-}
newStaging :: CacheRoot -> Text -> IO Staging
newStaging root key = do
    pid <- processId
    nonce <- getRandomBytes 6 :: IO BS.ByteString
    let name = T.unpack key <> "." <> show pid <> "." <> hex nonce
        dir = rootPath root </> "staging" </> name
        lockPath = dir <.> "lock"
    bracketOnError (openFile lockPath ReadWriteMode) hClose $ \h -> do
        _ <- hTryLock h ExclusiveLock
        createDirectoryIfMissing True dir
        ownerOnly 0o700 dir
        pure (Staging dir key lockPath h)

abortStaging :: Staging -> IO ()
abortStaging st = do
    quietly (removeDirectoryRecursive (stDir st))
    quietly (hClose (stLock st))
    quietly (removeFile (stLockPath st))

{- | Seal what the kernel wrote: digest each value file, sign the manifest, write
it, and rename the staging directory into place. False if another writer
committed the same key first (its entry is equivalent) or the write failed.
-}
commitEntry :: CacheRoot -> Staging -> Manifest -> IO Bool
commitEntry root st m0 = do
    result <- try $ do
        slots <- forM (mSlots m0) $ \sm -> do
            let path = stDir st </> slotFileName sm
            size <- getFileSize path
            digest <- fileDigest path
            ownerOnly 0o600 path
            pure sm{smSize = size, smSha256 = digest}
        let m =
                signed
                    root
                    m0{mSlots = slots, mBytes = sum (map smSize slots), mFormat = formatVersion}
            manifestPath = stDir st </> "manifest.json"
        BL.writeFile (manifestPath <.> "tmp") (encode m)
        renameFile (manifestPath <.> "tmp") manifestPath
        let target = entryDir root (stKey st)
        taken <- doesDirectoryExist target
        if taken
            then pure False
            else do
                createDirectoryIfMissing
                    True
                    (rootPath root </> "entries" </> T.unpack (T.take 2 (stKey st)))
                renameDirectory (stDir st) target
                touchHit root (stKey st)
                pure True
    abortStaging st
    pure (either (\(_ :: SomeException) -> False) id result)

-- Housekeeping ----------------------------------------------------------------

-- | Move an entry out of the way; its files are deleted with the trash.
discardEntry :: CacheRoot -> Text -> IO ()
discardEntry root key = do
    let dir = entryDir root key
    exists <- doesDirectoryExist dir
    when exists $ do
        nonce <- getRandomBytes 6 :: IO BS.ByteString
        quietly
            ( renameDirectory
                dir
                (rootPath root </> "trash" </> (T.unpack key <> "." <> hex nonce))
            )
        -- Fails, harmlessly, while the shard still holds other entries.
        quietly (removeDirectory (takeDirectory dir))
    quietly (removeFile (rootPath root </> "hits" </> T.unpack key))

emptyTrash :: CacheRoot -> IO ()
emptyTrash root = do
    let trash = rootPath root </> "trash"
    names <- listDirectory trash `catchIOError` const (pure [])
    forM_ names $ \n -> quietly (removeDirectoryRecursive (trash </> n))

{- | Remove what dead writers left in staging (their lock can be taken), empty
shard directories, and the trash. Run once when the cache is first opened.
-}
sweep :: CacheRoot -> IO ()
sweep root = do
    let staging = rootPath root </> "staging"
    names <- listDirectory staging `catchIOError` const (pure [])
    forM_ [n | n <- names, takeExtension n == ".lock"] $ \lockName -> do
        let lockPath = staging </> lockName
        quietly . withFile lockPath ReadWriteMode $ \h -> do
            free <- hTryLock h ExclusiveLock
            when free $ do
                quietly (removeDirectoryRecursive (take (length lockPath - 5) lockPath))
                quietly (removeFile lockPath)
    shards <-
        listDirectory (rootPath root </> "entries") `catchIOError` const (pure [])
    forM_ shards $ \shard -> quietly (removeDirectory (rootPath root </> "entries" </> shard))
    emptyTrash root

-- | Every committed entry's manifest, unverified (for housekeeping only).
allManifests :: CacheRoot -> IO [(Text, Manifest)]
allManifests root = do
    let entries = rootPath root </> "entries"
    shards <- listDirectory entries `catchIOError` const (pure [])
    fmap concat . forM shards $ \shard -> do
        keys <- listDirectory (entries </> shard) `catchIOError` const (pure [])
        fmap concat . forM keys $ \k -> do
            r <- try (BS.readFile (entries </> shard </> k </> "manifest.json"))
            pure $ case r of
                Right raw | Right m <- eitherDecodeStrict' raw -> [(T.pack k, m)]
                Left (_ :: SomeException) -> []
                _ -> []

{- | Keep the cache under @maxBytes@ by discarding the least recently hit
entries. Skipped when another server holds the cache lock: it is doing the
same thing.
-}
evictOver :: CacheRoot -> Integer -> IO ()
evictOver root maxBytes =
    withFile (rootPath root </> "lock") ReadWriteMode $ \h -> do
        held <- hTryLock h ExclusiveLock
        when held $ do
            entries <- allManifests root
            when (sum (map (mBytes . snd) entries) > maxBytes) $ do
                aged <- forM entries $ \(k, m) -> do
                    t <- lastHit root k m
                    pure (t, k, mBytes m)
                let oldestFirst = sortOn (\(t, _, _) -> t) aged
                    total = sum [b | (_, _, b) <- aged]
                    go _ [] = pure ()
                    go remaining ((_, k, b) : rest)
                        | remaining <= maxBytes = pure ()
                        | otherwise = discardEntry root k >> go (remaining - b) rest
                go total oldestFirst
            emptyTrash root

lastHit :: CacheRoot -> Text -> Manifest -> IO UTCTime
lastHit root k m =
    getModificationTime (rootPath root </> "hits" </> T.unpack k)
        `catchIOError` const (pure (mCreatedAt m))

-- | Discard every entry the predicate selects; how many went.
clearEntries :: CacheRoot -> (Manifest -> Bool) -> IO Int
clearEntries root keep = do
    entries <- allManifests root
    let doomed = [k | (k, m) <- entries, keep m]
    mapM_ (discardEntry root) doomed
    emptyTrash root
    pure (length doomed)

-- Helpers -----------------------------------------------------------------------

quietly :: IO () -> IO ()
quietly act = void (try act :: IO (Either SomeException ()))

hex :: BS.ByteString -> String
hex = concatMap byte . BS.unpack
  where
    byte w = [digits !! fromIntegral (w `div` 16), digits !! fromIntegral (w `mod` 16)]
    digits = "0123456789abcdef"

processId :: IO Integer
#if !defined(mingw32_HOST_OS)
processId = fromIntegral <$> getProcessID
#else
processId = pure 0
#endif

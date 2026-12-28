{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Pre-warmed anonymous guest sandbox pool with global/per-IP caps and workspace migration.
module Hub.Guest (
    GuestSlot (..),
    GuestLease (..),
    GuestReject (..),
    GuestClaim (..),
    GuestPool (..),
    newGuestPool,
    cleanupOrphanGuests,
    startGuestWarmer,
    refillWarmPool,
    claimGuest,
    releaseGuest,
    releaseGuestByUserId,
    activeGuestCount,
    warmGuestCount,
    clientIpOf,
    guestUserId,
    parseGuestUserId,
    guestWorkspaceDir,
    migrateGuestWorkspace,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, try)
import Control.Monad (forM_, replicateM_, unless, void, when)
import qualified Data.ByteString as BS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (UTCTime, getCurrentTime)
import Hub.Docker (DockerOps (..), guestRunSpec, sanitize)
import Hub.OAuth (generateRandomToken)
import Hub.Types
import Network.Wai (Request, remoteHost, requestHeaders)
import System.Directory (
    copyFile,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    getFileSize,
    listDirectory,
    pathIsSymbolicLink,
    removePathForcibly,
 )
import System.FilePath (dropExtension, takeExtension, (</>))
import System.IO (hPutStrLn, stderr)

data GuestSlot = GuestSlot
    { gsId :: !Text
    , gsTaskId :: !TaskId
    , gsIp :: !TaskIp
    }
    deriving (Eq, Show)

data GuestLease = GuestLease
    { glSlot :: !GuestSlot
    , glClientIp :: !Text
    , glAssignedAt :: !UTCTime
    }
    deriving (Eq, Show)

data GuestReject
    = GuestDisabled
    | GuestIpLimitReached
    | GuestPoolFull
    deriving (Eq, Show)

data GuestClaim
    = ClaimedWarm !GuestSlot
    | ClaimedCold !GuestSlot
    deriving (Eq, Show)

data GuestPoolState = GuestPoolState
    { gpsWarm :: ![GuestSlot]
    , gpsActive :: !(Map SessionId GuestLease)
    , gpsWarming :: !Int
    }
    deriving (Show)

data GuestPool = GuestPool
    { gpState :: TVar GuestPoolState
    , gpDockerCfg :: DockerConfig
    , gpGuestCfg :: GuestConfig
    , gpOps :: DockerOps
    }

newGuestPool :: DockerConfig -> GuestConfig -> DockerOps -> IO GuestPool
newGuestPool dc gc ops = do
    st <- newTVarIO (GuestPoolState [] Map.empty 0)
    pure (GuestPool st dc gc ops)

guestUserId :: Text -> UserId
guestUserId gid = UserId ("guest:" <> gid)

parseGuestUserId :: UserId -> Maybe Text
parseGuestUserId (UserId u) = T.stripPrefix "guest:" u

guestWorkspaceDir :: DockerConfig -> Text -> FilePath
guestWorkspaceDir dc gid =
    T.unpack (dcDataRoot dc) </> "guests" </> T.unpack gid

-- | Use the rightmost X-Forwarded-For entry (appended by the trusted proxy) to prevent spoofing.
clientIpOf :: Request -> Text
clientIpOf req = case lookup "X-Forwarded-For" (requestHeaders req) of
    Just xff | not (BS.null xff) ->
        let parts = filter (not . T.null) (map T.strip (T.splitOn "," (TE.decodeUtf8With lenientDecode xff)))
         in case reverse parts of
                (ip : _) -> ip
                [] -> fallbackIp
    _ -> fallbackIp
  where
    fallbackIp = T.takeWhile (/= ':') (T.pack (show (remoteHost req)))

-- | Stop and remove any leftover guest containers from a prior hub process.
cleanupOrphanGuests :: GuestPool -> IO ()
cleanupOrphanGuests pool = do
    let prefix = gcNamePrefix (gpGuestCfg pool)
    eRunning <- try (doList (gpOps pool) prefix) :: IO (Either SomeException [TaskId])
    case eRunning of
        Left e -> hPutStrLn stderr ("[hub] Guest orphan cleanup skipped: " ++ show e)
        Right tids -> do
            unless (null tids) $
                hPutStrLn stderr ("[hub] Removing " ++ show (length tids) ++ " leftover guest container(s)")
            forM_ tids $ \(TaskId name) ->
                void (try (doRemove (gpOps pool) name) :: IO (Either SomeException ()))

activeGuestCount :: GuestPool -> IO Int
activeGuestCount pool = Map.size . gpsActive <$> readTVarIO (gpState pool)

warmGuestCount :: GuestPool -> IO Int
warmGuestCount pool = length . gpsWarm <$> readTVarIO (gpState pool)

startGuestWarmer :: GuestPool -> IO ()
startGuestWarmer pool =
    when (gcEnabled (gpGuestCfg pool) && gcWarmPool (gpGuestCfg pool) > 0) $
        void $ forkIO $ loop
  where
    loop = do
        refillWarmPool pool
        threadDelay 30_000_000
        loop

-- | Top up the pre-warmed idle pool up to @min gcWarmPool (gcMaxActive - active)@.
refillWarmPool :: GuestPool -> IO ()
refillWarmPool pool = when (gcEnabled gc) $ do
    needed <- atomically $ do
        st <- readTVar (gpState pool)
        let headroom = max 0 (gcMaxActive gc - Map.size (gpsActive st))
            target = min (gcWarmPool gc) headroom
            cur = length (gpsWarm st) + gpsWarming st
            delta = max 0 (target - cur)
        writeTVar (gpState pool) st{gpsWarming = gpsWarming st + delta}
        pure delta
    replicateM_ needed (void $ forkIO (warmOne pool))
  where
    gc = gpGuestCfg pool

warmOne :: GuestPool -> IO ()
warmOne pool = do
    gid <- T.take 16 <$> generateRandomToken
    eSlot <- startGuestContainer pool gid
    atomically $ modifyTVar' (gpState pool) $ \st ->
        let w' = max 0 (gpsWarming st - 1)
         in case eSlot of
                Right slot -> st{gpsWarm = gpsWarm st ++ [slot], gpsWarming = w'}
                Left _ -> st{gpsWarming = w'}

startGuestContainer :: GuestPool -> Text -> IO (Either Text GuestSlot)
startGuestContainer pool gid = do
    let dc = gpDockerCfg pool
        gc = gpGuestCfg pool
        spec = guestRunSpec dc gc gid
        dir = guestWorkspaceDir dc gid
    res <- try $ do
        createDirectoryIfMissing True dir
        doRun (gpOps pool) spec
    case res of
        Left (e :: SomeException) -> do
            hPutStrLn stderr ("[hub] Guest container start failed: " ++ show e)
            pure (Left (T.pack (show e)))
        Right () ->
            pure (Right (GuestSlot gid (TaskId (rsName spec)) (TaskIp (rsName spec))))

-- | Claim a pre-warmed guest slot (or allocate a cold one) respecting global and per-IP caps.
claimGuest :: GuestPool -> Text -> SessionId -> IO (Either GuestReject GuestClaim)
claimGuest pool clientIp sid = do
    let gc = gpGuestCfg pool
    if not (gcEnabled gc)
        then pure (Left GuestDisabled)
        else do
            now <- getCurrentTime
            freshId <- T.take 16 <$> generateRandomToken
            decision <- atomically $ do
                st <- readTVar (gpState pool)
                let ipCount =
                        Map.size (Map.filter ((== clientIp) . glClientIp) (gpsActive st))
                    totalActive = Map.size (gpsActive st)
                if ipCount >= gcMaxPerIp gc
                    then pure (Left GuestIpLimitReached)
                    else
                        if totalActive >= gcMaxActive gc
                            then pure (Left GuestPoolFull)
                            else case gpsWarm st of
                                (slot : rest) -> do
                                    let lease = GuestLease slot clientIp now
                                    writeTVar
                                        (gpState pool)
                                        st
                                            { gpsWarm = rest
                                            , gpsActive = Map.insert sid lease (gpsActive st)
                                            }
                                    pure (Right (ClaimedWarm slot))
                                [] -> do
                                    let name = gcNamePrefix gc <> freshId
                                        slot = GuestSlot freshId (TaskId name) (TaskIp name)
                                        lease = GuestLease slot clientIp now
                                    writeTVar
                                        (gpState pool)
                                        st{gpsActive = Map.insert sid lease (gpsActive st)}
                                    pure (Right (ClaimedCold slot))
            case decision of
                Left rej -> pure (Left rej)
                Right (ClaimedWarm slot) -> do
                    void $ forkIO (refillWarmPool pool)
                    pure (Right (ClaimedWarm slot))
                Right (ClaimedCold slot) -> do
                    eStarted <- startGuestContainer pool (gsId slot)
                    case eStarted of
                        Left _ -> do
                            atomically $
                                modifyTVar' (gpState pool) $ \st ->
                                    st{gpsActive = Map.delete sid (gpsActive st)}
                            pure (Left GuestPoolFull)
                        Right started -> do
                            void $ forkIO (refillWarmPool pool)
                            pure (Right (ClaimedCold started))

-- | Release an active guest lease, remove its container and workspace, and refill warm pool.
releaseGuest :: GuestPool -> SessionId -> IO ()
releaseGuest pool sid = do
    mLease <- atomically $ do
        st <- readTVar (gpState pool)
        case Map.lookup sid (gpsActive st) of
            Nothing -> pure Nothing
            Just lease -> do
                writeTVar (gpState pool) st{gpsActive = Map.delete sid (gpsActive st)}
                pure (Just lease)
    forM_ mLease $ \lease -> cleanupGuestSlot pool (glSlot lease)

releaseGuestByUserId :: GuestPool -> UserId -> IO ()
releaseGuestByUserId pool uid = case parseGuestUserId uid of
    Nothing -> pure ()
    Just gid -> do
        mLease <- atomically $ do
            st <- readTVar (gpState pool)
            let matches = Map.toList (Map.filter ((== gid) . gsId . glSlot) (gpsActive st))
            case matches of
                ((sid, lease) : _) -> do
                    writeTVar (gpState pool) st{gpsActive = Map.delete sid (gpsActive st)}
                    pure (Just lease)
                [] -> pure Nothing
        forM_ mLease $ \lease -> cleanupGuestSlot pool (glSlot lease)

cleanupGuestSlot :: GuestPool -> GuestSlot -> IO ()
cleanupGuestSlot pool slot = do
    let TaskId name = gsTaskId slot
        dir = guestWorkspaceDir (gpDockerCfg pool) (gsId slot)
    void (try (doRemove (gpOps pool) name) :: IO (Either SomeException ()))
    void (try (removePathForcibly dir) :: IO (Either SomeException ()))
    void $ forkIO (refillWarmPool pool)

{- | Copy regular, non-symlink @.md@ notebooks (capped at 5 MB each, max 20 files)
from a guest sandbox into a signed-in user's workspace without overwriting existing files.
-}
migrateGuestWorkspace :: HubConfig -> Text -> Text -> IO Int
migrateGuestWorkspace cfg guestId email = do
    let srcDir = guestWorkspaceDir (hcDockerConfig cfg) guestId
        dstDir =
            T.unpack (dcDataRoot (hcDockerConfig cfg))
                </> "users"
                </> T.unpack (sanitize email)
    exists <- doesDirectoryExist srcDir
    if not exists
        then pure 0
        else do
            createDirectoryIfMissing True dstDir
            entries <- listDirectory srcDir
            let candidates = take maxMigrateFiles (filter isSafeGuestFile entries)
            counts <- mapM (copyOne srcDir dstDir) candidates
            pure (sum counts)
  where
    maxMigrateFiles = 20
    maxMigrateBytes = 5 * 1024 * 1024 :: Integer
    isSafeGuestFile [] = False
    isSafeGuestFile (c : rest) =
        c /= '.'
            && takeExtension (c : rest) == ".md"
            && not (".." `T.isInfixOf` T.pack (c : rest))
            && '/' `notElem` (c : rest)
            && '\\' `notElem` (c : rest)
    copyOne srcDir dstDir name = do
        let src = srcDir </> name
        isLink <- pathIsSymbolicLink src
        isFile <- doesFileExist src
        if isLink || not isFile
            then pure 0
            else do
                eSz <- try (getFileSize src) :: IO (Either SomeException Integer)
                case eSz of
                    Right sz | sz <= maxMigrateBytes -> do
                        dst <- uniqueDest dstDir name
                        res <- try (copyFile src dst) :: IO (Either SomeException ())
                        pure $ either (const 0) (const 1) res
                    _ -> pure 0

uniqueDest :: FilePath -> FilePath -> IO FilePath
uniqueDest dir name = go (0 :: Int)
  where
    base = dropExtension name
    ext = takeExtension name
    go n = do
        let candidate =
                if n == 0
                    then dir </> name
                    else dir </> (base <> "-guest-" <> show n <> ext)
        taken <- doesFileExist candidate
        if taken then go (n + 1) else pure candidate

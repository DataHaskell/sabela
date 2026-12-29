{-# LANGUAGE OverloadedStrings #-}

module Hub.Docker (
    dockerBackend,
    DockerOps (..),
    cliDockerOps,
    containerName,
    sanitize,
    userRunSpec,
    guestRunSpec,
    runArgs,
    inspectArgs,
    stopArgs,
    listArgs,
    parseInspect,
    parseList,
) where

import Control.Concurrent.STM
import Control.Exception (SomeException, bracket_, try)
import Control.Monad (void)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isDigit)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Text.Printf (printf)
import Hub.Types
import System.Process (readProcess)

data DockerOps = DockerOps
    { doRun :: RunSpec -> IO ()
    , doInspect :: Text -> IO TaskStatus
    , doRemove :: Text -> IO ()
    , doList :: Text -> IO [TaskId]
    }

dockerBackend :: DockerConfig -> DockerOps -> IO EcsBackend
dockerBackend dc ops = do
    inflight <- newTVarIO Set.empty
    pure
        EcsBackend
            { ebRunTask = \_ (UserId email) ->
                let name = containerName dc email
                 in withNameLock inflight name $ do
                        st <- doInspect ops name
                        case st of
                            TaskRunning _ -> pure (TaskId name)
                            TaskPending -> pure (TaskId name)
                            TaskStopped -> do
                                doRemove ops name
                                doRun ops (userRunSpec dc email)
                                pure (TaskId name)
            , ebDescribeTask = \_ (TaskId name) -> doInspect ops name
            , ebStopTask = \_ (TaskId name) -> doRemove ops name
            , ebListRunningTasks = \_ -> doList ops (dcNamePrefix dc)
            }

withNameLock :: TVar (Set Text) -> Text -> IO a -> IO a
withNameLock v name = bracket_ acquire release
  where
    acquire = atomically $ do
        s <- readTVar v
        if Set.member name s
            then retry
            else writeTVar v (Set.insert name s)
    release = atomically $ modifyTVar' v (Set.delete name)

containerName :: DockerConfig -> Text -> Text
containerName dc email = dcNamePrefix dc <> sanitize email

sanitize :: Text -> Text
sanitize email =
    let lower = T.toLower email
        slug = T.take 32 (T.map (\c -> if isAsciiLower c || isDigit c then c else '_') lower)
        digest = T.pack (printf "%016x" (fnv1a64 (TE.encodeUtf8 lower)))
     in slug <> "_" <> digest

fnv1a64 :: BS.ByteString -> Word64
fnv1a64 = BS.foldl' (\h b -> (h `xor` fromIntegral b) * 1099511628211) 14695981039346656037

userRunSpec :: DockerConfig -> Text -> RunSpec
userRunSpec dc email =
    RunSpec
        { rsImage = dcImage dc
        , rsName = containerName dc email
        , rsNetwork = dcNetwork dc
        , rsMemory = dcMemory dc
        , rsCpus = dcCpus dc
        , rsPidsLimit = 512
        , rsHardened = False
        , rsTmpfs = []
        , rsLabels = []
        , rsMounts =
            [ (root <> "/users/" <> san, "/mnt/sabela/users/" <> san, False)
            , (root <> "/lean", "/mnt/sabela/lean", True)
            , (root <> "/python", "/mnt/sabela/python", True)
            , (root <> "/cabal-cas", "/mnt/sabela/cabal-cas", True)
            ]
        , rsEnv =
            dcEnv dc
                ++ [("SABELA_CABAL_CAS_DIR", "/mnt/sabela/users/" <> san <> "/.cas-spool")]
        , rsCmd = ["/opt/bin/sabela", "3000", "/mnt/sabela/users/" <> san]
        }
  where
    root = dcDataRoot dc
    san = sanitize email

{- | Hardened guest container: read-only rootfs, all Linux capabilities dropped,
no-new-privileges, bounded tmpfs, ulimits, isolated internal network by default, and no AI secrets.
-}
guestRunSpec :: DockerConfig -> GuestConfig -> Text -> RunSpec
guestRunSpec dc gc guestId =
    RunSpec
        { rsImage = dcImage dc
        , rsName = gcNamePrefix gc <> guestId
        , rsNetwork = gcNetwork gc
        , rsMemory = gcMemory gc
        , rsCpus = gcCpus gc
        , rsPidsLimit = gcPidsLimit gc
        , rsHardened = True
        , rsTmpfs =
            [ ("/tmp", "rw,nosuid,nodev,size=256m")
            , ("/root/.sabela", "rw,nosuid,nodev,size=128m")
            , ("/root/.local", "rw,nosuid,nodev,size=64m")
            , ("/root/.cache", "rw,nosuid,nodev,size=128m")
            , ("/root/.config", "rw,nosuid,nodev,size=16m")
            ]
        , rsLabels = [("sabela.guest", "1")]
        , rsMounts =
            [ (root <> "/guests/" <> guestId, "/mnt/sabela/guests/" <> guestId, False)
            ]
        , rsEnv =
            filter (not . isRestrictedEnv . fst) (dcEnv dc)
                ++ [ ("SABELA_GHCI_CAPS", gcCpus gc)
                   , ("SABELA_GHCI_MAXHEAP", gcGhciMaxHeap gc)
                   , ("SABELA_OFFLINE", "1")
                   , ("SABELA_GUEST", "1")
                   ]
        , rsCmd =
            [ "/opt/bin/sabela"
            , "3000"
            , "/mnt/sabela/guests/" <> guestId
            , "/root/.sabela/global.md"
            , "dataframe"
            , "granite"
            , "vector"
            , "text"
            ]
        }
  where
    root = dcDataRoot dc
    isRestrictedEnv k =
        k `elem` ["SABELA_AI_TOKEN", "ANTHROPIC_API_KEY", "SABELA_CABAL_CAS_URL", "SABELA_GHCI_CAPS", "SABELA_GHCI_MAXHEAP"]

runArgs :: RunSpec -> [String]
runArgs spec =
    [ "run"
    , "-d"
    , "--name"
    , T.unpack (rsName spec)
    , "--network"
    , T.unpack (rsNetwork spec)
    , "--memory"
    , T.unpack (rsMemory spec)
    , "--memory-swap"
    , T.unpack (rsMemory spec)
    , "--cpus"
    , T.unpack (rsCpus spec)
    , "--pids-limit"
    , show (rsPidsLimit spec)
    ]
        ++ ( if rsHardened spec
                then
                    [ "--read-only"
                    , "--cap-drop=ALL"
                    , "--security-opt=no-new-privileges:true"
                    , "--ulimit"
                    , "nofile=1024:1024"
                    , "--ulimit"
                    , "fsize=67108864"
                    ]
                else []
           )
        ++ concatMap tmpfsFlag (rsTmpfs spec)
        ++ concatMap labelFlag (rsLabels spec)
        ++ concatMap mountFlag (rsMounts spec)
        ++ concatMap envFlag (rsEnv spec)
        ++ [T.unpack (rsImage spec)]
        ++ map T.unpack (rsCmd spec)
  where
    tmpfsFlag (path, opts) = ["--tmpfs", T.unpack (path <> ":" <> opts)]
    labelFlag (k, v) = ["--label", T.unpack (k <> "=" <> v)]
    mountFlag (h, c, ro) =
        ["-v", T.unpack (h <> ":" <> c <> (if ro then ":ro" else ""))]
    envFlag (k, val) = ["-e", T.unpack (k <> "=" <> val)]

inspectArgs :: Text -> [String]
inspectArgs name =
    [ "inspect"
    , "-f"
    , "{{.State.Running}}|{{.State.Status}}"
    , T.unpack name
    ]

stopArgs :: Text -> [String]
stopArgs name = ["rm", "-f", T.unpack name]

listArgs :: Text -> [String]
listArgs prefix =
    [ "ps"
    , "--filter"
    , "name=" ++ T.unpack prefix
    , "--filter"
    , "status=running"
    , "--format"
    , "{{.Names}}"
    ]

parseInspect :: Text -> Text -> TaskStatus
parseInspect name out =
    case T.splitOn "|" (T.strip out) of
        ("true" : _) -> TaskRunning (TaskIp name)
        (_ : status : _) | isStopped status -> TaskStopped
        _ -> TaskPending
  where
    isStopped s = s `elem` ["exited", "dead", "removing"]

parseList :: Text -> [TaskId]
parseList = map TaskId . filter (not . T.null) . map T.strip . T.lines

cliDockerOps :: DockerOps
cliDockerOps =
    DockerOps
        { doRun = void . docker . runArgs
        , doInspect = \name -> do
            r <- tryDocker (inspectArgs name)
            pure $ maybe TaskStopped (parseInspect name . T.pack) r
        , doRemove = void . tryDocker . stopArgs
        , doList = \prefix -> parseList . T.pack <$> docker (listArgs prefix)
        }

docker :: [String] -> IO String
docker args = readProcess "docker" args ""

tryDocker :: [String] -> IO (Maybe String)
tryDocker args = do
    r <- try (readProcess "docker" args "") :: IO (Either SomeException String)
    pure (either (const Nothing) Just r)

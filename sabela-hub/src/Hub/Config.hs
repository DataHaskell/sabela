{-# LANGUAGE OverloadedStrings #-}

module Hub.Config (
    loadConfig,
) where

import Data.Char (toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Hub.Types
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

loadConfig :: IO HubConfig
loadConfig = do
    port <- envInt "HUB_PORT" 8080
    backendPort <- envInt "HUB_BACKEND_PORT" 3000
    idleMin <- envInt "HUB_IDLE_TIMEOUT_MIN" 30
    cliTokenMin <- envInt "HUB_CLI_TOKEN_TTL_MIN" 480
    cluster <- envText "HUB_ECS_CLUSTER" "sabela"
    taskDef <- envText "HUB_ECS_TASK_DEF" "sabela"
    subnets <- envText "HUB_ECS_SUBNETS" ""
    sgs <- envText "HUB_ECS_SECURITY_GROUPS" ""
    region <- envText "HUB_ECS_REGION" "us-east-1"
    clientId <- envRequired "GOOGLE_CLIENT_ID"
    clientSecret <- envRequired "GOOGLE_CLIENT_SECRET"
    redirectUri <- envText "GOOGLE_REDIRECT_URI" ""
    sharesDir <- envText "HUB_SHARES_DIR" "/mnt/sabela/shares"
    allowlistFile <- lookupEnv "HUB_ALLOWLIST_FILE"
    usersDir <- envText "HUB_USERS_DIR" "/mnt/sabela/users"
    galleryDir' <- envText "HUB_GALLERY_DIR" "/mnt/sabela/gallery"
    assetsDir <- envText "HUB_ASSETS_DIR" "static"
    bootstrapAdmin <- fmap T.pack <$> lookupEnv "HUB_BOOTSTRAP_ADMIN"
    adminContact <- fmap T.pack <$> lookupEnv "HUB_ADMIN_CONTACT"
    backendKind <- envBackend "HUB_BACKEND" BackendDocker
    dockerCfg <- loadDockerConfig
    guestCfg <- loadGuestConfig backendKind
    pure
        HubConfig
            { hcPort = port
            , hcBackend = backendKind
            , hcTaskConfig =
                TaskConfig
                    { tcCluster = cluster
                    , tcTaskDefinition = taskDef
                    , tcSubnets = splitComma subnets
                    , tcSecurityGroups = splitComma sgs
                    , tcRegion = region
                    }
            , hcDockerConfig = dockerCfg
            , hcGuestConfig = guestCfg
            , hcIdleTimeout = fromIntegral (idleMin * 60 :: Int)
            , hcCliTokenTtl = fromIntegral (cliTokenMin * 60 :: Int)
            , hcBackendPort = backendPort
            , hcGoogleClientId = clientId
            , hcGoogleClientSecret = clientSecret
            , hcGoogleRedirectUri = redirectUri
            , hcSharesDir = sharesDir
            , hcAllowlistFile = allowlistFile
            , hcUsersDir = usersDir
            , hcGalleryDir = galleryDir'
            , hcAssetsDir = assetsDir
            , hcBootstrapAdmin = bootstrapAdmin
            , hcAdminContact = adminContact
            }

loadDockerConfig :: IO DockerConfig
loadDockerConfig = do
    image <- envText "HUB_DOCKER_IMAGE" "datahaskell/sabela:latest"
    network <- envText "HUB_DOCKER_NETWORK" "sabela-net"
    dataRoot <- envText "HUB_DOCKER_DATA_ROOT" "/mnt/sabela"
    memory <- envText "HUB_DOCKER_MEMORY" "6g"
    cpus <- envText "HUB_DOCKER_CPUS" "2"
    ghciCaps <- envText "HUB_GHCI_CAPS" cpus
    ghciHeap <- envText "HUB_GHCI_MAXHEAP" "4G"
    prefix <- envText "HUB_DOCKER_NAME_PREFIX" "sabela-user-"
    leanRepl <-
        envText "SABELA_LEAN_REPL" "/mnt/sabela/lean/repl/.lake/build/bin/repl"
    leanBase <- envText "SABELA_LEAN_BASE" "/mnt/sabela/lean/lean-base"
    elanHome <- envText "ELAN_HOME" "/mnt/sabela/lean/.elan"
    venv <- envText "VIRTUAL_ENV" "/mnt/sabela/python/venv"
    mAiToken <- lookupEnv "SABELA_AI_TOKEN"
    mAnthropic <- lookupEnv "ANTHROPIC_API_KEY"
    mCasUrl <- lookupEnv "SABELA_CABAL_CAS_URL"
    let baseEnv =
            [ ("CABAL_DIR", "/root/.cabal")
            , ("SABELA_HOST", "0.0.0.0")
            , ("SABELA_AUTH", "none")
            , ("SABELA_DEBUG", "1")
            , ("SABELA_LEAN_REPL", leanRepl)
            , ("SABELA_LEAN_BASE", leanBase)
            , ("ELAN_HOME", elanHome)
            , ("VIRTUAL_ENV", venv)
            , ("SABELA_GHCI_CAPS", ghciCaps)
            , ("SABELA_GHCI_MAXHEAP", ghciHeap)
            , ("SABELA_CABAL_CAS_RO", "/mnt/sabela/cabal-cas")
            , ("SABELA_DYNAMIC_ONLY", "0")
            ]
        optEnv =
            [("SABELA_AI_TOKEN", T.pack v) | Just v <- [mAiToken]]
                ++ [("ANTHROPIC_API_KEY", T.pack v) | Just v <- [mAnthropic]]
                ++ [("SABELA_CABAL_CAS_URL", T.pack v) | Just v <- [mCasUrl]]
    pure
        DockerConfig
            { dcImage = image
            , dcNetwork = network
            , dcDataRoot = dataRoot
            , dcEnv = baseEnv ++ optEnv
            , dcMemory = memory
            , dcCpus = cpus
            , dcNamePrefix = prefix
            }

envBackend :: String -> BackendKind -> IO BackendKind
envBackend name def = do
    val <- lookupEnv name
    pure $ case fmap (map toLower) val of
        Just "ecs" -> BackendEcs
        Just "docker" -> BackendDocker
        _ -> def

splitComma :: Text -> [Text]
splitComma t
    | T.null t = []
    | otherwise = map T.strip (T.splitOn "," t)

envText :: String -> Text -> IO Text
envText name def = do
    val <- lookupEnv name
    pure $ maybe def T.pack val

envRequired :: String -> IO Text
envRequired name = do
    val <- lookupEnv name
    case val of
        Just v -> pure (T.pack v)
        Nothing -> error $ name ++ " environment variable is required"

envInt :: String -> Int -> IO Int
envInt name def = do
    val <- lookupEnv name
    pure $ fromMaybe def (val >>= readMaybe)

envBool :: String -> Bool -> IO Bool
envBool name def = do
    val <- lookupEnv name
    pure $ case fmap (map toLower) val of
        Just "1" -> True
        Just "true" -> True
        Just "yes" -> True
        Just "0" -> False
        Just "false" -> False
        Just "no" -> False
        _ -> def

loadGuestConfig :: BackendKind -> IO GuestConfig
loadGuestConfig backend = do
    enabled <- envBool "HUB_GUEST_ENABLED" (backend == BackendDocker)
    warmPool <- envInt "HUB_GUEST_POOL" 2
    maxActive <- envInt "HUB_GUEST_MAX" 8
    maxPerIp <- envInt "HUB_GUEST_PER_IP" 1
    idleMin <- envInt "HUB_GUEST_IDLE_TIMEOUT_MIN" 15
    maxLifeMin <- envInt "HUB_GUEST_MAX_LIFETIME_MIN" 45
    network <- envText "HUB_GUEST_NETWORK" "sabela-guest-net"
    memory <- envText "HUB_GUEST_MEMORY" "2g"
    cpus <- envText "HUB_GUEST_CPUS" "1"
    ghciHeap <- envText "HUB_GUEST_GHCI_MAXHEAP" "1536M"
    pids <- envInt "HUB_GUEST_PIDS_LIMIT" 128
    prefix <- envText "HUB_GUEST_NAME_PREFIX" "sabela-guest-"
    pure
        GuestConfig
            { gcEnabled = enabled
            , gcWarmPool = max 0 warmPool
            , gcMaxActive = max 0 maxActive
            , gcMaxPerIp = max 1 maxPerIp
            , gcIdleTimeout = fromIntegral (max 1 idleMin * 60 :: Int)
            , gcMaxLifetime = fromIntegral (max 5 maxLifeMin * 60 :: Int)
            , gcNetwork = network
            , gcMemory = memory
            , gcCpus = cpus
            , gcGhciMaxHeap = ghciHeap
            , gcPidsLimit = max 32 pids
            , gcNamePrefix = prefix
            }

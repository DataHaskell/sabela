{-# LANGUAGE OverloadedStrings #-}

module Test.GuestSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, try)
import Control.Monad (void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (addUTCTime, getCurrentTime)
import Hub.Banner (guestBannerMarker, spliceGuestBanner)
import Hub.Docker (DockerOps (..), guestRunSpec, runArgs, sanitize)
import Hub.Gallery (newGalleryStore)
import Hub.Guest (
    GuestClaim (..),
    GuestReject (..),
    activeGuestCount,
    claimGuest,
    cleanupOrphanGuests,
    clientIpOf,
    guestWorkspaceDir,
    migrateGuestWorkspace,
    newGuestPool,
    refillWarmPool,
    releaseGuest,
    warmGuestCount,
 )
import Hub.Proxy (hubApp)
import Hub.Reaper (reapIdle)
import Hub.Session (insertSession, listSessions, newSessionManagerWithGuests)
import Hub.Share (newShareStore)
import Hub.Types
import Hub.Users (newUserStore)
import qualified Network.HTTP.Client as HC
import Network.HTTP.Types
import Network.Wai (defaultRequest, pathInfo, rawPathInfo, requestHeaders, requestMethod)
import Network.Wai.Test (
    SResponse (..),
    request,
    runSession,
 )
import System.Directory (
    createDirectoryIfMissing,
    createFileLink,
    doesFileExist,
    removePathForcibly,
 )
import System.FilePath ((</>))
import Test.Hspec
import Test.MockEcs (mockEcsBackend, newMockState, testConfig)

mkMockDockerOps :: IO (DockerOps, TVar [RunSpec], TVar [Text])
mkMockDockerOps = do
    started <- newTVarIO []
    removed <- newTVarIO []
    let ops =
            DockerOps
                { doRun = \rs -> atomically $ modifyTVar' started (rs :)
                , doInspect = \name -> pure (TaskRunning (TaskIp name))
                , doRemove = \name -> atomically $ modifyTVar' removed (name :)
                , doList = \_ -> pure []
                }
    pure (ops, started, removed)

spec :: Spec
spec = describe "Hub.Guest" $ do
    describe "guestRunSpec" $ do
        it "runs on sabela-guest-net with lower pids limit, offline flag, and strips AI secrets" $ do
            let dc =
                    (hcDockerConfig testConfig)
                        { dcEnv =
                            [ ("SABELA_HOST", "0.0.0.0")
                            , ("ANTHROPIC_API_KEY", "sk-secret")
                            , ("SABELA_AI_TOKEN", "tok-secret")
                            , ("SABELA_CABAL_CAS_URL", "http://cas")
                            ]
                        }
                gc = hcGuestConfig testConfig
                spec' = guestRunSpec dc gc "abc123"
                argv = runArgs spec'
            rsNetwork spec' `shouldBe` "sabela-guest-net"
            rsPidsLimit spec' `shouldBe` 128
            argv `shouldContain` ["--network", "sabela-guest-net"]
            argv `shouldContain` ["--pids-limit", "128"]
            argv `shouldContain` ["--read-only"]
            argv `shouldContain` ["--cap-drop=ALL"]
            argv `shouldContain` ["--security-opt=no-new-privileges:true"]
            argv `shouldContain` ["--ulimit", "nofile=1024:1024"]
            argv `shouldContain` ["--ulimit", "fsize=67108864"]
            argv `shouldContain` ["--label", "sabela.guest=1"]
            argv `shouldContain` ["--tmpfs", "/tmp:rw,nosuid,nodev,size=256m"]
            argv `shouldContain` ["--tmpfs", "/root/.local:rw,nosuid,nodev,size=64m"]
            argv `shouldContain` ["--tmpfs", "/root/.cache:rw,nosuid,nodev,size=128m"]
            argv `shouldContain` ["--tmpfs", "/root/.config:rw,nosuid,nodev,size=16m"]
            length (rsMounts spec') `shouldBe` 1
            lookup "ANTHROPIC_API_KEY" (rsEnv spec') `shouldBe` Nothing
            lookup "SABELA_AI_TOKEN" (rsEnv spec') `shouldBe` Nothing
            lookup "SABELA_CABAL_CAS_URL" (rsEnv spec') `shouldBe` Nothing
            lookup "SABELA_OFFLINE" (rsEnv spec') `shouldBe` Just "1"
            lookup "SABELA_GUEST" (rsEnv spec') `shouldBe` Just "1"
            rsCmd spec' `shouldContain` ["dataframe", "granite", "vector", "text"]

    describe "clientIpOf & orphan cleanup" $ do
        it "takes the rightmost X-Forwarded-For IP so spoofed leftmost headers cannot bypass per-IP caps" $ do
            let req = defaultRequest{requestHeaders = [("X-Forwarded-For", "1.1.1.1, 2.2.2.2, 198.51.100.7")]}
            clientIpOf req `shouldBe` "198.51.100.7"

        it "cleanupOrphanGuests removes leftover guest containers at startup" $ do
            removed <- newTVarIO []
            let ops =
                    DockerOps
                        { doRun = \_ -> pure ()
                        , doInspect = \_ -> pure TaskStopped
                        , doRemove = \n -> atomically $ modifyTVar' removed (n :)
                        , doList = \_ -> pure [TaskId "sabela-guest-old1", TaskId "sabela-guest-old2"]
                        }
            pool <- newGuestPool (hcDockerConfig testConfig) (hcGuestConfig testConfig) ops
            cleanupOrphanGuests pool
            readTVarIO removed `shouldReturn` ["sabela-guest-old2", "sabela-guest-old1"]

    describe "GuestPool" $ do
        it "claims pre-warmed slots, enforces per-IP and global caps, and frees capacity on release" $ do
            let tmp = "/tmp/sabela-guest-pool-test"
            removePathForcibly tmp
            let dc = (hcDockerConfig testConfig){dcDataRoot = T.pack tmp}
                gc = (hcGuestConfig testConfig){gcWarmPool = 1, gcMaxActive = 2, gcMaxPerIp = 1}
            (ops, _started, removed) <- mkMockDockerOps
            pool <- newGuestPool dc gc ops

            refillWarmPool pool
            threadDelay 50000
            warmGuestCount pool `shouldReturn` 1

            c1 <- claimGuest pool "10.0.0.1" (SessionId "s1")
            case c1 of
                Right (ClaimedWarm _) -> pure ()
                other -> expectationFailure ("expected ClaimedWarm, got " ++ show other)

            -- Per-IP cap blocks a second sandbox from the same IP.
            claimGuest pool "10.0.0.1" (SessionId "s2") `shouldReturn` Left GuestIpLimitReached

            -- Different IP succeeds up to global cap (2).
            c2 <- claimGuest pool "10.0.0.2" (SessionId "s3")
            case c2 of
                Right _ -> pure ()
                Left e -> expectationFailure ("expected claim success, got " ++ show e)

            -- Third distinct IP hits global cap.
            claimGuest pool "10.0.0.3" (SessionId "s4") `shouldReturn` Left GuestPoolFull
            activeGuestCount pool `shouldReturn` 2

            -- Releasing frees capacity and removes container.
            releaseGuest pool (SessionId "s1")
            activeGuestCount pool `shouldReturn` 1
            length <$> readTVarIO removed `shouldReturn` 1
            threadDelay 50000
            void (try (removePathForcibly tmp) :: IO (Either SomeException ()))

    describe "migrateGuestWorkspace" $ do
        it "copies visible guest notebooks without clobbering existing user files and skips dotfiles" $ do
            let tmp = "/tmp/sabela-guest-migrate-test"
            removePathForcibly tmp
            let cfg = testConfig{hcDockerConfig = (hcDockerConfig testConfig){dcDataRoot = T.pack tmp}}
                srcDir = guestWorkspaceDir (hcDockerConfig cfg) "g1"
                dstDir = tmp </> "users" </> T.unpack (sanitize "alice@example.com")
            createDirectoryIfMissing True srcDir
            createDirectoryIfMissing True dstDir
            BS.writeFile (srcDir </> "demo.md") "# guest demo"
            BS.writeFile (srcDir </> "existing.md") "# from guest"
            BS.writeFile (srcDir </> "script.sh") "#!/bin/sh"
            BS.writeFile (srcDir </> ".hidden.md") "skip me"
            BS.writeFile (tmp </> "secret.txt") "host secret"
            createFileLink (tmp </> "secret.txt") (srcDir </> "escape.md")
            BS.writeFile (dstDir </> "existing.md") "# user original"

            copied <- migrateGuestWorkspace cfg "g1" "alice@example.com"
            copied `shouldBe` 2
            BS.readFile (dstDir </> "demo.md") `shouldReturn` "# guest demo"
            BS.readFile (dstDir </> "existing.md") `shouldReturn` "# user original"
            BS.readFile (dstDir </> "existing-guest-1.md") `shouldReturn` "# from guest"
            doesFileExist (dstDir </> ".hidden.md") `shouldReturn` False
            doesFileExist (dstDir </> "script.sh") `shouldReturn` False
            doesFileExist (dstDir </> "escape.md") `shouldReturn` False
            removePathForcibly tmp

    describe "hard lifetime reaper" $ do
        it "reaps a guest session past sessionMaxLifetime even when recently active" $ do
            ms <- newMockState
            sm <- newSessionManagerWithGuests (mockEcsBackend ms) testConfig Nothing
            now <- getCurrentTime
            insertSession sm (UserSession (SessionId "squatter")) $
                Session
                    { sessionTaskId = TaskId "sabela-guest-sq"
                    , sessionState = SReady (TaskIp "sabela-guest-sq")
                    , sessionLastActivity = now
                    , sessionCreatedAt = addUTCTime (-3600) now
                    , sessionUserId = UserId "guest:sq"
                    , sessionKind = Public
                    , sessionIdleOverride = Just 900
                    , sessionMaxLifetime = Just 2700
                    }
            reapIdle sm
            ss <- listSessions sm
            null ss `shouldBe` True

    describe "spliceGuestBanner" $ do
        it "injects the guest banner with Sign in to save CTA idempotently" $ do
            let html = "<!doctype html><html><body><main>hi</main></body></html>"
                once = spliceGuestBanner 15 html
                twice = spliceGuestBanner 15 once
            BS.isInfixOf guestBannerMarker once `shouldBe` True
            BS.isInfixOf "Sign in to save this notebook" once `shouldBe` True
            BS.isInfixOf "/_hub/login" once `shouldBe` True
            twice `shouldBe` once

    describe "POST /_hub/try route" $ do
        it "assigns a guest session cookie, rejects cross-site, and blocks guest publish" $ do
            let tmp = "/tmp/sabela-guest-route-test"
            removePathForcibly tmp
            let dc = (hcDockerConfig testConfig){dcDataRoot = T.pack tmp}
                cfg = testConfig{hcDockerConfig = dc}
            (ops, _, _) <- mkMockDockerOps
            pool <- newGuestPool dc (hcGuestConfig cfg) ops
            ms <- newMockState
            sm <- newSessionManagerWithGuests (mockEcsBackend ms) cfg (Just pool)
            store <- newShareStore (tmp </> "shares")
            users <- newUserStore (tmp </> "users-meta") Nothing
            gallery <- newGalleryStore (tmp </> "gallery")
            mgr <- HC.newManager HC.defaultManagerSettings
            app <- hubApp sm store users gallery mgr
            let tryReq hdrs =
                    defaultRequest
                        { requestMethod = methodPost
                        , pathInfo = ["_hub", "try"]
                        , rawPathInfo = "/_hub/try"
                        , requestHeaders = hdrs
                        }
                postTry hdrs = runSession (request (tryReq hdrs)) app

            rCross <- postTry [("Sec-Fetch-Site", "cross-site")]
            simpleStatus rCross `shouldBe` status403

            rOk <- postTry [("X-Forwarded-For", "203.0.113.5")]
            simpleStatus rOk `shouldBe` status303
            let mCookie = lookup "Set-Cookie" (simpleHeaders rOk)
            mCookie `shouldSatisfy` maybe False ("_sabela_session=" `BS.isPrefixOf`)

            let cookieVal = maybe "" (BS.takeWhile (/= 0x3b)) mCookie
            rPub <-
                runSession
                    ( request
                        defaultRequest
                            { requestMethod = methodPost
                            , pathInfo = ["_hub", "publish"]
                            , rawPathInfo = "/_hub/publish"
                            , requestHeaders =
                                [ ("Cookie", cookieVal)
                                , ("Origin", "http://localhost:8080")
                                ]
                            }
                    )
                    app
            simpleStatus rPub `shouldBe` status403
            BL.toStrict (simpleBody rPub) `shouldSatisfy` ("Sign in" `BS.isInfixOf`)

            rOrigin <- postTry [("Origin", "https://evil.example")]
            simpleStatus rOrigin `shouldBe` status403
            rNullNoMeta <- postTry [("Origin", "null")]
            simpleStatus rNullNoMeta `shouldBe` status403
            rNullSameSite <- postTry [("Origin", "null"), ("Sec-Fetch-Site", "same-site")]
            simpleStatus rNullSameSite `shouldBe` status403
            rNullSameOrigin <-
                postTry
                    [ ("Origin", "null")
                    , ("Sec-Fetch-Site", "same-origin")
                    , ("X-Forwarded-For", "203.0.113.6")
                    ]
            simpleStatus rNullSameOrigin `shouldBe` status303
            removePathForcibly tmp

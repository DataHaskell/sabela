{-# LANGUAGE OverloadedStrings #-}

module Hub.Proxy (
    hubApp,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM (newTVarIO)
import Control.Exception (Exception, throwIO, try)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (getCurrentTime)
import Hub.Admin.Api (adminDispatch, requireAdmin)
import Hub.Admin.Page (adminPage)
import Hub.Auth (
    PendingStates,
    extractSessionId,
    handleLogin,
    handleOAuthCallback,
    logoutResponse,
    requireAuthedSession,
    requireSessionOrLogin,
    secureAttr,
 )
import Hub.Banner (spliceGuestBanner)
import Hub.CliAuth (
    CliAuth,
    cliAuthPage,
    handleCliApprove,
    handleCliPoll,
    handleCliRevoke,
    handleCliStart,
    newCliAuth,
    resolveCliToken,
    revokeSessionTokens,
 )
import Hub.Components (handlePublishComponent, serveUseComponent)
import Hub.Fork (originOk, serveFork)
import Hub.Gallery (GalleryStore)
import Hub.Gallery.Public (
    chromeFrom,
    serveCollection,
    serveCollectionReader,
    serveFeed,
    serveGallery,
    serveLlmsFullTxt,
    serveLlmsTxt,
    serveRobotsTxt,
    serveSitemap,
    serveSource,
 )
import Hub.Guest (
    GuestClaim (..),
    GuestReject (..),
    GuestSlot (..),
    claimGuest,
    clientIpOf,
    guestUserId,
 )
import Hub.OAuth (generateRandomToken)
import Hub.Pages (
    guestBusyPage,
    jsonError,
    loginPage,
    startingPage,
    textResponse,
 )
import Hub.Proxy.Forward (proxyWithRetry, proxyWithRetryTransform)
import Hub.Session (
    SessionManager (..),
    cleanupSession,
    insertSession,
    lookupBySessionId,
    waitForReady,
 )
import Hub.Share (ShareStore, validSlug)
import Hub.Shares.Api (
    handleDeleteShare,
    handleListShares,
    handlePublish,
    serveAsset,
    serveShareWithSeo,
 )
import Hub.Types
import Hub.Users (UserStore)
import Hub.WasmPlayground (serveWasmPlayground)
import qualified Network.HTTP.Client as HC
import Network.HTTP.Types
import Network.Wai
import System.FilePath ((</>))

hubApp ::
    SessionManager ->
    ShareStore ->
    UserStore ->
    GalleryStore ->
    HC.Manager ->
    IO Application
hubApp sm store users gallery mgr = do
    states <- newTVarIO Map.empty
    cliAuth <- newCliAuth (smConfig sm)
    pure $
        hubSecurityHeaders $
            limitHubBody maxHubBodyBytes $
                hubApp' sm store users gallery mgr states cliAuth

maxHubBodyBytes :: Int
maxHubBodyBytes = 256 * 1024

data HubBodyTooLarge = HubBodyTooLarge deriving (Show)
instance Exception HubBodyTooLarge

limitHubBody :: Int -> Middleware
limitHubBody limit app req respond = case pathInfo req of
    ("_hub" : _) -> case requestBodyLength req of
        KnownLength len | fromIntegral len > limit -> respond tooLarge
        _ -> do
            seen <- newIORef (0 :: Int)
            let orig = getRequestBodyChunk req
                bounded = do
                    chunk <- orig
                    total <-
                        atomicModifyIORef' seen (\s -> let s' = s + BS.length chunk in (s', s'))
                    if total > limit then throwIO HubBodyTooLarge else pure chunk
            res <- try (app (setRequestBodyChunks bounded req) respond)
            case res of
                Right r -> pure r
                Left HubBodyTooLarge -> respond tooLarge
    _ -> app req respond
  where
    tooLarge = jsonError status413 "Request body too large."

hubSecurityHeaders :: Middleware
hubSecurityHeaders app req respond =
    app req (respond . mapResponseHeaders addHeaders)
  where
    isSensitive = case pathInfo req of
        ("_hub" : "cli-auth" : _) -> True
        ("_hub" : "admin" : _) -> True
        _ -> False
    addHeaders hs =
        let h1 =
                if any ((== "X-Content-Type-Options") . fst) hs
                    then hs
                    else ("X-Content-Type-Options", "nosniff") : hs
            h2 =
                if any ((== "Referrer-Policy") . fst) h1
                    then h1
                    else ("Referrer-Policy", "same-origin") : h1
         in if not isSensitive
                then h2
                else
                    ("X-Frame-Options", "DENY")
                        : ("Content-Security-Policy", "frame-ancestors 'none'")
                        : filter (\(k, _) -> k /= "X-Frame-Options" && k /= "Content-Security-Policy") h2

hubApp' ::
    SessionManager ->
    ShareStore ->
    UserStore ->
    GalleryStore ->
    HC.Manager ->
    PendingStates ->
    CliAuth ->
    Application
hubApp' sm store users gallery mgr states cliAuth req respond =
    case pathInfo req of
        ["s", slug] ->
            serveShareWithSeo (chromeFrom cfg) store gallery slug respond
        ["robots.txt"] -> serveRobotsTxt cfg respond
        ["llms.txt"] -> serveLlmsTxt cfg gallery store respond
        ["llms-full.txt"] -> serveLlmsFullTxt cfg gallery store respond
        ["gallery", "og.png"] ->
            serveAsset (T.unpack (hcAssetsDir cfg)) "og.png" respond
        ["playground"] ->
            serveWasmPlayground (chromeFrom cfg) (T.unpack (hcAssetsDir cfg)) respond
        ["_hub", "cli-auth"]
            | requestMethod req == methodGet ->
                requireSessionOrLogin sm req respond $ \_ ->
                    cliAuthPage cliAuth req respond
            | otherwise -> notAllowed
        ["_hub", "cli-auth", "start"]
            | requestMethod req == methodPost -> handleCliStart cliAuth req respond
            | otherwise -> notAllowed
        ["_hub", "cli-auth", "poll"]
            | requestMethod req == methodPost -> handleCliPoll cliAuth req respond
            | otherwise -> notAllowed
        ["_hub", "cli-auth", "approve"]
            | requestMethod req == methodPost ->
                requireAuthedSession sm req respond $ \_ ->
                    handleCliApprove cliAuth req respond
            | otherwise -> notAllowed
        ["_hub", "cli-auth", "revoke"]
            | requestMethod req == methodPost -> handleCliRevoke cliAuth req respond
            | otherwise -> notAllowed
        ["_hub", "assets", name] ->
            serveAsset (T.unpack (hcAssetsDir cfg)) name respond
        ["vendor", "fonts", name] ->
            serveAsset (T.unpack (hcAssetsDir cfg) </> "fonts") name respond
        ["gallery"] -> serveGallery cfg gallery store req respond
        ["gallery", "feed.xml"] -> serveFeed cfg gallery store respond
        ["sitemap.xml"] -> serveSitemap cfg gallery store respond
        ["c", cid] -> serveCollection cfg gallery store cid respond
        ["c", cid, n] -> serveCollectionReader cfg gallery store cid n respond
        ["_hub", "source", slug] -> serveSource store slug respond
        ["_hub", "fork", slug]
            | requestMethod req == methodPost ->
                requireSessionOrForkLogin sm slug req respond $ \sess ->
                    let UserId email = sessionUserId sess
                     in serveFork cfg store email slug req respond
        ["_hub", "admin"] -> adminPageRoute
        ("_hub" : "admin" : _) -> adminDispatch sm users gallery store req respond
        ["_hub", "try"]
            | requestMethod req == methodPost -> handleTryLive sm req respond
            | otherwise -> notAllowed
        ["_hub", "wasm"] ->
            serveWasmPlayground (chromeFrom cfg) (T.unpack (hcAssetsDir cfg)) respond
        ["_hub", "publish"]
            | requestMethod req /= methodPost -> notAllowed
            | lookup "mode" (queryString req) == Just (Just "component") ->
                requireAuthedSession sm req respond $ \sess ->
                    if not (originOk cfg req)
                        then respond (jsonError status403 "Cross-origin request rejected.")
                        else handlePublishComponent sm store mgr sess req respond
            | otherwise ->
                requireAuthedSession sm req respond $ \sess ->
                    if not (originOk cfg req)
                        then respond (jsonError status403 "Cross-origin request rejected.")
                        else handlePublish sm store mgr sess req respond
        ["_hub", "use", slug]
            | requestMethod req == methodPost ->
                requireAuthedSession sm req respond $ \sess ->
                    if not (originOk cfg req)
                        then respond (jsonError status403 "Cross-origin request rejected.")
                        else serveUseComponent sm store mgr sess slug req respond
        ["_hub", "shares"] ->
            requireAuthedSession sm req respond $ \sess ->
                handleListShares store sess respond
        ["_hub", "shares", slug]
            | requestMethod req == methodDelete ->
                requireAuthedSession sm req respond $ \sess ->
                    if not (originOk cfg req)
                        then respond (jsonError status403 "Cross-origin request rejected.")
                        else handleDeleteShare store sess slug respond
        _ -> hubDispatch sm store gallery mgr states cliAuth req respond
  where
    cfg = smConfig sm
    notAllowed = respond (jsonError status405 "Method not allowed.")
    adminPageRoute =
        requireAdminPage sm users req respond $
            respond (adminPage (hcAdminContact cfg))

requireSessionOrForkLogin ::
    SessionManager ->
    Text ->
    Request ->
    (Response -> IO ResponseReceived) ->
    (Session -> IO ResponseReceived) ->
    IO ResponseReceived
requireSessionOrForkLogin sm slug req respond k =
    case extractSessionId req of
        Nothing -> noAuth
        Just sid -> lookupBySessionId sm sid >>= maybe noAuth k
  where
    isBrowser =
        maybe False ("text/html" `BS.isInfixOf`) (lookup hAccept (requestHeaders req))
    loginLoc = ("Location", "/_hub/login")
    forkCookie =
        ( "Set-Cookie"
        , "sabela_fork=" <> TE.encodeUtf8 slug <> "; Path=/; Max-Age=600; SameSite=Lax"
        )
    noAuth
        | not isBrowser = respond (jsonError status401 "Not signed in.")
        | validSlug slug = respond (responseLBS status303 [loginLoc, forkCookie] "")
        | otherwise = respond (responseLBS status303 [loginLoc] "")

requireAdminPage ::
    SessionManager ->
    UserStore ->
    Request ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived ->
    IO ResponseReceived
requireAdminPage sm users req respond k =
    requireAdmin sm users req (const (respond loginPage)) (const k)

resolveSession :: SessionManager -> CliAuth -> Request -> IO (Maybe Session)
resolveSession sm cliAuth req =
    case extractSessionId req of
        Just sid -> lookupBySessionId sm sid
        Nothing -> do
            mSid <- resolveCliToken cliAuth req
            maybe (pure Nothing) (lookupBySessionId sm) mSid

hubDispatch ::
    SessionManager ->
    ShareStore ->
    GalleryStore ->
    HC.Manager ->
    PendingStates ->
    CliAuth ->
    Application
hubDispatch sm store gallery mgr states cliAuth req respond =
    let path = rawPathInfo req
        cfg = smConfig sm
     in case path of
            "/_hub/health" ->
                respond $ textResponse status200 "ok"
            "/_hub/login" ->
                handleLogin states cfg req respond
            "/_hub/oauth/callback" ->
                handleOAuthCallback sm mgr states cfg req respond
            "/_hub/logout"
                | lookup "Sec-Fetch-Site" (requestHeaders req) == Just "cross-site" ->
                    respond (jsonError status403 "Cross-site logout rejected.")
                | otherwise -> do
                    case extractSessionId req of
                        Nothing -> pure ()
                        Just sid -> do
                            revokeSessionTokens cliAuth sid
                            mOld <- lookupBySessionId sm sid
                            case mOld of
                                Just s | sessionKind s == Public -> cleanupSession sm sid
                                _ -> pure ()
                    respond (logoutResponse req)
            _ -> do
                mSess <- resolveSession sm cliAuth req
                case mSess of
                    Nothing -> anonymous
                    Just sess ->
                        case sessionState sess of
                            SReady ip ->
                                case sessionKind sess of
                                    Public
                                        | isGuestBlockedPath path ->
                                            respond (jsonError status403 "Sign in to use this feature.")
                                    Public
                                        | isEditorHtmlPath path ->
                                            let idleMin = max 1 (round (gcIdleTimeout (hcGuestConfig cfg)) `div` 60 :: Int)
                                             in proxyWithRetryTransform
                                                    (Just (spliceGuestBanner idleMin))
                                                    mgr
                                                    (hcBackendPort cfg)
                                                    ip
                                                    req
                                                    respond
                                    _ ->
                                        proxyWithRetry mgr (hcBackendPort cfg) ip req respond
                            SStarting ->
                                respond startingPage
                            SStopping -> anonymous
  where
    anonymous
        | rawPathInfo req == "/" =
            serveGallery (smConfig sm) gallery store req respond
        | otherwise = respond loginPage

isEditorHtmlPath :: BS.ByteString -> Bool
isEditorHtmlPath p = p == "/" || p == "/index.html"

-- | Backend endpoints guests may not invoke (AI, chat, host path/URL import).
isGuestBlockedPath :: BS.ByteString -> Bool
isGuestBlockedPath p =
    any
        (`BS.isPrefixOf` p)
        [ "/api/ai/"
        , "/api/chat"
        , "/api/config/ai"
        , "/api/import-path"
        , "/api/import-url"
        ]

handleTryLive :: SessionManager -> Application
handleTryLive sm req respond
    | lookup "Sec-Fetch-Site" (requestHeaders req) == Just "cross-site" =
        respond (jsonError status403 "Cross-site request rejected.")
    | isBadOrigin =
        respond (jsonError status403 "Cross-origin request rejected.")
    | otherwise = do
        mExisting <- case extractSessionId req of
            Nothing -> pure Nothing
            Just sid -> lookupBySessionId sm sid
        case mExisting of
            Just _ -> respond (responseLBS status303 [("Location", "/")] "")
            Nothing -> case smGuestPool sm of
                Nothing ->
                    respond (guestBusyPage "Live guest sandboxes are not enabled on this hub.")
                Just pool -> do
                    sid <- SessionId <$> generateRandomToken
                    res <- claimGuest pool (clientIpOf req) sid
                    case res of
                        Left GuestDisabled ->
                            respond (guestBusyPage "Live guest sandboxes are disabled on this hub.")
                        Left GuestIpLimitReached ->
                            respond
                                ( guestBusyPage
                                    "You already have an active guest sandbox from this network. Sign in for a dedicated workspace."
                                )
                        Left GuestPoolFull ->
                            respond
                                ( guestBusyPage
                                    "All live guest sandboxes are currently in use. Sign in for a dedicated workspace, or try again shortly."
                                )
                        Right claim -> do
                            now <- getCurrentTime
                            let gc = hcGuestConfig (smConfig sm)
                                (slot, st) = case claim of
                                    ClaimedWarm s -> (s, SReady (gsIp s))
                                    ClaimedCold s -> (s, SStarting)
                                sess =
                                    Session
                                        { sessionTaskId = gsTaskId slot
                                        , sessionState = st
                                        , sessionLastActivity = now
                                        , sessionCreatedAt = now
                                        , sessionUserId = guestUserId (gsId slot)
                                        , sessionKind = Public
                                        , sessionIdleOverride = Just (gcIdleTimeout gc)
                                        , sessionMaxLifetime = Just (gcMaxLifetime gc)
                                        }
                            insertSession sm (UserSession sid) sess
                            case claim of
                                ClaimedCold _ -> void (forkIO (void (waitForReady sm sid)))
                                ClaimedWarm _ -> pure ()
                            let SessionId sidText = sid
                            respond $
                                responseLBS
                                    status303
                                    [ ("Location", "/")
                                    ,
                                        ( "Set-Cookie"
                                        , "_sabela_session="
                                            <> TE.encodeUtf8 sidText
                                            <> "; Path=/; HttpOnly; SameSite=Lax"
                                            <> secureAttr req
                                            <> "; Max-Age=3600"
                                        )
                                    ]
                                    ""
  where
    isBadOrigin = case lookup "Origin" (requestHeaders req) of
        Nothing -> False
        Just _ -> not (originOk (smConfig sm) req)

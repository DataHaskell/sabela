{-# LANGUAGE OverloadedStrings #-}

module Hub.Proxy (
    hubApp,
) where

import Control.Concurrent.STM (newTVarIO)
import Control.Exception (Exception, throwIO, try)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hub.Admin.Api (adminDispatch, requireAdmin)
import Hub.Admin.Page (adminPage)
import Hub.Auth (
    PendingStates,
    extractSessionId,
    handleLogin,
    handleOAuthCallback,
    logoutResponse,
    requireSession,
    requireSessionOrLogin,
 )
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
    serveCollection,
    serveCollectionReader,
    serveFeed,
    serveGallery,
    serveSitemap,
    serveSource,
 )
import Hub.Pages (jsonError, loginPage, startingPage, textResponse)
import Hub.Proxy.Forward (proxyWithRetry)
import Hub.Session (
    SessionManager (..),
    lookupBySessionId,
 )
import Hub.Share (ShareStore, validSlug)
import Hub.Shares.Api (
    handleDeleteShare,
    handleListShares,
    handlePublish,
    serveAsset,
    serveShare,
 )
import Hub.Types
import Hub.Users (UserStore)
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
                    total <- atomicModifyIORef' seen (\s -> let s' = s + BS.length chunk in (s', s'))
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
        let h1 = if any ((== "X-Content-Type-Options") . fst) hs then hs else ("X-Content-Type-Options", "nosniff") : hs
            h2 = if any ((== "Referrer-Policy") . fst) h1 then h1 else ("Referrer-Policy", "no-referrer") : h1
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
        ["s", slug] -> serveShare store slug respond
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
                requireSession sm req respond $ \_ ->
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
        ["_hub", "publish"]
            | requestMethod req /= methodPost -> notAllowed
            | lookup "mode" (queryString req) == Just (Just "component") ->
                requireSession sm req respond $ \sess ->
                    if not (originOk cfg req)
                        then respond (jsonError status403 "Cross-origin request rejected.")
                        else handlePublishComponent sm store mgr sess req respond
            | otherwise ->
                requireSession sm req respond $ \sess ->
                    if not (originOk cfg req)
                        then respond (jsonError status403 "Cross-origin request rejected.")
                        else handlePublish sm store mgr sess req respond
        ["_hub", "use", slug]
            | requestMethod req == methodPost ->
                requireSession sm req respond $ \sess ->
                    if not (originOk cfg req)
                        then respond (jsonError status403 "Cross-origin request rejected.")
                        else serveUseComponent sm store mgr sess slug req respond
        ["_hub", "shares"] ->
            requireSession sm req respond $ \sess ->
                handleListShares store sess respond
        ["_hub", "shares", slug]
            | requestMethod req == methodDelete ->
                requireSession sm req respond $ \sess ->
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
                    maybe (pure ()) (revokeSessionTokens cliAuth) (extractSessionId req)
                    respond (logoutResponse req)
            _ -> do
                mSess <- resolveSession sm cliAuth req
                case mSess of
                    Nothing -> anonymous
                    Just sess ->
                        case sessionState sess of
                            SReady ip ->
                                proxyWithRetry mgr (hcBackendPort cfg) ip req respond
                            SStarting ->
                                respond startingPage
                            SStopping -> anonymous
  where
    anonymous
        | rawPathInfo req == "/" =
            serveGallery (smConfig sm) gallery store req respond
        | otherwise = respond loginPage

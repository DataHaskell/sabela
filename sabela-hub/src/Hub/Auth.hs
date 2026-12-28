{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Hub.Auth (
    PendingStates,
    csrfStateTtl,
    secureAttr,
    dropExpiredStates,
    extractSessionId,
    parseCookies,
    requireSession,
    requireAuthedSession,
    requireSessionOrLogin,
    handleLogin,
    handleOAuthCallback,
    logoutResponse,
) where

import Control.Concurrent.STM (
    TVar,
    atomically,
    modifyTVar',
    readTVar,
    readTVarIO,
    writeTVar,
 )
import Control.Exception (SomeException, try)
import Control.Monad (join)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import System.IO (hPutStrLn, stderr)
import Hub.Allowlist (checkAllowed)
import Hub.Guest (migrateGuestWorkspace, parseGuestUserId)
import Hub.OAuth (exchangeCodeForEmail, generateRandomToken, googleAuthUrl)
import Hub.Pages (jsonError, textResponse)
import Hub.Session (
    SessionManager (..),
    cleanupSession,
    lookupBySessionId,
    startSessionAsync,
 )
import Hub.Types
import qualified Network.HTTP.Client as HC
import Network.HTTP.Types
import Network.Wai

type PendingStates = TVar (Map.Map Text (UTCTime, Maybe Text))

csrfStateTtl :: NominalDiffTime
csrfStateTtl = 600

secureAttr :: Request -> BS.ByteString
secureAttr req
    | lookup "X-Forwarded-Proto" (requestHeaders req) == Just "https" = "; Secure"
    | otherwise = ""

dropExpiredStates ::
    UTCTime ->
    Map.Map Text (UTCTime, Maybe Text) ->
    Map.Map Text (UTCTime, Maybe Text)
dropExpiredStates now = Map.filter ((< csrfStateTtl) . diffUTCTime now . fst)

requireSession ::
    SessionManager ->
    Request ->
    (Response -> IO ResponseReceived) ->
    (Session -> IO ResponseReceived) ->
    IO ResponseReceived
requireSession sm req respond k =
    case extractSessionId req of
        Nothing -> respond $ jsonError status401 "Not signed in."
        Just sid -> do
            mSess <- lookupBySessionId sm sid
            maybe (respond $ jsonError status401 "Not signed in.") k mSess

-- | Like 'requireSession', but rejects temporary guest ('Public') sessions with 403.
requireAuthedSession ::
    SessionManager ->
    Request ->
    (Response -> IO ResponseReceived) ->
    (Session -> IO ResponseReceived) ->
    IO ResponseReceived
requireAuthedSession sm req respond k =
    requireSession sm req respond $ \sess ->
        case sessionKind sess of
            Authed -> k sess
            Public -> respond $ jsonError status403 "Sign in to use this feature."

requireSessionOrLogin ::
    SessionManager ->
    Request ->
    (Response -> IO ResponseReceived) ->
    (Session -> IO ResponseReceived) ->
    IO ResponseReceived
requireSessionOrLogin sm req respond k =
    case extractSessionId req of
        Nothing -> respond (loginRedirect req)
        Just sid -> do
            mSess <- lookupBySessionId sm sid
            case mSess of
                Just sess | sessionKind sess == Authed -> k sess
                _ -> respond (loginRedirect req)

loginRedirect :: Request -> Response
loginRedirect req =
    responseLBS
        status302
        [("Location", "/_hub/login?next=" <> urlEncode True dest)]
        ""
  where
    dest = rawPathInfo req <> rawQueryString req

extractSessionId :: Request -> Maybe SessionId
extractSessionId req = do
    cookieHeader <- lookup "Cookie" (requestHeaders req)
    let cookies = parseCookies cookieHeader
    val <- lookup "_sabela_session" cookies
    if BS.null val then Nothing else Just $ SessionId (TE.decodeUtf8 val)

parseCookies :: BS.ByteString -> [(BS.ByteString, BS.ByteString)]
parseCookies = map parsePair . B8.split ';'
  where
    parsePair s =
        let stripped = B8.dropWhile (== ' ') s
         in case B8.break (== '=') stripped of
                (name, rest)
                    | BS.null rest -> (name, "")
                    | otherwise -> (name, B8.drop 1 rest)

handleOAuthCallback ::
    SessionManager -> HC.Manager -> PendingStates -> HubConfig -> Application
handleOAuthCallback sm mgr states cfg req respond = do
    let params = queryString req
        mCode = join $ lookup "code" params
        mState = join $ lookup "state" params
    case (mCode, mState) of
        (Just code, Just state) -> do
            pending <- readTVarIO states
            now <- getCurrentTime
            let stateText = TE.decodeUtf8 state
                mEntry = Map.lookup stateText pending
                dest = case mEntry of
                    Just (_, Just n) -> n
                    _ -> "/"
                valid = case mEntry of
                    Just (t, _) -> diffUTCTime now t < csrfStateTtl
                    Nothing -> False
            if not valid
                then respond $ textResponse status400 "Invalid or expired state parameter"
                else do
                    atomically $ modifyTVar' states $ Map.delete stateText
                    result <-
                        try (exchangeCodeForEmail mgr cfg (TE.decodeUtf8 code)) ::
                            IO (Either SomeException (Either Text Text))
                    case result of
                        Right (Right email) -> do
                            let norm = normalizeEmail email
                            allowed <- checkAllowed (hcAllowlistFile cfg) norm
                            if not allowed
                                then
                                    respond $
                                        textResponse
                                            status403
                                            "This Sabela hub is invite-only. Ask the operator for access."
                                else do
                                    migrateGuestIfPresent sm cfg req norm
                                    sid <- SessionId <$> generateRandomToken
                                    let uid = UserId norm
                                    startSessionAsync sm sid uid
                                    let SessionId sidText = sid
                                    respond $
                                        responseLBS
                                            status302
                                            [ ("Location", TE.encodeUtf8 dest)
                                            ,
                                                ( "Set-Cookie"
                                                , "_sabela_session="
                                                    <> TE.encodeUtf8 sidText
                                                    <> "; Path=/; HttpOnly; SameSite=Lax"
                                                    <> secureAttr req
                                                    <> "; Max-Age=2592000"
                                                )
                                            ]
                                            ""
                        Right (Left err) -> do
                            hPutStrLn stderr ("[hub] OAuth error: " ++ T.unpack err)
                            respond $ textResponse status500 "Authentication failed. Please try again."
                        Left e -> do
                            hPutStrLn stderr ("[hub] OAuth exception: " ++ show e)
                            respond $ textResponse status500 "Authentication failed. Please try again."
        _ ->
            respond $ textResponse status400 "Missing code or state parameter"

maxPendingStates :: Int
maxPendingStates = 2000

handleLogin :: PendingStates -> HubConfig -> Application
handleLogin states cfg req respond = do
    state <- generateRandomToken
    now <- getCurrentTime
    let mNext = safeNext (join (lookup "next" (queryString req)))
    accepted <- atomically $ do
        cur <- dropExpiredStates now <$> readTVar states
        if Map.size cur >= maxPendingStates
            then pure False
            else writeTVar states (Map.insert state (now, mNext) cur) >> pure True
    if not accepted
        then respond $ textResponse status429 "Too many pending logins; please retry shortly."
        else do
            let url = googleAuthUrl cfg state
            respond $
                responseLBS
                    status302
                    [("Location", TE.encodeUtf8 url)]
                    ""

safeNext :: Maybe BS.ByteString -> Maybe Text
safeNext mbs = do
    bs <- mbs
    let t = TE.decodeUtf8With lenientDecode bs
    if "/" `T.isPrefixOf` t
        && not ("//" `T.isPrefixOf` t)
        && not ("/\\" `T.isPrefixOf` t)
        then Just t
        else Nothing

logoutResponse :: Request -> Response
logoutResponse req =
    responseLBS
        status302
        [ ("Location", "/")
        ,
            ( "Set-Cookie"
            , "_sabela_session=; Path=/; HttpOnly; SameSite=Lax"
                <> secureAttr req
                <> "; Max-Age=0"
            )
        ]
        ""

migrateGuestIfPresent :: SessionManager -> HubConfig -> Request -> Text -> IO ()
migrateGuestIfPresent sm cfg req email =
    case extractSessionId req of
        Nothing -> pure ()
        Just oldSid -> do
            mOld <- lookupBySessionId sm oldSid
            case mOld of
                Just sess | sessionKind sess == Public -> do
                    case parseGuestUserId (sessionUserId sess) of
                        Nothing -> pure ()
                        Just gid -> do
                            copied <- migrateGuestWorkspace cfg gid email
                            hPutStrLn stderr $
                                "[hub] Migrated "
                                    ++ show copied
                                    ++ " file(s) from guest "
                                    ++ T.unpack gid
                                    ++ " to "
                                    ++ T.unpack email
                    cleanupSession sm oldSid
                _ -> pure ()

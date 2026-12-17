{-# LANGUAGE OverloadedStrings #-}

{- | Top-level WAI application builder and middleware pipeline.
Routes are defined as grouped 'NamedRoutes' records in 'Sabela.Web.Routes.Types'
and wired to 'ServerEnv' service handles in 'Sabela.Web.Routes'.
-}
module Sabela.Server (
    mkApp,
    mkAppFromEnv,
    newApp,
    checkBearer,
    isAiApi,
    proseMarker,
    cellsToSegments,
    splitProseSegments,
    safeUploadName,
    mimeIndicator,
    textToMime,
) where

import Control.Exception (Exception, throwIO, try)
import Control.Monad (when)
import Data.Aeson (encode)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Set (Set)
import Data.Text (Text)
import Network.HTTP.Client (Manager)
import Network.HTTP.Types (hContentType, status401)
import Network.Wai (
    Application,
    Middleware,
    RequestBodyLength (..),
    getRequestBodyChunk,
    pathInfo,
    requestBodyLength,
    requestHeaders,
    responseLBS,
    setRequestBodyChunks,
 )

import qualified Sabela.AI.Store as AI
import Sabela.AI.TypeOriginProbe (facadeClaims)
import qualified Sabela.AI.Types as AI
import qualified Sabela.Anthropic.Types as AI (cancel)
import Sabela.Api (errorJson)
import Sabela.Handlers (ReactiveNotebook)
import Sabela.Server.Access (checkBearer)
import Sabela.Server.Notebook (
    cellsToSegments,
    mimeIndicator,
    proseMarker,
    splitProseSegments,
    textToMime,
 )
import Sabela.Server.Static (safeUploadName)
import Sabela.State (
    App (..),
    getAIStore,
    registerOnReset,
    registerOriginsHook,
 )
import qualified Sabela.State as State
import Sabela.Web.Env (ServerEnv, mkServerEnv)
import Sabela.Web.Routes (serveSabela)
import Sabela.Web.Security (securityMiddleware)

maxBodySize :: Int
maxBodySize = 10 * 1024 * 1024

newApp ::
    FilePath -> Set Text -> Maybe Manager -> Maybe Text -> [FilePath] -> IO App
newApp workDir globalDeps mHttpMgr mAiToken localPkgs = do
    app <- State.newApp workDir globalDeps mHttpMgr mAiToken localPkgs
    registerOnReset app (cleanupAI app)
    registerOriginsHook app (facadeClaims app)
    pure app

cleanupAI :: App -> Bool -> IO ()
cleanupAI app fullReset = do
    mStore <- getAIStore app
    case mStore of
        Nothing -> pure ()
        Just store -> do
            mTurn <- AI.getCurrentTurn store
            case mTurn of
                Just turn -> AI.cancel (AI.turnCancel turn)
                Nothing -> pure ()
            AI.clearScratchpad store
            when fullReset $ do
                AI.clearConversation store
                AI.revertAllPendingEdits store

mkApp :: App -> ReactiveNotebook -> Application
mkApp app rn = mkAppFromEnv (appAiToken app) (mkServerEnv app rn)

mkAppFromEnv :: Maybe Text -> ServerEnv -> Application
mkAppFromEnv mToken env =
    securityMiddleware $
        aiAuthMiddleware mToken $
            limitRequestBody maxBodySize $
                serveSabela env

aiAuthMiddleware :: Maybe Text -> Middleware
aiAuthMiddleware Nothing baseApp req sendResp = baseApp req sendResp
aiAuthMiddleware (Just tok) baseApp req sendResp
    | isAiApi (pathInfo req) =
        if checkBearer tok (requestHeaders req)
            then baseApp req sendResp
            else sendResp unauthorized
    | otherwise = baseApp req sendResp
  where
    unauthorized =
        responseLBS
            status401
            [(hContentType, "application/json")]
            (encode (errorJson "Missing or invalid bearer token"))

isAiApi :: [Text] -> Bool
isAiApi ("api" : "ai" : _) = True
isAiApi ("api" : "chat" : _) = True
isAiApi ["api", "config", "ai"] = True
isAiApi _ = False

data BodyTooLargeException = BodyTooLargeException
    deriving (Show)

instance Exception BodyTooLargeException

limitRequestBody :: Int -> Application -> Application
limitRequestBody sizeLimit innerApp req sendResp =
    case requestBodyLength req of
        KnownLength len
            | fromIntegral len > sizeLimit -> sendResp tooLarge
        _ -> do
            seenRef <- newIORef (0 :: Int)
            let origRead = getRequestBodyChunk req
                boundedRead = do
                    chunk <- origRead
                    let n = BS.length chunk
                    total <- atomicModifyIORef' seenRef (\s -> let s' = s + n in (s', s'))
                    if total > sizeLimit
                        then throwIO BodyTooLargeException
                        else pure chunk
                req' = setRequestBodyChunks boundedRead req
            eRes <- try (innerApp req' sendResp)
            case eRes of
                Right r -> pure r
                Left BodyTooLargeException -> sendResp tooLarge
  where
    tooLarge =
        responseLBS status413 [(hContentType, "text/plain")] "Request body too large"
    status413 = toEnum 413

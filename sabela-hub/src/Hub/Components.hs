{-# LANGUAGE OverloadedStrings #-}

{- | Components on the hub: a published component is a share whose page
shows the module and whose source is the bundle; "Use in my workspace"
installs that bundle into the signed-in user's own notebook server.
-}
module Hub.Components (
    handlePublishComponent,
    serveUseComponent,
    componentPage,
) where

import Control.Exception (SomeException, try)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe)
import Data.Char (isAlphaNum)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import qualified Network.HTTP.Client as HC
import Network.HTTP.Types
import Network.Wai

import Hub.OAuth (generateRandomToken)
import Hub.Pages (jsonError, jsonResponse)
import Hub.Session (SessionManager (..), logHub)
import Hub.Share (
    Share (..),
    ShareStore,
    lookupShareSource,
    publishShareRaw,
    scrubSecrets,
    validSlug,
 )
import Hub.Theme (htmlDocument, shell, toolbar)
import Hub.Types

-- | @POST /_hub/publish?mode=component&module=Components.X@.
handlePublishComponent ::
    SessionManager ->
    ShareStore ->
    HC.Manager ->
    Session ->
    Request ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
handlePublishComponent sm store mgr sess req respond =
    case (sessionState sess, moduleParam) of
        (_, Nothing) -> respond (jsonError status400 "module is required")
        (SReady ip, Just m) -> do
            fetched <-
                try (getBackend mgr port ip ("/api/components/bundle?module=" <> m)) ::
                    IO (Either SomeException (Either Text BL.ByteString))
            case fetched of
                Left e ->
                    respond
                        (jsonError status502 ("Could not reach your notebook: " <> T.pack (show e)))
                Right (Left err) -> respond (jsonError status502 err)
                Right (Right body) -> case decode body of
                    Nothing -> respond (jsonError status502 "Your notebook returned no component bundle.")
                    Just bundle -> case scrubSecrets (TE.decodeUtf8 (BL.toStrict body)) of
                        Just reason ->
                            respond
                                ( jsonError
                                    status400
                                    ("Refusing to publish: the component appears to contain " <> reason <> ".")
                                )
                        Nothing -> do
                            slug <- generateRandomToken
                            now <- getCurrentTime
                            let share =
                                    Share
                                        { shareSlug = slug
                                        , shareOwner = email
                                        , shareMode = ExpComponent
                                        , shareCreatedAt = T.pack (iso8601Show now)
                                        , shareTitle = fromMaybe m (field "cbModule" bundle)
                                        }
                            publishShareRaw
                                store
                                share
                                (componentPage share bundle)
                                (Just (TE.decodeUtf8 (BL.toStrict (encode bundle))))
                            logHub (email <> " published component /s/" <> slug)
                            respond
                                (jsonResponse status200 (object ["slug" .= slug, "url" .= ("/s/" <> slug)]))
        _ ->
            respond
                (jsonError status409 "Your notebook is still starting; try again in a moment.")
  where
    UserId email = sessionUserId sess
    port = hcBackendPort (smConfig sm)
    moduleParam = case lookup "module" (queryString req) of
        Just (Just bs) ->
            let m = TE.decodeUtf8With lenientDecode bs
             in if validModuleName m then Just m else Nothing
        _ -> Nothing

validModuleName :: Text -> Bool
validModuleName m =
    not (T.null m)
        && all segOk (T.splitOn "." m)
  where
    segOk s = not (T.null s) && T.all (\c -> isAlphaNum c || c == '_') s

-- | @POST /_hub/use/<slug>@: install the bundle into the signed-in user's server.
serveUseComponent ::
    SessionManager ->
    ShareStore ->
    HC.Manager ->
    Session ->
    Text ->
    Request ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
serveUseComponent sm store mgr sess slug req respond
    | not (validSlug slug) = respond notUsable
    | otherwise = do
        mBundle <- lookupShareSource store slug
        case (mBundle, sessionState sess) of
            (Nothing, _) -> respond notUsable
            (_, SStarting) ->
                respond
                    (jsonError status409 "Your notebook is still starting; try again in a moment.")
            (Just raw, SReady ip) -> case decode (BL.fromStrict raw) :: Maybe Value of
                Nothing -> respond notUsable
                Just bundle -> do
                    let body = encode (object ["irBundle" .= bundle, "irOverwrite" .= overwrite])
                    posted <-
                        try (postBackend mgr port ip "/api/components/install" body) ::
                            IO (Either SomeException (Either Text BL.ByteString))
                    case posted of
                        Left e ->
                            respond
                                (jsonError status502 ("Could not reach your notebook: " <> T.pack (show e)))
                        Right (Left err) -> respond (jsonError status409 err)
                        Right (Right _) ->
                            respond $
                                if wantsHtml
                                    then
                                        responseLBS status303 [("Location", "/?installed=" <> TE.encodeUtf8 slug)] ""
                                    else jsonResponse status200 (object ["installed" .= slug])
            _ -> respond notUsable
  where
    port = hcBackendPort (smConfig sm)
    notUsable = jsonError status404 "That share is not a component."
    overwrite = lookup "overwrite" (queryString req) == Just (Just "1")
    wantsHtml =
        maybe False ("text/html" `BS.isInfixOf`) (lookup hAccept (requestHeaders req))

getBackend ::
    HC.Manager -> Int -> TaskIp -> Text -> IO (Either Text BL.ByteString)
getBackend mgr port (TaskIp ip) path = do
    initReq <-
        HC.parseRequest ("http://" <> T.unpack ip <> ":" <> show port <> T.unpack path)
    run mgr initReq{HC.responseTimeout = HC.responseTimeoutMicro 30000000}

postBackend ::
    HC.Manager ->
    Int ->
    TaskIp ->
    Text ->
    BL.ByteString ->
    IO (Either Text BL.ByteString)
postBackend mgr port (TaskIp ip) path body = do
    initReq <-
        HC.parseRequest ("http://" <> T.unpack ip <> ":" <> show port <> T.unpack path)
    run
        mgr
        initReq
            { HC.method = "POST"
            , HC.requestHeaders = [(hContentType, "application/json")]
            , HC.requestBody = HC.RequestBodyLBS body
            , HC.responseTimeout = HC.responseTimeoutMicro 30000000
            }

run :: HC.Manager -> HC.Request -> IO (Either Text BL.ByteString)
run mgr req = do
    resp <- HC.httpLbs req mgr
    let st = HC.responseStatus resp
    pure $
        if statusIsSuccessful st
            then Right (HC.responseBody resp)
            else
                Left
                    ( "your notebook answered HTTP "
                        <> T.pack (show (statusCode st))
                        <> ": "
                        <> T.take 300 (TE.decodeUtf8 (BL.toStrict (HC.responseBody resp)))
                    )

field :: Text -> Value -> Maybe Text
field k (Object o) = case KM.lookup (Key.fromText k) o of
    Just (String s) -> Just s
    _ -> Nothing
field _ _ = Nothing

fields :: Text -> Value -> [Text]
fields k (Object o) = case KM.lookup (Key.fromText k) o of
    Just (Array xs) -> [s | String s <- foldr (:) [] xs]
    _ -> []
fields _ _ = []

{- | The share page: what the component is, what it exports, its source, and
a button that installs it into the reader's own workspace.
-}
componentPage :: Share -> Value -> Text
componentPage share bundle =
    htmlDocument (esc m <> " · Sabela component") "" componentCss $
        toolbar (esc m) "<a class=\"btn\" href=\"/gallery\">Gallery</a>"
            <> shell
                ""
                ( T.concat
                    [ "<div class=\"head\"><div><h1>" <> esc m <> "</h1>"
                    , "<p class=\"sub\">" <> esc purpose <> "</p></div>"
                    , "<form method=\"post\" action=\"/_hub/use/"
                        <> shareSlug share
                        <> "\"><button class=\"btn primary\" type=\"submit\">Use in my workspace</button></form></div>"
                    , "<div class=\"exports\">"
                        <> T.concat ["<span><code>" <> esc e <> "</code></span>" | e <- exports]
                        <> "</div>"
                    , if null deps
                        then ""
                        else
                            "<p class=\"sub\">This component depends on "
                                <> esc (T.intercalate ", " deps)
                                <> "</p>"
                    , "<div class=\"card\"><pre><code>" <> esc source <> "</code></pre></div>"
                    , "<p class=\"sub\">Installs <code>components/"
                        <> esc (T.replace "." "/" m)
                        <> ".hs</code> into your workspace; then <code>import "
                        <> esc m
                        <> "</code> in any notebook.</p>"
                    , "<p class=\"sub\">Published by "
                        <> esc (shareOwner share)
                        <> " · <a href=\"/_hub/source/"
                        <> shareSlug share
                        <> "\">bundle.json</a></p>"
                    ]
                )
  where
    m = fromMaybe (shareTitle share) (field "cbModule" bundle)
    purpose = fromMaybe "" (field "cbPurpose" bundle)
    source = fromMaybe "" (field "cbSource" bundle)
    exports = fields "cbExports" bundle
    deps = fields "cbDeps" bundle
    esc =
        T.concatMap
            ( \c -> case c of
                '<' -> "&lt;"
                '>' -> "&gt;"
                '&' -> "&amp;"
                '"' -> "&quot;"
                _ -> T.singleton c
            )

componentCss :: Text
componentCss =
    ".head{display:flex;flex-wrap:wrap;align-items:flex-start;justify-content:space-between;gap:1rem}"
        <> ".exports{display:flex;flex-wrap:wrap;gap:.375rem;margin:1rem 0 .25rem}"
        <> ".exports span{padding:.125rem .5rem;border:1px solid var(--border);border-radius:var(--radius-sm);background:var(--bg-cell);color:var(--fg-bright)}"
        <> "pre{padding:.875rem 1rem;overflow:auto;font-size:.8125rem;line-height:1.55;color:var(--fg-bright)}"
        <> ".card+.sub{margin-top:1rem}"

{-# LANGUAGE OverloadedStrings #-}

{- | HTTP security middleware following MDN CORS, CSP, and Web Security guides.
Enforces same-origin CORS/Fetch-Metadata protection on @/api/*@, SHA-256
hash-locked CSP on the IDE shell (no @'unsafe-inline'@ scripts), sandbox CSP on
@/api/asset@, and defense-in-depth headers on every response.
-}
module Sabela.Web.Security (
    securityMiddleware,
    isSameOrigin,
    isAllowedHost,
    extractInlineScripts,
    inlineScriptHashes,
    indexCspHeader,
    apiCspHeader,
    assetCspHeader,
    sandboxFrameCspHeader,
    allowedIframeScriptOrigins,
) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (encode)
import Data.ByteArray.Encoding (Base (Base64), convertToBase)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isDigit, toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Network.HTTP.Types (
    Header,
    HeaderName,
    ResponseHeaders,
    hContentType,
    methodOptions,
    status403,
 )
import Network.Wai (
    Middleware,
    Request,
    mapResponseHeaders,
    pathInfo,
    requestHeaderHost,
    requestHeaders,
    requestMethod,
    responseLBS,
 )

import Sabela.Api (errorJson)
import Sabela.Server.Static (indexHtml)

-- | WAI middleware enforcing loopback Host, same-origin API, and MDN headers.
securityMiddleware :: Middleware
securityMiddleware baseApp req sendResp
    | isDisallowedHost req =
        sendResp (withHeaders req forbiddenHostResponse)
    | isApiPath (pathInfo req) && isCrossOriginApi req =
        sendResp (withHeaders req forbiddenResponse)
    | otherwise =
        baseApp req (sendResp . withHeaders req)
  where
    forbiddenHostResponse =
        responseLBS
            status403
            [(hContentType, "application/json")]
            (encode (errorJson "Disallowed Host header"))
    forbiddenResponse =
        responseLBS
            status403
            [(hContentType, "application/json")]
            (encode (errorJson "Cross-origin request denied"))
    withHeaders r = mapResponseHeaders (addMissingHeaders (securityHeadersFor (pathInfo r)))

isDisallowedHost :: Request -> Bool
isDisallowedHost req = maybe False (not . isAllowedHost) (requestHeaderHost req)

-- | Allows only loopback Host headers (localhost, 127.0.0.1, [::1]) + optional port.
isAllowedHost :: BS.ByteString -> Bool
isAllowedHost rawHost =
    let h = BS8.map toLower rawHost
     in case BS.stripPrefix "[::1]" h of
            Just rest -> isOptionalPort rest
            Nothing ->
                let (name, rest) = BS8.break (== ':') h
                 in (name == "localhost" || name == "127.0.0.1") && isOptionalPort rest
  where
    isOptionalPort rest
        | BS.null rest = True
        | Just p <- BS.stripPrefix ":" rest = not (BS.null p) && BS8.all isDigit p
        | otherwise = False

isApiPath :: [Text] -> Bool
isApiPath ("api" : _) = True
isApiPath _ = False

-- | Rejects cross-site Fetch Metadata and cross-origin browser API calls.
isCrossOriginApi :: Request -> Bool
isCrossOriginApi req =
    isCrossSiteFetch || isForbiddenOrigin || isCrossOriginPreflight
  where
    hdrs = requestHeaders req
    mOrigin = lookup "Origin" hdrs
    mFetchSite = lookup "Sec-Fetch-Site" hdrs
    mHost = requestHeaderHost req
    isCrossSiteFetch = mFetchSite == Just "cross-site"
    isForbiddenOrigin = case mOrigin of
        Nothing -> False
        Just origin -> not (maybe False (isSameOrigin origin) mHost)
    isCrossOriginPreflight =
        requestMethod req == methodOptions
            && maybe True (\o -> not (maybe False (isSameOrigin o) mHost)) mOrigin

-- | True when an @Origin@ header matches the request's @Host@ header.
isSameOrigin :: BS.ByteString -> BS.ByteString -> Bool
isSameOrigin rawOrigin rawHost =
    case stripScheme (lowerBS (stripTrailingSlash rawOrigin)) of
        Just (defPort, originHost) ->
            stripDefaultPort defPort originHost
                == stripDefaultPort defPort (lowerBS rawHost)
        Nothing -> False
  where
    lowerBS = BS8.map toLower
    stripTrailingSlash bs = fromMaybe bs (BS.stripSuffix "/" bs)
    stripScheme bs
        | Just rest <- BS.stripPrefix "http://" bs = Just (":80", rest)
        | Just rest <- BS.stripPrefix "https://" bs = Just (":443", rest)
        | otherwise = Nothing
    stripDefaultPort port bs = fromMaybe bs (BS.stripSuffix port bs)

-- | Extracts exact bodies of bare @<script>...</script>@ blocks in HTML.
extractInlineScripts :: BS.ByteString -> [BS.ByteString]
extractInlineScripts = go
  where
    openTag = "<script>"
    closeTag = "</script>"
    go bs =
        let (_, afterOpen) = BS.breakSubstring openTag bs
         in if BS.null afterOpen
                then []
                else
                    let bodyStart = BS.drop (BS.length openTag) afterOpen
                        (body, afterClose) = BS.breakSubstring closeTag bodyStart
                     in if BS.null afterClose
                            then []
                            else body : go (BS.drop (BS.length closeTag) afterClose)

-- | Computes CSP @'sha256-...'@ directives for all inline scripts in HTML.
inlineScriptHashes :: BS.ByteString -> [BS.ByteString]
inlineScriptHashes = map hashScript . extractInlineScripts
  where
    hashScript body =
        let digest = hash (normalizeNewlines body) :: Digest SHA256
         in "'sha256-" <> convertToBase Base64 digest <> "'"

normalizeNewlines :: BS.ByteString -> BS.ByteString
normalizeNewlines bs = case BS.breakSubstring "\r\n" bs of
    (before, rest)
        | BS.null rest -> BS8.map (\c -> if c == '\r' then '\n' else c) before
        | otherwise ->
            BS8.map (\c -> if c == '\r' then '\n' else c) before
                <> "\n"
                <> normalizeNewlines (BS.drop 2 rest)

-- | Strict hash-based CSP for the IDE shell (no @'unsafe-inline'@ scripts).
indexCspHeader :: BS.ByteString
indexCspHeader =
    BS.intercalate
        "; "
        [ "default-src 'self'"
        , "base-uri 'none'"
        , "object-src 'none'"
        , "frame-ancestors 'none'"
        , "form-action 'self'"
        , "connect-src 'self'"
        , BS.intercalate
            " "
            ( ["script-src", "'self'"]
                ++ inlineScriptHashes indexHtml
                ++ ["https://cdnjs.cloudflare.com", "https://cdn.jsdelivr.net"]
            )
        , "style-src 'self' 'unsafe-inline' https://cdn.jsdelivr.net https://fonts.googleapis.com"
        , "font-src 'self' data: https://cdn.jsdelivr.net https://fonts.gstatic.com"
        , "img-src 'self' data: blob: https:"
        , "frame-src 'self' blob: data:"
        ]

viewCspHeader :: BS.ByteString
viewCspHeader =
    BS.intercalate
        "; "
        [ "default-src 'self'"
        , "base-uri 'none'"
        , "object-src 'none'"
        , "frame-ancestors 'none'"
        , "form-action 'self'"
        , "connect-src 'self'"
        , "script-src 'self' 'unsafe-inline' https://cdnjs.cloudflare.com https://cdn.jsdelivr.net"
        , "style-src 'self' 'unsafe-inline' https://cdn.jsdelivr.net https://fonts.googleapis.com"
        , "font-src 'self' data: https://cdn.jsdelivr.net https://fonts.gstatic.com"
        , "img-src 'self' data: blob: https:"
        , "frame-src 'self' blob: data:"
        ]

-- | CSP for JSON/SSE API responses (disables active content if navigated to).
apiCspHeader :: BS.ByteString
apiCspHeader = "default-src 'none'; frame-ancestors 'none'"

-- | Sandbox CSP for user workspace assets (neutralizes SVG script XSS).
assetCspHeader :: BS.ByteString
assetCspHeader =
    "default-src 'none'; img-src 'self' data:; style-src 'unsafe-inline'; frame-ancestors 'none'; sandbox"

-- | Explicit HTTPS CDN allow-list permitted in output iframe @script-src@.
allowedIframeScriptOrigins :: [BS.ByteString]
allowedIframeScriptOrigins =
    [ "https://cdnjs.cloudflare.com"
    , "https://cdn.jsdelivr.net"
    , "https://esm.sh"
    ]

{- | CSP for @/sandbox-frame@, the host page of output iframes. Inline scripts
and @blob:@ ES modules are allowed here (never in the shell); @sandbox@ keeps
the page opaque-origin and @connect-src 'none'@ blocks data exfiltration.
-}
sandboxFrameCspHeader :: BS.ByteString
sandboxFrameCspHeader =
    BS.intercalate
        "; "
        [ "default-src 'self' data: blob:"
        , "script-src 'self' 'unsafe-inline' 'unsafe-eval' blob: http://localhost:* http://127.0.0.1:* http://[::1]:* "
            <> BS.intercalate " " allowedIframeScriptOrigins
        , "style-src 'self' 'unsafe-inline' http://localhost:* http://127.0.0.1:* http://[::1]:* https://cdn.jsdelivr.net https://fonts.googleapis.com"
        , "font-src 'self' data: http://localhost:* http://127.0.0.1:* http://[::1]:* https://cdn.jsdelivr.net https://fonts.gstatic.com"
        , "img-src 'self' data: blob: http://localhost:* http://127.0.0.1:* http://[::1]:* https:"
        , "connect-src 'none'"
        , "form-action 'none'"
        , "base-uri 'none'"
        , "object-src 'none'"
        , "frame-ancestors 'self'"
        , "sandbox allow-scripts"
        ]

securityHeadersFor :: [Text] -> [Header]
securityHeadersFor segs =
    [ ("X-Content-Type-Options", "nosniff")
    , ("Referrer-Policy", "no-referrer")
    , ("X-Frame-Options", frameOptions segs)
    , ("Cross-Origin-Opener-Policy", "same-origin")
    , ("Cross-Origin-Resource-Policy", corpFor segs)
    , ("Permissions-Policy", "camera=(), microphone=(), geolocation=()")
    , ("Content-Security-Policy", cspFor segs)
    ]
  where
    cspFor ("sandbox-frame" : _) = sandboxFrameCspHeader
    cspFor ("api" : "asset" : _) = assetCspHeader
    cspFor ("api" : _) = apiCspHeader
    cspFor ("dashboard" : _) = viewCspHeader
    cspFor ("slideshow" : _) = viewCspHeader
    cspFor _ = indexCspHeader

frameOptions :: [Text] -> BS.ByteString
frameOptions ("sandbox-frame" : _) = "SAMEORIGIN"
frameOptions _ = "DENY"

corpFor :: [Text] -> BS.ByteString
corpFor ("vendor" : _) = "cross-origin"
corpFor ("api" : "asset" : _) = "cross-origin"
corpFor _ = "same-origin"

addMissingHeaders :: [Header] -> ResponseHeaders -> ResponseHeaders
addMissingHeaders extras existing =
    existing ++ [h | h@(k, _) <- extras, not (hasHeader k existing)]
  where
    hasHeader :: HeaderName -> ResponseHeaders -> Bool
    hasHeader k = any ((== k) . fst)

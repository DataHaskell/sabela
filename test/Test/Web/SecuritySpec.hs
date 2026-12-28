{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Arrange-Act-Assert stewards for Sabela's MDN CORS, CSP, Fetch Metadata,
and defense-in-depth HTTP security headers ('Sabela.Web.Security').
-}
module Test.Web.SecuritySpec (spec) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Set as Set
import qualified Data.Text as T
import Network.HTTP.Types (
    Header,
    ResponseHeaders,
    hContentType,
    methodGet,
    methodOptions,
    methodPost,
    status200,
    status401,
    status403,
 )
import Network.Wai (
    Application,
    Request (..),
    RequestBodyLength (..),
    defaultRequest,
    responseToStream,
    setRequestBodyChunks,
 )
import Network.Wai.Internal (ResponseReceived (..))
import Sabela.Handlers (setupReactive)
import Sabela.Server (isAiApi, mkApp, newApp)
import Sabela.Server.Import (isSafeRemoteUrl)
import Sabela.Server.ImportPath (containerPath)
import Sabela.Web.Security (
    extractInlineScripts,
    indexCspHeader,
    inlineScriptHashes,
    isAllowedHost,
    isSameOrigin,
    allowedIframeScriptOrigins,
    sandboxFrameCspHeader,
 )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

callWaiWith ::
    Application ->
    BS.ByteString ->
    [T.Text] ->
    [Header] ->
    LBS.ByteString ->
    IO (Int, ResponseHeaders, LBS.ByteString)
callWaiWith app method segs hdrs body = do
    chunksRef <- newIORef (LBS.toChunks body)
    let popChunk = atomicModifyIORef' chunksRef $ \case
            [] -> ([], BS.empty)
            (x : xs) -> (xs, x)
        req =
            setRequestBodyChunks popChunk $
                defaultRequest
                    { requestMethod = method
                    , pathInfo = segs
                    , requestHeaders = (hContentType, "application/json") : hdrs
                    , requestHeaderHost = lookup "Host" hdrs
                    , requestBodyLength = KnownLength (fromIntegral (LBS.length body))
                    }
    outVar <- newEmptyMVar
    _ <- app req $ \res -> do
        let (st, resHdrs, withBody) = responseToStream res
        accRef <- newIORef mempty
        withBody $ \streamBody ->
            streamBody
                (\b -> atomicModifyIORef' accRef (\acc -> (acc <> b, ())))
                (pure ())
        built <- Builder.toLazyByteString <$> readIORef accRef
        putMVar outVar (fromEnum st, resHdrs, built)
        pure ResponseReceived
    takeMVar outVar

mkAppFixture :: IO Application
mkAppFixture = mkAppWithToken Nothing

mkAppWithToken :: Maybe T.Text -> IO Application
mkAppWithToken mTok = do
    app <- newApp "." Set.empty Nothing mTok []
    rn <- setupReactive app
    pure (mkApp app rn)

spec :: Spec
spec = describe "Web: MDN CORS, CSP, & Security Header Stewards (AAA)" $ do
    it "isSameOrigin accepts exact host matches and rejects foreign or null origins" $ do
        let cases =
                [ ("http://localhost:3000", "localhost:3000", True)
                , ("http://localhost", "localhost:80", True)
                , ("https://example.test", "example.test:443", True)
                , ("http://evil.example", "localhost:3000", False)
                , ("http://localhost:3000.evil.example", "localhost:3000", False)
                , ("null", "localhost:3000", False)
                ]

        let results = [isSameOrigin o h | (o, h, _) <- cases]

        results `shouldBe` [want | (_, _, want) <- cases]

    it
        "serves the IDE shell with hash-locked CSP (no unsafe-inline scripts) and MDN headers"
        $ do
            waiApp <- mkAppFixture

            (status, hdrs, body) <-
                callWaiWith waiApp methodGet [] [("Host", "localhost:3000")] ""

            status `shouldBe` fromEnum status200
            lookup "X-Content-Type-Options" hdrs `shouldBe` Just "nosniff"
            lookup "Referrer-Policy" hdrs `shouldBe` Just "no-referrer"
            lookup "X-Frame-Options" hdrs `shouldBe` Just "DENY"
            lookup "Cross-Origin-Opener-Policy" hdrs `shouldBe` Just "same-origin"
            lookup "Cross-Origin-Resource-Policy" hdrs `shouldBe` Just "same-origin"
            lookup "Content-Security-Policy" hdrs `shouldBe` Just indexCspHeader
            BS.isInfixOf "script-src 'self' 'sha256-" indexCspHeader `shouldBe` True
            BS.isInfixOf "script-src 'self' 'unsafe-inline'" indexCspHeader `shouldBe` False
            BS.isInfixOf "frame-ancestors 'none'" indexCspHeader `shouldBe` True
            BS.isInfixOf "base-uri 'none'" indexCspHeader `shouldBe` True
            BS.isInfixOf "object-src 'none'" indexCspHeader `shouldBe` True
            length (extractInlineScripts (LBS.toStrict body)) `shouldSatisfy` (> 0)
            -- Every inline <script> in the *served* HTML must be allowed by the
            -- served CSP, or the browser blocks it ("violates script-src").
            let served = inlineScriptHashes (LBS.toStrict body)
            served `shouldSatisfy` (not . null)
            [h | h <- served, not (BS.isInfixOf h indexCspHeader)] `shouldBe` []

    it
        "rejects cross-origin POST /api/run-all with 403 and emits no wildcard CORS header"
        $ do
            waiApp <- mkAppFixture
            let hdrs = [("Host", "localhost:3000"), ("Origin", "https://evil.example")]

            (status, resHdrs, _) <- callWaiWith waiApp methodPost ["api", "run-all"] hdrs ""

            status `shouldBe` fromEnum status403
            lookup "Access-Control-Allow-Origin" resHdrs `shouldBe` Nothing

    it "rejects cross-site Fetch Metadata on GET /api/notebook with 403" $ do
        waiApp <- mkAppFixture
        let hdrs = [("Host", "localhost:3000"), ("Sec-Fetch-Site", "cross-site")]

        (status, _, _) <- callWaiWith waiApp methodGet ["api", "notebook"] hdrs ""

        status `shouldBe` fromEnum status403

    it
        "rejects cross-origin OPTIONS preflight without granting Access-Control-Allow-Origin"
        $ do
            waiApp <- mkAppFixture
            let hdrs = [("Host", "localhost:3000"), ("Origin", "https://evil.example")]

            (status, resHdrs, _) <-
                callWaiWith waiApp methodOptions ["api", "run-all"] hdrs ""

            status `shouldBe` fromEnum status403
            lookup "Access-Control-Allow-Origin" resHdrs `shouldBe` Nothing

    it
        "allows same-origin POST /api/run-all with matching Origin, Host, and Sec-Fetch-Site"
        $ do
            waiApp <- mkAppFixture
            let hdrs =
                    [ ("Host", "localhost:3000")
                    , ("Origin", "http://localhost:3000")
                    , ("Sec-Fetch-Site", "same-origin")
                    ]

            (status, resHdrs, _) <- callWaiWith waiApp methodPost ["api", "run-all"] hdrs ""

            status `shouldBe` fromEnum status200
            lookup "Access-Control-Allow-Origin" resHdrs `shouldBe` Nothing
            lookup "Content-Security-Policy" resHdrs
                `shouldBe` Just "default-src 'none'; frame-ancestors 'none'"

    it "accepts batched dbDrafts JSON object on POST /api/run-all with 200" $ do
        waiApp <- mkAppFixture
        let hdrs =
                [ ("Host", "localhost:3000")
                , ("Origin", "http://localhost:3000")
                , ("Content-Type", "application/json")
                ]
            payload = "{\"dbDrafts\":[{\"deCellId\":1,\"deSource\":\"x = 42\"}]}"

        (status, _, _) <- callWaiWith waiApp methodPost ["api", "run-all"] hdrs payload

        status `shouldBe` fromEnum status200

    it "applies sandbox CSP and nosniff on /api/asset responses" $ do
        waiApp <- mkAppFixture

        (_, resHdrs, _) <-
            callWaiWith waiApp methodGet ["api", "asset"] [("Host", "localhost:3000")] ""

        lookup "X-Content-Type-Options" resHdrs `shouldBe` Just "nosniff"
        let Just csp = lookup "Content-Security-Policy" resHdrs
        BS.isInfixOf "default-src 'none'" csp `shouldBe` True
        BS.isInfixOf "sandbox" csp `shouldBe` True

    it "serves /sandbox-frame embeddable with its own inline-script CSP, leaving the shell locked" $ do
        waiApp <- mkAppFixture

        (st, resHdrs, body) <-
            callWaiWith waiApp methodGet ["sandbox-frame"] [("Host", "localhost:3000")] ""

        st `shouldBe` 200
        lookup "X-Frame-Options" resHdrs `shouldBe` Just "SAMEORIGIN"
        lookup "Content-Security-Policy" resHdrs `shouldBe` Just sandboxFrameCspHeader
        BS.isInfixOf "'unsafe-inline'" sandboxFrameCspHeader `shouldBe` True
        BS.isInfixOf "frame-ancestors 'self'" sandboxFrameCspHeader `shouldBe` True
        BS.isInfixOf "connect-src 'none'" sandboxFrameCspHeader `shouldBe` True
        BS.isInfixOf "sandbox allow-scripts" sandboxFrameCspHeader `shouldBe` True
        BS.isInfixOf "sabelaFrameDoc" (LBS.toStrict body) `shouldBe` True
        BS.isInfixOf "sandbox-frame" indexCspHeader `shouldBe` False
        BS.isInfixOf "frame-src 'self'" indexCspHeader `shouldBe` True
        BS.isInfixOf "http://localhost:*" sandboxFrameCspHeader `shouldBe` True
        BS.isInfixOf "blob:" sandboxFrameCspHeader `shouldBe` True
        BS.isInfixOf "https://esm.sh" sandboxFrameCspHeader `shouldBe` True
        BS.isInfixOf "allow-same-origin" sandboxFrameCspHeader `shouldBe` False
        all (`BS.isInfixOf` sandboxFrameCspHeader) allowedIframeScriptOrigins `shouldBe` True

    it "serves /vendor/* with cross-origin CORP so opaque sandbox frames can load Vega" $ do
        waiApp <- mkAppFixture

        (st, resHdrs, _) <-
            callWaiWith
                waiApp
                methodGet
                ["vendor", "vega", "vega.min.js"]
                [("Host", "localhost:3000")]
                ""

        st `shouldBe` 200
        lookup "Cross-Origin-Resource-Policy" resHdrs `shouldBe` Just "cross-origin"

    it
        "isAllowedHost permits loopback hosts with optional port and rejects DNS-rebinding hosts" $ do
        let cases =
                [ ("localhost", True)
                , ("localhost:3000", True)
                , ("127.0.0.1", True)
                , ("127.0.0.1:8080", True)
                , ("[::1]", True)
                , ("[::1]:3000", True)
                , ("evil.example", False)
                , ("evil.example:3000", False)
                , ("localhost.evil.example:3000", False)
                , ("0.0.0.0:3000", False)
                ]

        let results = [isAllowedHost h | (h, _) <- cases]

        results `shouldBe` [want | (_, want) <- cases]

    it "rejects DNS-rebinding Host headers on /api/notebook with 403" $ do
        waiApp <- mkAppFixture
        let hdrs = [("Host", "rebind.evil.example:3000")]

        (status, _, _) <- callWaiWith waiApp methodGet ["api", "notebook"] hdrs ""

        status `shouldBe` fromEnum status403

    it "gates /api/chat and /api/config/ai behind AI bearer auth" $ do
        waiApp <- mkAppWithToken (Just "top-secret")
        let hdrs = [("Host", "localhost:3000")]

        (status, _, _) <- callWaiWith waiApp methodPost ["api", "chat"] hdrs "{}"

        status `shouldBe` fromEnum status401
        isAiApi ["api", "chat"] `shouldBe` True
        isAiApi ["api", "chat", "cancel"] `shouldBe` True
        isAiApi ["api", "config", "ai"] `shouldBe` True
        isAiApi ["api", "notebook"] `shouldBe` False

    it "containerPath refuses raw host paths and only maps ChromeOS share paths" $ do
        let rawTarget = "/etc/passwd"
            crostiniTarget = "/media/fuse/crostini_abc_termina_penguin/work/data.csv"

        let rawOut = containerPath "/home/user" rawTarget
            crostiniOut = containerPath "/home/user" crostiniTarget

        rawOut `shouldBe` []
        crostiniOut `shouldBe` ["/home/user/work/data.csv"]

    it
        "isSafeRemoteUrl blocks IPv6 loopback, mapped, link-local, and RFC1918 targets" $ do
        let cases =
                [ ("http://[::1]/secret", False)
                , ("http://[::1]:8080/secret", False)
                , ("http://[::ffff:127.0.0.1]/secret", False)
                , ("http://[::ffff:169.254.169.254]/latest", False)
                , ("http://[fe80::1]/secret", False)
                , ("http://[fc00::1]/secret", False)
                , ("http://10.0.0.1/data.csv", False)
                , ("http://172.16.0.1/data.csv", False)
                , ("http://192.168.1.1/data.csv", False)
                , ("http://169.254.169.254/latest/meta-data/", False)
                , ("http://2130706433/secret", False)
                , ("http://localhost./secret", False)
                , ("https://example.com/data.csv", True)
                , ("https://[2606:4700:4700::1111]/data.csv", True)
                ]

        let results = [isSafeRemoteUrl u | (u, _) <- cases]

        results `shouldBe` [want | (_, want) <- cases]

{-# LANGUAGE OverloadedStrings #-}

module Hub.Pages (
    loginHtml,
    loginPage,
    guestBusyHtml,
    guestBusyPage,
    startingHtml,
    startingPage,
    shareNotFoundHtml,
    textResponse,
    jsonResponse,
    jsonError,
) where

import Data.Aeson (Value, encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types

import Hub.Brand (brandMark)
import Hub.Theme (centred, htmlDocument, statusBar, toolbar)
import Network.Wai

textResponse :: Status -> Text -> Response
textResponse s msg =
    responseLBS
        s
        [(hContentType, "text/plain")]
        (BL.fromStrict (TE.encodeUtf8 msg))

jsonResponse :: Status -> Value -> Response
jsonResponse st = responseLBS st [(hContentType, "application/json")] . encode

jsonError :: Status -> Text -> Response
jsonError st msg = jsonResponse st (object ["error" .= msg])

loginPage :: Response
loginPage =
    responseLBS
        status200
        [(hContentType, "text/html; charset=utf-8")]
        (BL.fromStrict (TE.encodeUtf8 loginHtml))

guestBusyPage :: Text -> Response
guestBusyPage msg =
    responseLBS
        status503
        [(hContentType, "text/html; charset=utf-8"), ("Retry-After", "60")]
        (BL.fromStrict (TE.encodeUtf8 (guestBusyHtml msg)))

noIndexTag :: Text
noIndexTag = "<meta name=\"robots\" content=\"noindex, nofollow\">"

guestBusyHtml :: Text -> Text
guestBusyHtml msg =
    htmlDocument "Sandbox busy \183 Sabela" noIndexTag loginCss $
        toolbar "" "<a class=\"btn\" href=\"/gallery\">Gallery</a>"
            <> centred
                ( "<div class=\"dialog\"><div class=\"mark\">"
                    <> brandMark
                    <> "</div><h1>Guest sandboxes are busy</h1><p>"
                    <> msg
                    <> "</p><a class=\"btn outline google\" href=\"/_hub/login\">"
                    <> googleIcon
                    <> "Sign in with Google</a>"
                    <> "<a class=\"btn\" style=\"width:100%;margin-top:.5rem\" href=\"/gallery\">Browse static gallery</a></div>"
                )
            <> statusBar
                "<span>A DataHaskell project</span><span class=\"spacer\"></span><a href=\"https://github.com/DataHaskell/sabela\">Source</a>"

startingPage :: Response
startingPage =
    responseLBS
        status200
        [(hContentType, "text/html; charset=utf-8")]
        (BL.fromStrict (TE.encodeUtf8 startingHtml))

shareNotFoundHtml :: Text
shareNotFoundHtml =
    htmlDocument "Not found \183 Sabela" noIndexTag "" $
        toolbar "" ""
            <> centred
                ( "<div class=\"dialog\"><h1>Page not found</h1>"
                    <> "<p>This shared notebook doesn't exist or was unpublished.</p>"
                    <> "<a class=\"btn primary\" href=\"/gallery\">Browse the gallery</a></div>"
                )

{- | Shown while a user's container boots: the editor's frame, empty, with
its kernel spinner and status bar, reloading once the backend answers.
-}
startingHtml :: Text
startingHtml =
    htmlDocument "Starting \183 Sabela" noIndexTag startingCss $
        toolbar "" "<a class=\"btn\" href=\"/_hub/logout\">Sign out</a>"
            <> "<div class=\"layout\"><div class=\"sidebar\" aria-hidden=\"true\">"
            <> T.concat
                [ "<span class=\"bone\" style=\"width:" <> w <> "\"></span>"
                | w <- ["70%", "55%", "80%", "45%", "65%"]
                ]
            <> "</div><main class=\"centred\"><div role=\"status\">"
            <> "<span class=\"spinner\" aria-hidden=\"true\"></span>"
            <> "<h1>Starting your notebook environment</h1>"
            <> "<p class=\"sub\">This usually takes a few seconds. The page opens by itself.</p>"
            <> "</div></main></div>"
            <> statusBar
                "<span><span class=\"dot\"></span>starting</span><span class=\"spacer\"></span><span id=\"elapsed\">0s</span>"
            <> pollScript
  where
    pollScript =
        T.unlines
            [ "<script>"
            , "  const began = Date.now();"
            , "  setInterval(() => {"
            , "    document.getElementById('elapsed').textContent ="
            , "      Math.round((Date.now() - began) / 1000) + 's';"
            , "  }, 1000);"
            , "  async function poll() {"
            , "    try {"
            , "      const r = await fetch('/_hub/health');"
            , "      if (r.ok) {"
            , "        const r2 = await fetch('/api/notebook');"
            , "        if (r2.ok) { window.location.reload(); return; }"
            , "      }"
            , "    } catch(e) {}"
            , "    setTimeout(poll, 5000);"
            , "  }"
            , "  setTimeout(poll, 5000);"
            , "</script>"
            ]

startingCss :: Text
startingCss =
    "h1{font-size:1rem;margin-top:1rem}"
        <> ".bone{height:.625rem;margin:.625rem .5rem;border-radius:var(--radius-sm);background:var(--bg-output)}"
        <> ".spinner{display:inline-block;width:1.5rem;height:1.5rem;border-radius:50%;border:2px solid var(--border);border-top-color:var(--accent);animation:spin .8s linear infinite}"
        <> "@keyframes spin{to{transform:rotate(360deg)}}"
        <> ".dot{display:inline-block;width:.4375rem;height:.4375rem;margin-right:.375rem;border-radius:50%;background:var(--accent)}"
        <> "@media (max-width:40em){.sidebar{display:none}}"

loginHtml :: Text
loginHtml =
    htmlDocument "Sign in \183 Sabela" noIndexTag loginCss $
        toolbar
            ""
            "<a class=\"btn\" href=\"/playground\">Playground</a><a class=\"btn\" href=\"/gallery\">Gallery</a>"
            <> centred
                ( "<div class=\"dialog\">"
                    <> "<div class=\"mark\">"
                    <> brandMark
                    <> "</div><h1>Sign in to Sabela</h1>"
                    <> "<p>Reactive notebooks for Haskell. Change a cell and the cells that depend on it re-run.</p>"
                    <> "<a class=\"btn outline google\" href=\"/_hub/login\">"
                    <> googleIcon
                    <> "Sign in with Google</a>"
                    <> "<form method=\"post\" action=\"/_hub/try\" style=\"margin:.6rem 0 0\">"
                    <> "<button type=\"submit\" class=\"btn primary\" style=\"width:100%;height:2.4rem\">Try live (no sign-in)</button>"
                    <> "</form></div>"
                )
            <> statusBar
                "<span>A DataHaskell project</span><span class=\"spacer\"></span><a href=\"https://github.com/DataHaskell/sabela\">Source</a>"

loginCss :: Text
loginCss =
    ".mark svg{width:2.5rem;height:2.5rem;margin:0 0 .75rem!important}"
        <> ".mark{display:flex;justify-content:center}"
        <> ".btn.google{width:100%;height:2.5rem;font-size:.8125rem;color:var(--fg-bright)}"
        <> ".google svg{width:1rem;height:1rem}"

googleIcon :: Text
googleIcon =
    "  <svg viewBox=\"0 0 24 24\" aria-hidden=\"true\"><path fill=\"#4285F4\" d=\"M22.56 12.25c0-.78-.07-1.53-.2-2.25H12v4.26h5.92a5.06 5.06 0 0 1-2.2 3.32v2.77h3.57c2.08-1.92 3.28-4.74 3.28-8.1z\"/><path fill=\"#34A853\" d=\"M12 23c2.97 0 5.46-.98 7.28-2.66l-3.57-2.77c-.98.66-2.23 1.06-3.71 1.06-2.86 0-5.29-1.93-6.16-4.53H2.18v2.84C3.99 20.53 7.7 23 12 23z\"/><path fill=\"#FBBC05\" d=\"M5.84 14.09c-.22-.66-.35-1.36-.35-2.09s.13-1.43.35-2.09V7.07H2.18C1.43 8.55 1 10.22 1 12s.43 3.45 1.18 4.93l2.85-2.22.81-.62z\"/><path fill=\"#EA4335\" d=\"M12 5.38c1.62 0 3.06.56 4.21 1.64l3.15-3.15C17.45 2.09 14.97 1 12 1 7.7 1 3.99 3.47 2.18 7.07l3.66 2.84c.87-2.6 3.3-4.53 6.16-4.53z\"/></svg>"

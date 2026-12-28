{-# LANGUAGE OverloadedStrings #-}

module Hub.Banner (
    spliceBanner,
    spliceGuestBanner,
    bannerMarker,
    guestBannerMarker,
    hideChromeInFrame,
) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

bannerMarker :: BS.ByteString
bannerMarker = "<!--sabela-fork-banner-->"

guestBannerMarker :: BS.ByteString
guestBannerMarker = "<!--sabela-guest-banner-->"

-- | Top-bar banner shown inside temporary anonymous guest sessions with a sign-in migration CTA.
spliceGuestBanner :: Int -> BS.ByteString -> BS.ByteString
spliceGuestBanner idleMin html
    | guestBannerMarker `BS.isInfixOf` html = html
    | otherwise =
        case BS.breakSubstring "<body" html of
            (_, rest) | BS.null rest -> html
            (before, rest) ->
                case BS.elemIndex gt rest of
                    Nothing -> html
                    Just i ->
                        let (bodyOpen, afterBody) = BS.splitAt (i + 1) rest
                         in before <> bodyOpen <> guestBannerHtml idleMin <> afterBody
  where
    gt = 0x3e

guestBannerHtml :: Int -> BS.ByteString
guestBannerHtml idleMin =
    TE.encodeUtf8 . T.concat $
        [ TE.decodeUtf8 guestBannerMarker
        , "<div role=\"note\" style=\""
        , "display:flex;align-items:center;gap:12px;"
        , "padding:6px 14px;background:var(--accent-dim,#eef6fc);color:var(--fg-bright,#4c5773);"
        , "border-bottom:1px solid var(--border,#eeecec);"
        , "font:13px/1.4 var(--font-sans,'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif);"
        , "\"><span style=\"flex:1;min-width:0\">"
        , "<strong>Temporary guest sandbox</strong>"
        , " (preinstalled packages \183 expires after "
        , T.pack (show idleMin)
        , "m idle)."
        , "</span>"
        , "<a href=\"/_hub/login\" style=\""
        , "white-space:nowrap;text-decoration:none;border:1px solid var(--accent,#509ee3);"
        , "border-radius:6px;padding:5px 12px;background:var(--accent,#509ee3);color:#fff;"
        , "font:700 12px var(--font-sans,'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif);"
        , "\">Sign in to save this notebook</a>"
        , "</div>"
        ]

spliceBanner :: Text -> BS.ByteString -> BS.ByteString
spliceBanner slug html
    | bannerMarker `BS.isInfixOf` html = html
    | otherwise =
        case BS.breakSubstring "<body" html of
            (_, rest) | BS.null rest -> html
            (before, rest) ->
                case BS.elemIndex gt rest of
                    Nothing -> html
                    Just i ->
                        let (bodyOpen, afterBody) = BS.splitAt (i + 1) rest
                         in before <> bodyOpen <> bannerHtml slug <> afterBody
  where
    gt = 0x3e

{- | Make a share drop its own top bar and fork banner when it is shown
inside a frame, where the collection reader already draws the navigation.
Applied as the page is served, because stored pages are never rewritten and
older ones carry no such rule. The selectors cover every header a share page
has had.
-}
hideChromeInFrame :: BS.ByteString -> BS.ByteString
hideChromeInFrame html
    | BS.null rest = html <> framedChrome
    | otherwise = before <> tag <> framedChrome <> BS.drop (BS.length tag) rest
  where
    tag = "<head>"
    (before, rest) = BS.breakSubstring tag html

framedChrome :: BS.ByteString
framedChrome =
    "<style>html.framed body>header.top,html.framed body>header.toolbar,"
        <> "html.framed .dashboard-header,html.framed body>div[role=note]"
        <> "{display:none!important}</style>"
        <> "<script>if(self!==top)document.documentElement.classList.add('framed')</script>"

bannerHtml :: Text -> BS.ByteString
bannerHtml slug =
    TE.encodeUtf8 . T.concat $
        [ TE.decodeUtf8 bannerMarker
        , "<div role=\"note\" style=\""
        , wrapStyle
        , "\"><span style=\"flex:1;min-width:0\">Running in your browser"
        , " (MicroHs \8212 a Haskell subset)."
        , " <strong>Fork for the full toolchain &amp; packages.</strong>"
        , "</span><form method=\"post\" action=\"/_hub/fork/"
        , slug
        , "\" target=\"_blank\" style=\"margin:0\">"
        , "<button type=\"submit\" style=\""
        , buttonStyle
        , "\">Fork &amp; run</button></form>"
        , "<button type=\"button\" aria-label=\"Dismiss\""
        , " onclick=\"this.parentNode.remove()\" style=\""
        , closeStyle
        , "\">\215</button></div>"
        ]
  where
    wrapStyle =
        T.concat
            [ "display:flex;align-items:center;gap:14px;"
            , "padding:6px 8px 6px 16px;"
            , "background:var(--bg-panel,var(--bg-card,#fff));"
            , "color:var(--fg,#696e7b);"
            , "border-bottom:1px solid var(--border,#eeecec);"
            , "font:13px/1.45 var(--font-sans,'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif);"
            ]
    buttonStyle =
        T.concat
            [ "white-space:nowrap;cursor:pointer;"
            , "border:1px solid var(--accent,#509ee3);"
            , "border-radius:6px;padding:6px 12px;"
            , "background:var(--accent,#509ee3);color:#fff;"
            , "font:700 12px var(--font-sans,'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif);"
            ]
    closeStyle =
        T.concat
            [ "cursor:pointer;border:0;background:none;"
            , "color:var(--fg-dim,#949aab);"
            , "font-size:18px;line-height:1;padding:0 2px;"
            ]

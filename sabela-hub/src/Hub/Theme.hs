{-# LANGUAGE OverloadedStrings #-}

{- | The editor's look for every page the hub draws itself: the palette and
type of @static/src/index/css/01-base.css@, and the same shell of top bar,
sidebar, document and status bar. Change a token there, change it here.
-}
module Hub.Theme (
    htmlDocument,
    toolbar,
    statusBar,
    shell,
    centred,
) where

import Data.Text (Text)
import qualified Data.Text as T

import Hub.Brand (brandMark, faviconTag)

{- | A whole page. @extraHead@ is placed before the stylesheet, @css@ after
the shared rules so a page can add to them. The title must arrive escaped.
-}
htmlDocument :: Text -> Text -> Text -> Text -> Text
htmlDocument title extraHead css body =
    T.concat
        [ "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">"
        , faviconTag
        , "<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">"
        , "<title>"
        , title
        , "</title>"
        , extraHead
        , "<script src=\"/_hub/assets/theme.js\"></script>"
        , "<style>"
        , baseCss
        , css
        , "</style></head><body>"
        , body
        , "</body></html>"
        ]

{- | The top bar: the mark, a bold title (already HTML) and quiet controls
on the right.
-}
toolbar :: Text -> Text -> Text
toolbar title actions =
    "<header class=\"toolbar\"><a class=\"brand\" href=\"/gallery\">"
        <> brandMark
        <> "Sabela</a>"
        <> (if T.null title then "" else "<span class=\"title\">" <> title <> "</span>")
        <> "<span class=\"spacer\"></span>"
        <> actions
        <> "</header>"

statusBar :: Text -> Text
statusBar inner = "<footer class=\"statusbar\">" <> inner <> "</footer>"

-- | Sidebar and scrolling document between the bars; no sidebar when empty.
shell :: Text -> Text -> Text
shell side content =
    "<div class=\"layout\">"
        <> (if T.null side then "" else "<nav class=\"sidebar\">" <> side <> "</nav>")
        <> "<main class=\"doc\"><div class=\"page\">"
        <> content
        <> "</div></main></div>"

-- | A single block in the middle of the page, for notices and sign-in.
centred :: Text -> Text
centred content =
    "<main class=\"centred\"><div>" <> content <> "</div></main>"

baseCss :: Text
baseCss =
    T.concat
        [ "@import url('https://fonts.googleapis.com/css2?family=Lato:wght@400;700;900&display=swap');"
        , fontFace 400 "Regular"
        , fontFace 500 "Medium"
        , fontFace 600 "SemiBold"
        , ":root{--font-sans:'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif;"
        , "--font-mono:'Nordwand Mono','JetBrains Mono',ui-monospace,SFMono-Regular,monospace;"
        , "--radius:.5rem;--radius-sm:.375rem;"
        , "--bg:#f9fbfc;--bg-cell:#fff;--bg-output:#f4f7f9;--bg-panel:#fff;"
        , "--fg:#696e7b;--fg-dim:#949aab;--fg-bright:#4c5773;"
        , "--accent:#509ee3;--accent-soft:#2d86d4;--accent-dim:#eef6fc;"
        , "--selection:#cbe2f7;--green:#84bb4c;--red:#ed6e6e;--border:#eeecec;"
        , "--shadow-soft:0 1px 3px rgba(76,87,115,.09);"
        , "--syn-comment:#949aab;--syn-keyword:#7172ad;--syn-number:#e28f43;"
        , "--syn-string:#70a63a;--syn-function:#2d86d4}"
        , ":root[data-theme='dark']{--bg:#262c31;--bg-cell:#2e353b;--bg-output:#22282d;"
        , "--bg-panel:#2e353b;--fg:#b9c1c9;--fg-dim:#7d8891;--fg-bright:#e8ecef;"
        , "--accent:#6cb0ec;--accent-soft:#93c6f2;--accent-dim:#2f4357;"
        , "--selection:#3b5473;--green:#88bf4d;--red:#ef8c8c;--border:#3b444c;"
        , "--shadow-soft:0 1px 3px rgba(0,0,0,.3);"
        , "--syn-comment:#7d8891;--syn-keyword:#a989c5;--syn-number:#f2a86f;"
        , "--syn-string:#88bf4d;--syn-function:#98d9d9}"
        , "*{margin:0;padding:0;box-sizing:border-box;font-variant-ligatures:none}"
        , "body{font-family:var(--font-sans);font-size:.8125rem;line-height:1.45;"
        , "color:var(--fg);background:var(--bg);display:flex;flex-direction:column;"
        , "min-height:100vh;min-height:100dvh}"
        , "::selection{background:var(--selection);color:var(--fg-bright)}"
        , "a{color:var(--accent);text-decoration:none}"
        , "[hidden]{display:none!important}"
        , ":focus-visible{outline:2px solid var(--selection);border-radius:var(--radius-sm)}"
        , "h1{font-size:1.5rem;font-weight:700;line-height:1.25;color:var(--fg-bright)}"
        , "h2{font-size:1rem;font-weight:700;color:var(--fg-bright)}"
        , "code,pre{font-family:var(--font-mono)}"
        , -- Top bar
          ".toolbar{flex-shrink:0;display:flex;align-items:center;gap:.5rem;"
        , "height:2.75rem;padding:0 .5rem 0 1rem;background:var(--bg-panel);"
        , "border-bottom:1px solid var(--border)}"
        , ".brand{display:flex;align-items:center;font-size:.9375rem;font-weight:700;"
        , "color:var(--fg-bright);white-space:nowrap}"
        , ".toolbar .title{min-width:0;overflow:hidden;text-overflow:ellipsis;"
        , "white-space:nowrap;border-left:1px solid var(--border);padding-left:.75rem;"
        , "margin-left:.25rem;font-size:.875rem;color:var(--fg)}"
        , ":root[data-theme='dark'] .brand svg *,:root[data-theme='dark'] .mark svg *{fill:#a989c5}"
        , ".spacer{flex:1}"
        , -- Buttons: quiet by default, solid blue for the main action
          ".btn{display:inline-flex;align-items:center;justify-content:center;gap:.375rem;"
        , "height:1.875rem;padding:0 .625rem;border:1px solid transparent;"
        , "border-radius:var(--radius-sm);background:transparent;color:var(--fg);"
        , "font-family:var(--font-sans);font-size:.75rem;font-weight:700;"
        , "white-space:nowrap;cursor:pointer}"
        , ".btn:hover{color:var(--accent);background:var(--accent-dim)}"
        , ".btn.outline{border-color:var(--border);background:var(--bg-cell)}"
        , ".btn.outline:hover{border-color:var(--accent);background:var(--accent-dim)}"
        , ".btn.primary{background:var(--accent);border-color:var(--accent);color:#fff}"
        , ".btn.primary:hover{background:var(--accent-soft);border-color:var(--accent-soft);color:#fff}"
        , ".btn:disabled{opacity:.5;cursor:default}"
        , "form{display:inline}"
        , "input{height:1.875rem;padding:0 .625rem;border:1px solid var(--border);"
        , "border-radius:var(--radius-sm);background:var(--bg-cell);color:var(--fg-bright);"
        , "font-family:var(--font-sans);font-size:.8125rem;outline:none}"
        , "input:focus{border-color:var(--accent)}"
        , -- Sidebar and document
          ".layout{flex:1;display:flex;min-height:0}"
        , ".sidebar{width:15rem;flex-shrink:0;display:flex;flex-direction:column;gap:1px;"
        , "padding:.5rem;border-right:1px solid var(--border);overflow-y:auto}"
        , ".side-head{padding:.75rem .5rem .25rem;font-size:.75rem;color:var(--fg-dim)}"
        , ".row{display:flex;align-items:center;gap:.5rem;min-height:1.875rem;"
        , "padding:.25rem .5rem;border-radius:var(--radius-sm);color:var(--fg)}"
        , ".row:hover,.row.active{background:var(--accent-dim);color:var(--accent)}"
        , ".row .n{width:1.25rem;flex-shrink:0;text-align:right;font-family:var(--font-mono);"
        , "font-size:.6875rem;color:var(--fg-dim)}"
        , ".doc{flex:1;min-width:0;overflow-y:auto}"
        , ".page{max-width:60rem;margin:0 auto;padding:1.5rem 1.5rem 3rem}"
        , ".sub{color:var(--fg-dim);margin-top:.25rem}"
        , ".card{margin-top:1rem;background:var(--bg-cell);border:1px solid var(--border);"
        , "border-radius:var(--radius);box-shadow:var(--shadow-soft);overflow:hidden}"
        , -- Status bar
          ".statusbar{flex-shrink:0;display:flex;flex-wrap:wrap;gap:.25rem 1rem;"
        , "align-items:center;min-height:1.625rem;padding:.25rem 1rem;"
        , "border-top:1px solid var(--border);background:var(--bg-panel);"
        , "font-family:var(--font-mono);font-size:.6875rem;color:var(--fg-dim)}"
        , -- Notices
          ".centred{flex:1;display:grid;place-items:center;padding:2rem 1rem;text-align:center}"
        , ".dialog{width:23.75rem;max-width:100%;padding:1.5rem;background:var(--bg-panel);"
        , "border:1px solid var(--border);border-radius:.75rem;box-shadow:var(--shadow-soft)}"
        , ".dialog h1{font-size:1rem;margin-bottom:.375rem}"
        , ".dialog p{margin-bottom:1rem}"
        , -- Phones: the sidebar becomes a strip above the document
          "@media (max-width:40em){.layout{flex-direction:column}"
        , ".sidebar{width:auto;flex-direction:row;flex-shrink:0;overflow-x:auto;"
        , "border-right:0;border-bottom:1px solid var(--border)}"
        , ".sidebar .row{white-space:nowrap}.side-head{display:none}"
        , ".page{padding:1rem 1rem 2rem}.toolbar .title{display:none}}"
        , "@media (pointer:coarse){.btn,.row,input{min-height:2.5rem}}"
        ]
  where
    fontFace :: Int -> Text -> Text
    fontFace weight name =
        "@font-face{font-family:'Nordwand Mono';font-weight:"
            <> T.pack (show weight)
            <> ";font-display:swap;src:url('/vendor/fonts/NordwandMono-"
            <> name
            <> ".woff2') format('woff2')}"

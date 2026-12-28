{-# LANGUAGE OverloadedStrings #-}

{- | Bootstrap 5 shell for every page the hub renders directly. Syncs light/dark
mode via @theme.js@ (@data-bs-theme@) and keeps minimal layout utilities for
the collection reader and starting/login dialogs.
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

bootstrapCssLink :: Text
bootstrapCssLink =
    "<link rel=\"preconnect\" href=\"https://fonts.googleapis.com\">"
        <> "<link rel=\"preconnect\" href=\"https://fonts.gstatic.com\" crossorigin>"
        <> "<link rel=\"stylesheet\" "
        <> "href=\"https://fonts.googleapis.com/css2?family=Roboto:wght@400;500;700&family=Roboto+Mono:wght@400;500&display=swap\">"
        <> "<link rel=\"stylesheet\" "
        <> "href=\"https://cdn.jsdelivr.net/npm/bootstrap@5.3.3/dist/css/bootstrap.min.css\" "
        <> "integrity=\"sha384-QWTKZyjpPEjISv5WaRU9OFeRpok6YctnYmDr5pNlyT2bRjXh0JMhjY6hW+ALEwIH\" "
        <> "crossorigin=\"anonymous\">"

{- | A whole page. @extraHead@ is placed before the stylesheet, @css@ after
the shared rules so a page can add to them. The title must arrive escaped.
-}
htmlDocument :: Text -> Text -> Text -> Text -> Text
htmlDocument title extraHead css body =
    T.concat
        [ "<!doctype html><html lang=\"en\" data-bs-theme=\"light\"><head><meta charset=\"utf-8\">"
        , faviconTag
        , "<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">"
        , "<title>"
        , title
        , "</title>"
        , extraHead
        , "<script src=\"/_hub/assets/theme.js\"></script>"
        , bootstrapCssLink
        , "<style>"
        , baseCss
        , css
        , "</style></head><body class=\"d-flex flex-column min-vh-100\">"
        , body
        , "</body></html>"
        ]

{- | The top navbar: brand mark, optional breadcrumb title, and right-aligned
controls.
-}
toolbar :: Text -> Text -> Text
toolbar title actions =
    "<header class=\"navbar navbar-expand bg-body-tertiary border-bottom sticky-top py-2\">"
        <> "<div class=\"container-lg d-flex align-items-center gap-2\">"
        <> "<a class=\"navbar-brand d-inline-flex align-items-center gap-1 fw-bold mb-0 h6\" href=\"/gallery\">"
        <> brandMark
        <> "Sabela</a>"
        <> ( if T.null title
                then ""
                else "<span class=\"text-body-secondary small border-start ps-2 text-truncate\">" <> title <> "</span>"
           )
        <> "<div class=\"ms-auto d-flex align-items-center flex-wrap gap-2\">"
        <> actions
        <> "</div></div></header>"

statusBar :: Text -> Text
statusBar inner =
    "<footer class=\"mt-auto border-top bg-body-tertiary py-2 text-body-secondary small\">"
        <> "<div class=\"container-lg d-flex flex-wrap align-items-center gap-2\">"
        <> inner
        <> "</div></footer>"

-- | Sidebar and scrolling document between the bars; no sidebar when empty.
shell :: Text -> Text -> Text
shell side content =
    "<div class=\"layout\">"
        <> (if T.null side then "" else "<nav class=\"sidebar bg-body-tertiary border-end\">" <> side <> "</nav>")
        <> "<main class=\"doc\"><div class=\"container-lg py-4\">"
        <> content
        <> "</div></main></div>"

-- | A single block in the middle of the page, for notices and sign-in.
centred :: Text -> Text
centred content =
    "<main class=\"flex-grow-1 d-flex align-items-center justify-content-center p-4\">"
        <> "<div class=\"w-100\" style=\"max-width:26rem\">"
        <> content
        <> "</div></main>"

baseCss :: Text
baseCss =
    T.concat
        [ fontFace 400 "Regular"
        , fontFace 500 "Medium"
        , fontFace 600 "SemiBold"
        , ":root{--bs-body-font-family:'Roboto',system-ui,-apple-system,sans-serif;--font-mono:'Roboto Mono','Nordwand Mono',ui-monospace,SFMono-Regular,monospace;--bs-primary:#1a73e8;--bs-primary-rgb:26,115,232;--sabela-purple:#5a287f;--sabela-purple-soft:rgba(90,40,127,.10)}"
        , ":root[data-theme='dark']{--sabela-purple:#b794d6;--sabela-purple-soft:rgba(183,148,214,.16)}"
        , "body{font-family:var(--bs-body-font-family);-webkit-font-smoothing:antialiased}"
        , "code,pre,.font-monospace{font-family:var(--font-mono)!important}"
        , ".btn{font-weight:500;border-radius:.375rem}"
        , ".btn-primary{--bs-btn-bg:#1a73e8;--bs-btn-border-color:#1a73e8;--bs-btn-hover-bg:#1557b0;--bs-btn-hover-border-color:#1557b0}"
        , ".btn-outline-primary{--bs-btn-color:#1557b0;--bs-btn-border-color:#1a73e8;--bs-btn-hover-bg:#1a73e8;--bs-btn-hover-border-color:#1a73e8;--bs-btn-hover-color:#fff}"
        , ".btn-outline-dark{--bs-btn-color:#1f2937;--bs-btn-border-color:#6b7280;--bs-btn-hover-bg:#1f2937;--bs-btn-hover-border-color:#1f2937;--bs-btn-hover-color:#fff}"
        , ".btn-outline-secondary{--bs-btn-color:#374151;--bs-btn-border-color:#9ca3af;--bs-btn-hover-bg:#374151;--bs-btn-hover-border-color:#374151;--bs-btn-hover-color:#fff}"
        , ":root[data-theme='dark'] .btn-dark{--bs-btn-bg:#e8eaed;--bs-btn-border-color:#e8eaed;--bs-btn-color:#202124;--bs-btn-hover-bg:#fff;--bs-btn-hover-border-color:#fff;--bs-btn-hover-color:#202124}"
        , ":root[data-theme='dark'] .btn-outline-dark{--bs-btn-color:#e8eaed;--bs-btn-border-color:#9aa0a6;--bs-btn-hover-bg:#e8eaed;--bs-btn-hover-color:#202124}"
        , ":root[data-theme='dark'] .btn-outline-secondary{--bs-btn-color:#d1d5db;--bs-btn-border-color:#6b7280;--bs-btn-hover-bg:#374151;--bs-btn-hover-color:#fff}"
        , ":root[data-theme='dark'] .btn-outline-primary{--bs-btn-color:#8ab4f8;--bs-btn-border-color:#8ab4f8;--bs-btn-hover-bg:#1a73e8;--bs-btn-hover-border-color:#1a73e8;--bs-btn-hover-color:#fff}"
        , ".card{border-radius:.5rem}"
        , ".spacer{flex:1}"
        , "form{display:inline}"
        , ":root[data-theme='dark'] .navbar-brand svg *,:root[data-theme='dark'] .mark svg *{fill:#a989c5}"
        , ".layout{flex:1;display:flex;min-height:0}"
        , ".sidebar{width:15rem;flex-shrink:0;display:flex;flex-direction:column;gap:2px;padding:.5rem;overflow-y:auto}"
        , ".side-head{padding:.5rem .5rem .25rem;font-size:.75rem;color:var(--bs-secondary-color)}"
        , ".row-item,.sidebar .row{display:flex;align-items:center;gap:.5rem;padding:.35rem .5rem;border-radius:.375rem;color:var(--bs-body-color);text-decoration:none;margin:0}"
        , ".sidebar .row:hover,.sidebar .row.active{background:var(--bs-primary-bg-subtle);color:var(--bs-primary-text-emphasis)}"
        , ".sidebar .row .n{width:1.25rem;text-align:right;font-family:var(--font-mono);font-size:.75rem;color:var(--bs-secondary-color)}"
        , ".doc{flex:1;min-width:0;overflow-y:auto}"
        , ".dialog{padding:1.5rem;background:var(--bs-body-bg);border:1px solid var(--bs-border-color);border-radius:.5rem;box-shadow:var(--bs-box-shadow-sm);text-align:center}"
        , ".dialog h1{font-size:1.25rem;margin-bottom:.5rem}"
        , ".dialog p{color:var(--bs-secondary-color);margin-bottom:1rem}"
        , ".btn.primary{--bs-btn-color:#fff;--bs-btn-bg:var(--bs-primary);--bs-btn-border-color:var(--bs-primary);--bs-btn-hover-color:#fff;--bs-btn-hover-bg:#0b5ed7;--bs-btn-hover-border-color:#0a58ca}"
        , ".btn.outline{--bs-btn-color:var(--bs-body-color);--bs-btn-border-color:var(--bs-border-color);--bs-btn-hover-bg:var(--bs-tertiary-bg)}"
        , "@media (max-width:48em){.layout{flex-direction:column}.sidebar{width:auto;flex-direction:row;overflow-x:auto;border-right:0!important;border-bottom:1px solid var(--bs-border-color)}.sidebar .row{white-space:nowrap}.side-head{display:none}}"
        ]
  where
    fontFace :: Int -> Text -> Text
    fontFace weight name =
        "@font-face{font-family:'Nordwand Mono';font-weight:"
            <> T.pack (show weight)
            <> ";font-display:swap;src:url('/vendor/fonts/NordwandMono-"
            <> name
            <> ".woff2') format('woff2')}"

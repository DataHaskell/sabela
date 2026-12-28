{-# LANGUAGE OverloadedStrings #-}

module Hub.Gallery.Chrome (
    GalleryChrome (..),
    htmlEscape,
    page,
    pageWithSeo,
    ogTags,
    footer,
) where

import Data.Text (Text)
import qualified Data.Text as T

import Hub.Gallery.Style (galleryCss)
import Hub.Seo (SeoMeta (..), defaultSeoMeta, htmlAttrEscape, renderSeoHead)
import Hub.Theme (htmlDocument, statusBar, toolbar)

data GalleryChrome = GalleryChrome
    { gcOrigin :: Text
    , gcContact :: Maybe Text
    , gcRepoUrl :: Text
    }

htmlEscape :: Text -> Text
htmlEscape = htmlAttrEscape

defaultDesc :: Text
defaultDesc =
    "Open-source reactive notebooks and browser WebAssembly playground for interactive Haskell, plotting, DataFrames, and data science."

-- | Render a gallery page using default SEO metadata for @relPath@.
page :: GalleryChrome -> Text -> Text -> Text -> Text -> Text -> Text
page chrome title relPath =
    pageWithSeo
        chrome
        (defaultSeoMeta (gcOrigin chrome) title defaultDesc relPath)

-- | Render a gallery page with explicit SEO and Schema.org JSON-LD metadata.
pageWithSeo :: GalleryChrome -> SeoMeta -> Text -> Text -> Text -> Text
pageWithSeo chrome seo location controls body =
    htmlDocument
        (htmlEscape (smTitle seo))
        (renderSeoHead seo)
        galleryCss
        (toolbar location (controls <> nav) <> body <> footer chrome)
  where
    nav =
        "<a class=\"nav-link px-2 small fw-medium text-body\" href=\"/gallery#gallery\">Examples</a>"
            <> "<a class=\"nav-link px-2 small fw-medium text-body\" href=\""
            <> htmlEscape (gcRepoUrl chrome)
            <> "\">GitHub</a>"
            <> "<button type=\"button\" class=\"nav-link px-2 small fw-medium text-body bg-transparent border-0\" onclick=\"window.sabelaToggleTheme&amp;&amp;sabelaToggleTheme()\">Theme</button>"
            <> "<a class=\"nav-link px-2 small fw-medium text-body\" href=\"/_hub/login\">Sign in</a>"
            <> "<a class=\"btn btn-sm btn-primary\" href=\"/playground\">Open playground</a>"

ogTags :: GalleryChrome -> Text -> Text -> Text
ogTags chrome title relPath =
    renderSeoHead (defaultSeoMeta (gcOrigin chrome) title defaultDesc relPath)

footer :: GalleryChrome -> Text
footer chrome =
    statusBar $
        "<span>Sabela is open source. Run any notebook locally: <a href=\""
            <> gcRepoUrl chrome
            <> "?utm_source=gallery\">"
            <> htmlEscape (T.replace "https://" "" (gcRepoUrl chrome))
            <> "</a></span><span class=\"spacer\"></span>"
            <> maybe "" contactLine (gcContact chrome)
  where
    contactLine c =
        "<span>Want a hosted account? <a href=\"mailto:"
            <> c
            <> "?subject=Gallery%20access%20request\">Request access</a></span>"

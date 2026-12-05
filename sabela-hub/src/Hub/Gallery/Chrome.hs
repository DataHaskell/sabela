{-# LANGUAGE OverloadedStrings #-}

module Hub.Gallery.Chrome (
    GalleryChrome (..),
    htmlEscape,
    page,
    ogTags,
    footer,
) where

import Data.Text (Text)
import qualified Data.Text as T

import Hub.Gallery.Style (galleryCss)
import Hub.Theme (htmlDocument, statusBar, toolbar)

data GalleryChrome = GalleryChrome
    { gcOrigin :: Text
    , gcContact :: Maybe Text
    , gcRepoUrl :: Text
    }

htmlEscape :: Text -> Text
htmlEscape =
    T.replace "\"" "&quot;"
        . T.replace ">" "&gt;"
        . T.replace "<" "&lt;"
        . T.replace "&" "&amp;"

{- | A gallery page: the top bar (with an escaped location and any page
controls), the given body, and the status bar.
-}
page :: GalleryChrome -> Text -> Text -> Text -> Text -> Text -> Text
page chrome title relPath location controls body =
    htmlDocument
        (htmlEscape title)
        (ogTags chrome title relPath)
        galleryCss
        (toolbar location (controls <> nav) <> body <> footer chrome)
  where
    nav =
        "<a class=\"btn\" href=\"https://github.com/DataHaskell/sabela\">Source</a>"
            <> "<a class=\"btn primary\" href=\"/_hub/login\">Sign in</a>"

ogTags :: GalleryChrome -> Text -> Text -> Text
ogTags chrome title relPath =
    meta' "og:title" (htmlEscape title)
        <> meta' "og:description" "Curated reactive Haskell notebooks."
        <> meta' "og:url" (gcOrigin chrome <> relPath)
        <> meta' "og:image" (gcOrigin chrome <> "/gallery/og.png")
        <> "<meta name=\"twitter:card\" content=\"summary_large_image\">"
  where
    meta' k v =
        "<meta property=\"" <> k <> "\" content=\"" <> v <> "\">"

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

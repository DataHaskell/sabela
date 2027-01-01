{-# LANGUAGE OverloadedStrings #-}

{- | Leaf SEO and GEO metadata primitives: @<head>@ tags, JSON-LD escaping,
@robots.txt@, and tag topic descriptions (zero gallery-store dependencies).
-}
module Hub.Seo (
    SeoMeta (..),
    defaultSeoMeta,
    htmlAttrEscape,
    encodeJsonLd,
    renderSeoHead,
    renderRobotsTxt,
    tagTopicMeta,
) where

import Data.Aeson (Value, encode)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

data SeoMeta = SeoMeta
    { smTitle :: Text
    , smDescription :: Text
    , smCanonicalUrl :: Text
    , smOgImageUrl :: Text
    , smFeedUrl :: Text
    , smLlmsUrl :: Text
    , smOgType :: Text
    , smNoIndex :: Bool
    , smJsonLd :: Maybe Value
    }

defaultSeoMeta :: Text -> Text -> Text -> Text -> SeoMeta
defaultSeoMeta origin title desc relPath =
    SeoMeta
        { smTitle = title
        , smDescription = desc
        , smCanonicalUrl = origin <> relPath
        , smOgImageUrl = origin <> "/gallery/og.png"
        , smFeedUrl = origin <> "/gallery/feed.xml"
        , smLlmsUrl = origin <> "/llms.txt"
        , smOgType = "website"
        , smNoIndex = False
        , smJsonLd = Nothing
        }

htmlAttrEscape :: Text -> Text
htmlAttrEscape =
    T.replace "\"" "&quot;"
        . T.replace ">" "&gt;"
        . T.replace "<" "&lt;"
        . T.replace "&" "&amp;"

{- | Serialize JSON-LD escaping @<@ and @>@ as Unicode escapes so inline
@<script type="application/ld+json">@ blocks never emit raw HTML tags.
-}
encodeJsonLd :: Value -> Text
encodeJsonLd =
    T.replace ">" "\\u003e"
        . T.replace "<" "\\u003c"
        . TE.decodeUtf8
        . BL.toStrict
        . encode

renderSeoHead :: SeoMeta -> Text
renderSeoHead sm =
    T.concat
        [ metaName "description" desc
        , metaName "robots" robotsVal
        , "<link rel=\"canonical\" href=\"" <> url <> "\">"
        , if T.null (smFeedUrl sm)
            then ""
            else
                "<link rel=\"alternate\" type=\"application/rss+xml\" "
                    <> "title=\"Sabela Reactive Haskell Notebooks\" href=\""
                    <> htmlAttrEscape (smFeedUrl sm)
                    <> "\">"
        , if T.null (smLlmsUrl sm)
            then ""
            else
                "<link rel=\"alternate\" type=\"text/markdown\" "
                    <> "title=\"Sabela LLM Summary (llms.txt)\" href=\""
                    <> htmlAttrEscape (smLlmsUrl sm)
                    <> "\">"
        , metaProp "og:site_name" "Sabela"
        , metaProp "og:type" (htmlAttrEscape (smOgType sm))
        , metaProp "og:title" title
        , metaProp "og:description" desc
        , metaProp "og:url" url
        , metaProp "og:image" img
        , metaProp "og:image:width" "1200"
        , metaProp "og:image:height" "630"
        , metaProp
            "og:image:alt"
            "Sabela — Reactive notebooks for Haskell"
        , metaName "twitter:card" "summary_large_image"
        , metaName "twitter:title" title
        , metaName "twitter:description" desc
        , metaName "twitter:image" img
        , maybe "" renderLd (smJsonLd sm)
        ]
  where
    title = htmlAttrEscape (smTitle sm)
    desc = htmlAttrEscape (smDescription sm)
    url = htmlAttrEscape (smCanonicalUrl sm)
    img = htmlAttrEscape (smOgImageUrl sm)
    robotsVal
        | smNoIndex sm = "noindex, nofollow"
        | otherwise = "index, follow, max-image-preview:large, max-snippet:-1"
    metaName k v = "<meta name=\"" <> k <> "\" content=\"" <> v <> "\">"
    metaProp k v = "<meta property=\"" <> k <> "\" content=\"" <> v <> "\">"
    renderLd v =
        "<script type=\"application/ld+json\">"
            <> encodeJsonLd v
            <> "</script>"

renderRobotsTxt :: Text -> Text
renderRobotsTxt origin =
    T.unlines $
        [ "User-agent: *"
        , "Allow: /"
        , "Allow: /gallery"
        , "Allow: /playground"
        , "Allow: /s/"
        , "Allow: /c/"
        , "Allow: /_hub/wasm"
        , "Allow: /_hub/source/"
        , "Allow: /llms.txt"
        , "Allow: /llms-full.txt"
        , "Disallow: /_hub/admin"
        , "Disallow: /_hub/cli-auth"
        , "Disallow: /_hub/login"
        , "Disallow: /_hub/logout"
        , "Disallow: /_hub/oauth"
        , "Disallow: /_hub/publish"
        , "Disallow: /_hub/shares"
        , "Disallow: /_hub/try"
        , "Disallow: /_hub/fork"
        , "Disallow: /_hub/use"
        , "Disallow: /api/"
        , ""
        ]
            ++ concatMap aiBotBlock aiBots
            ++ ["Sitemap: " <> origin <> "/sitemap.xml"]
  where
    aiBots =
        [ "GPTBot"
        , "OAI-SearchBot"
        , "ChatGPT-User"
        , "ClaudeBot"
        , "anthropic-ai"
        , "PerplexityBot"
        , "Google-Extended"
        , "Applebot-Extended"
        ]
    aiBotBlock bot =
        [ "User-agent: " <> bot
        , "Allow: /"
        , "Disallow: /_hub/admin"
        , "Disallow: /_hub/oauth"
        , "Disallow: /api/"
        , ""
        ]

tagTopicMeta :: Text -> (Text, Text)
tagTopicMeta tag = case tag of
    "dataframe" ->
        ( "Haskell DataFrames & Data Science Notebooks — Sabela"
        , "Haskell notebooks using typed DataFrames for data exploration, filtering, and plotting."
        )
    "wasm" ->
        ( "Browser Playground Notebooks (WebAssembly) — Sabela"
        , "Haskell notebooks that run directly in your browser using MicroHs compiled to WebAssembly."
        )
    "widgets" ->
        ( "Interactive Widgets & Reactive Controls — Sabela"
        , "Haskell notebooks with sliders, selectors, tables, and reactive outputs."
        )
    "regression" ->
        ( "Regression & Modeling Notebooks — Sabela"
        , "Statistical modeling and regression notebooks in Haskell using DataFrames and Hasktorch."
        )
    "hasktorch" ->
        ( "Hasktorch Notebooks — Sabela"
        , "Haskell notebooks using Hasktorch and DataFrames."
        )
    "python" ->
        ( "Haskell + Python Interop Notebooks — Sabela"
        , "Notebooks combining Haskell cells with inline Python and Matplotlib."
        )
    "matplotlib" ->
        ( "Plotting with Haskell & Matplotlib — Sabela"
        , "Notebooks that pass Haskell data into inline Python for Matplotlib plots."
        )
    "frp" ->
        ( "Functional Reactive Programming Notebooks — Sabela"
        , "Functional reactive programming (FRP) examples and SVG animations in Haskell."
        )
    "tutorial" ->
        ( "Haskell Tutorials & Runnable Guides — Sabela"
        , "Runnable Haskell tutorials and guides you can edit in the browser."
        )
    _ ->
        ( "#" <> tag <> " — Sabela"
        , "Haskell notebooks tagged #" <> tag <> " on Sabela."
        )

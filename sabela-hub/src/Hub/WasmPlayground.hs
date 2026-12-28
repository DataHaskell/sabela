{-# LANGUAGE OverloadedStrings #-}

{- | Serves the Sabela IDE (@wasm-index.html@) at @/playground@ and @/_hub/wasm@
with @sabela-wasm-backend.js@ and SEO/GEO metadata injected so MicroHs WASM
acts as a crawlable in-browser Haskell playground.
-}
module Hub.WasmPlayground (
    injectWasmBackend,
    injectWasmPlayground,
    injectWasmShare,
    serveWasmIde,
    serveWasmPlayground,
) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types (status200, status503)
import Network.Wai (Response, responseLBS)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Hub.Gallery.Chrome (GalleryChrome (..))
import Hub.Seo (
    SeoMeta (..),
    defaultSeoMeta,
    renderSeoHead,
 )
import Hub.Seo.Schema (playgroundJsonLd)
import Hub.Seo.Share (enrichShareHtml)
import Hub.Share (Share (..))
import Hub.Types (ExportMode (..))

wasmHeadTags :: BS.ByteString
wasmHeadTags =
    "<script src=\"/_hub/assets/sabela-wasm-backend.js\"></script>"

injectWasmBackend :: BS.ByteString -> BS.ByteString
injectWasmBackend html =
    case BS.breakSubstring "<head>" html of
        (before, rest)
            | not (BS.null rest) ->
                before <> "<head>" <> wasmHeadTags <> BS.drop 6 rest
        _ -> wasmHeadTags <> html

injectWasmPlayground :: GalleryChrome -> BS.ByteString -> BS.ByteString
injectWasmPlayground chrome html =
    injectBodyNoscript playgroundNoscript (injectHead (upgradeTitle stripped))
  where
    origin = gcOrigin chrome
    pTitle =
        "Haskell Playground \8212 Interactive Reactive Haskell in Your Browser | Sabela"
    pDesc =
        "Run interactive Haskell directly in your browser with Sabela's WebAssembly Haskell playground. Zero-install reactive notebook cells, live widgets, SVG plotting, animations, and functional data exploration."
    seo =
        (defaultSeoMeta origin pTitle pDesc "/playground")
            { smJsonLd = Just (playgroundJsonLd origin (gcRepoUrl chrome))
            }
    seoHead = TE.encodeUtf8 (renderSeoHead seo) <> wasmHeadTags
    stripped =
        replaceFirstBs
            "<meta name=\"description\" content=\"Sabela \8212 reactive notebook IDE and interactive playground for Haskell, plotting, widgets, and data science.\" />"
            ""
            html
    upgradeTitle =
        replaceFirstBs
            "<title>Sabela Notebook</title>"
            (TE.encodeUtf8 ("<title>" <> pTitle <> "</title>"))
    injectHead bs =
        case BS.breakSubstring "<head>" bs of
            (before, rest)
                | not (BS.null rest) ->
                    before <> "<head>" <> seoHead <> BS.drop 6 rest
            _ -> seoHead <> bs

playgroundNoscript :: BS.ByteString
playgroundNoscript =
    TE.encodeUtf8 . T.concat $
        [ "<noscript><main class=\"sabela-noscript-playground\">"
        , "<h1>Sabela Haskell Playground \8212 Interactive Reactive Haskell in Your Browser</h1>"
        , "<p>Run interactive Haskell notebooks directly in your browser powered by MicroHs WebAssembly. "
        , "Edit any cell or slider to re-run dependent cells automatically, draw SVG plots and functional reactive animations, "
        , "and explore typed DataFrames with zero local installation.</p>"
        , "<p><a href=\"/gallery\">Browse Reactive Haskell &amp; Data Science Notebooks</a> \183 "
        , "<a href=\"/c/1ea40000\">Learn You a Haskell Interactive Edition</a> \183 "
        , "<a href=\"/llms.txt\">LLM Guide (llms.txt)</a></p>"
        , "</main></noscript>"
        ]

injectWasmShare ::
    Text -> Text -> Bool -> Text -> Text -> BS.ByteString -> BS.ByteString
injectWasmShare slug title runnable reason sourceMd html =
    enrichShareHtml
        emptyChrome
        slug
        (Just syntheticShare)
        Nothing
        []
        (Just sourceMd)
        withWasmShare
  where
    emptyChrome =
        GalleryChrome
            { gcOrigin = ""
            , gcContact = Nothing
            , gcRepoUrl = "https://github.com/DataHaskell/sabela"
            }
    syntheticShare =
        Share
            { shareSlug = slug
            , shareOwner = ""
            , shareMode = ExpDashboard
            , shareCreatedAt = ""
            , shareTitle = title
            }
    withWasmShare =
        case BS.breakSubstring "<head>" html of
            (before, rest)
                | not (BS.null rest) ->
                    before <> "<head>" <> shareTags <> BS.drop 6 rest
            _ -> shareTags <> html
    shareTags =
        "<script>window.SABELA_SHARE_SLUG="
            <> jsStr slug
            <> ";window.SABELA_SHARE_TITLE="
            <> jsStr title
            <> ";window.SABELA_SHARE_RUNNABLE="
            <> (if runnable then "true" else "false")
            <> ";window.SABELA_SHARE_REASON="
            <> jsStr reason
            <> ";</script>"
            <> "<script type=\"application/notebook+markdown\" id=\"sabela-share-source\">"
            <> TE.encodeUtf8
                ( T.replace
                    "</script"
                    "<\\/script"
                    (T.replace "</SCRIPT" "<\\/SCRIPT" sourceMd)
                )
            <> "</script>"
            <> wasmHeadTags
    jsStr t =
        "\""
            <> TE.encodeUtf8
                ( T.replace "<" "\\u003c"
                    . T.replace ">" "\\u003e"
                    . T.replace "\"" "\\\""
                    . T.replace "\\" "\\\\"
                    $ t
                )
            <> "\""

serveWasmIde :: FilePath -> (Response -> IO b) -> IO b
serveWasmIde =
    serveWasmPlayground
        GalleryChrome
            { gcOrigin = ""
            , gcContact = Nothing
            , gcRepoUrl = "https://github.com/DataHaskell/sabela"
            }

serveWasmPlayground :: GalleryChrome -> FilePath -> (Response -> IO b) -> IO b
serveWasmPlayground chrome assetsDir respond = do
    let indexPath = assetsDir </> "wasm-index.html"
    exists <- doesFileExist indexPath
    if not exists
        then
            respond $
                responseLBS
                    status503
                    [("Content-Type", "text/plain; charset=utf-8")]
                    "WASM IDE bundle missing (run `make hub-assets`)."
        else do
            raw <- BS.readFile indexPath
            respond $
                responseLBS
                    status200
                    [("Content-Type", "text/html; charset=utf-8")]
                    (BL.fromStrict (injectWasmPlayground chrome raw))

replaceFirstBs ::
    BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
replaceFirstBs needle repl hay =
    case BS.breakSubstring needle hay of
        (before, rest)
            | not (BS.null rest) ->
                before <> repl <> BS.drop (BS.length needle) rest
        _ -> hay

injectBodyNoscript :: BS.ByteString -> BS.ByteString -> BS.ByteString
injectBodyNoscript payload hay =
    case BS.breakSubstring "<body" hay of
        (_, rest) | BS.null rest -> hay
        (before, rest) ->
            case BS.elemIndex 0x3e rest of
                Nothing -> hay
                Just i ->
                    let (openTag, afterBody) = BS.splitAt (i + 1) rest
                     in before <> openTag <> payload <> afterBody

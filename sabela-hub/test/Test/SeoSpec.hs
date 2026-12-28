{-# LANGUAGE OverloadedStrings #-}

module Test.SeoSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as T
import Hub.Gallery (
    CollectionView (..),
    GalleryItem (..),
    addFeatured,
    newGalleryStore,
 )
import Hub.Gallery.Chrome (GalleryChrome (..))
import Hub.Gallery.Feed (renderSitemap)
import Hub.Gallery.Render (renderGallery)
import Hub.Proxy (hubApp)
import Hub.Seo (
    SeoMeta (..),
    defaultSeoMeta,
    renderRobotsTxt,
    renderSeoHead,
 )
import Hub.Seo.Llms (renderLlmsFullTxt, renderLlmsTxt)
import Hub.Seo.Schema (shareJsonLd)
import Hub.Seo.Share (enrichShareHtml)
import Hub.Session (newSessionManager)
import Hub.Share (
    Share (..),
    newShareStore,
    publishShareRaw,
    writeShareSource,
 )
import Hub.Types (ExportMode (..), HubConfig (..))
import Hub.Users (newUserStore)
import Hub.WasmPlayground (injectWasmPlayground, injectWasmShare)
import qualified Network.HTTP.Client as HC
import qualified Network.HTTP.Client.TLS as TLS
import Network.HTTP.Types (hContentType, status200)
import Network.Wai (defaultRequest)
import Network.Wai.Test (
    request,
    runSession,
    setPath,
    simpleBody,
    simpleHeaders,
    simpleStatus,
 )
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath ((</>))
import Test.Hspec
import Test.MockEcs (mockEcsBackend, newMockState, testConfig)
import Test.ProxyHelpers (makeAppFull)

chrome :: GalleryChrome
chrome =
    GalleryChrome
        { gcOrigin = "https://sabela.datahaskell.com"
        , gcContact = Nothing
        , gcRepoUrl = "https://github.com/DataHaskell/sabela"
        }

sampleShare :: Text -> Text -> Share
sampleShare slug =
    Share slug "curators@sabela.dev" ExpDashboard "2026-06-12T00:00:00Z"

spec :: Spec
spec = describe "Hub SEO & GEO" $ do
    describe "renderRobotsTxt" $
        it
            "allows search and AI crawlers, blocks private routes, and points to sitemap.xml" $ do
            let txt = renderRobotsTxt "https://sabela.datahaskell.com"
            txt `shouldSatisfy` T.isInfixOf "Allow: /playground"
            txt `shouldSatisfy` T.isInfixOf "Allow: /llms.txt"
            txt `shouldSatisfy` T.isInfixOf "User-agent: GPTBot"
            txt `shouldSatisfy` T.isInfixOf "User-agent: ClaudeBot"
            txt `shouldSatisfy` T.isInfixOf "User-agent: PerplexityBot"
            txt `shouldSatisfy` T.isInfixOf "Disallow: /_hub/admin"
            txt
                `shouldSatisfy` T.isInfixOf "Sitemap: https://sabela.datahaskell.com/sitemap.xml"

    describe "renderLlmsTxt and renderLlmsFullTxt" $ do
        let items =
                [ GItemShare
                    (sampleShare "ca1f0001" "California Housing")
                    ["dataframe", "regression"]
                    (Just "DataHaskell")
                , GItemCollection
                    CollectionView
                        { cvCid = "1ea40000"
                        , cvTitle = "Learn You a Haskell"
                        , cvDescription = "Interactive Haskell book."
                        , cvMembers = [sampleShare "1ea40001" "Introduction"]
                        , cvTags = ["haskell", "tutorial"]
                        }
                ]
        it
            "summarizes all target capabilities and links shares plus raw Markdown sources" $ do
            let out = renderLlmsTxt (gcOrigin chrome) (gcRepoUrl chrome) items
            out `shouldSatisfy` T.isInfixOf "Reactive notebooks"
            out `shouldSatisfy` T.isInfixOf "Haskell playground"
            out `shouldSatisfy` T.isInfixOf "Interactive Haskell"
            out `shouldSatisfy` T.isInfixOf "Plotting in Haskell"
            out `shouldSatisfy` T.isInfixOf "Data science in Haskell"
            out `shouldSatisfy` T.isInfixOf "https://sabela.datahaskell.com/playground"
            out `shouldSatisfy` T.isInfixOf "https://sabela.datahaskell.com/s/ca1f0001"
            out
                `shouldSatisfy` T.isInfixOf "https://sabela.datahaskell.com/_hub/source/ca1f0001"

        it "expands llms-full.txt with code examples, FAQs, and collection chapters" $ do
            let full = renderLlmsFullTxt (gcOrigin chrome) (gcRepoUrl chrome) items
            full `shouldSatisfy` T.isInfixOf "ghc-lib-parser"
            full `shouldSatisfy` T.isInfixOf "D.describeColumns"
            full `shouldSatisfy` T.isInfixOf "https://sabela.datahaskell.com/s/1ea40001"

    describe "renderSeoHead" $
        it "emits description, canonical, OpenGraph, Twitter, and XSS-safe JSON-LD" $ do
            let ld =
                    shareJsonLd
                        "https://sabela.datahaskell.com"
                        "aa11"
                        "<script>bad</script>"
                        Nothing
                        []
                seo =
                    (defaultSeoMeta "https://sabela.datahaskell.com" "Demo" "Desc" "/s/aa11")
                        { smJsonLd = Just ld
                        }
                out = renderSeoHead seo
            out `shouldSatisfy` T.isInfixOf "<meta name=\"description\" content=\"Desc\">"
            out
                `shouldSatisfy` T.isInfixOf
                    "<link rel=\"canonical\" href=\"https://sabela.datahaskell.com/s/aa11\">"
            out `shouldSatisfy` T.isInfixOf "application/ld+json"
            out `shouldSatisfy` (not . T.isInfixOf "<script>bad</script>")
            out `shouldSatisfy` T.isInfixOf "\\u003cscript\\u003e"

    describe "landing page and sitemap" $ do
        let items =
                [ GItemShare
                    (sampleShare "ca1f0001" "California Housing")
                    ["dataframe", "hasktorch"]
                    (Just "DataHaskell")
                , GItemCollection
                    CollectionView
                        { cvCid = "1ea40000"
                        , cvTitle = "Learn You a Haskell"
                        , cvDescription = "Runnable book."
                        , cvMembers = [sampleShare "1ea40001" "Introduction"]
                        , cvTags = ["tutorial"]
                        }
                ]
        it
            "includes canonical root, capability pillars, card descriptions, and SoftwareApplication + FAQPage JSON-LD" $ do
            let out = renderGallery chrome Nothing items
            out
                `shouldSatisfy` T.isInfixOf "<link rel=\"canonical\" href=\"https://sabela.datahaskell.com/\">"
            out `shouldSatisfy` T.isInfixOf "SoftwareApplication"
            out `shouldSatisfy` T.isInfixOf "FAQPage"
            out `shouldSatisfy` T.isInfixOf "Haskell Playground"
            out `shouldSatisfy` T.isInfixOf "Plotting &amp; Visualization"
            out `shouldSatisfy` T.isInfixOf "Data Science in Haskell"
            out `shouldSatisfy` T.isInfixOf "linear regression in Hasktorch"

        it "gives tag pages topic-focused title, description, and canonical URL" $ do
            let out = renderGallery chrome (Just "dataframe") items
            out
                `shouldSatisfy` T.isInfixOf "Haskell DataFrames &amp; Data Science Notebooks"
            out
                `shouldSatisfy` T.isInfixOf
                    "<link rel=\"canonical\" href=\"https://sabela.datahaskell.com/gallery?tag=dataframe\">"

        it
            "lists /, /playground, /llms.txt, and collection member chapters in sitemap.xml" $ do
            let xml = renderSitemap chrome items
            xml `shouldSatisfy` T.isInfixOf "<loc>https://sabela.datahaskell.com/</loc>"
            xml
                `shouldSatisfy` T.isInfixOf "<loc>https://sabela.datahaskell.com/playground</loc>"
            xml
                `shouldSatisfy` T.isInfixOf "<loc>https://sabela.datahaskell.com/llms.txt</loc>"
            xml
                `shouldSatisfy` T.isInfixOf "<loc>https://sabela.datahaskell.com/s/1ea40001</loc>"
            xml `shouldSatisfy` T.isInfixOf "<lastmod>2026-06-12</lastmod>"

    describe "playground and share HTML enrichment" $ do
        let rawIde =
                "<!doctype html><html><head><title>Sabela Notebook</title></head>"
                    <> "<body><div id=\"notebook\"></div></body></html>"
        it
            "enriches /playground with playground title, WebApplication JSON-LD, and crawlable noscript summary" $ do
            let out = T.pack (LC8.unpack (LC8.fromStrict (injectWasmPlayground chrome rawIde)))
            out `shouldSatisfy` T.isInfixOf "<title>Haskell Playground"
            out `shouldSatisfy` T.isInfixOf "WebApplication"
            out `shouldSatisfy` T.isInfixOf "sabela-noscript-playground"

        it
            "enriches WASM shares with notebook title, TechArticle JSON-LD, and noscript rendered prose + code" $ do
            let md = "# Iris\n\nInteractive scatter plot.\n\n```haskell\nx = 42\n```\n"
                out =
                    T.pack
                        ( LC8.unpack
                            (LC8.fromStrict (injectWasmShare "1a150001" "Iris Classifier" True "" md rawIde))
                        )
            out `shouldSatisfy` T.isInfixOf "<title>Iris Classifier"
            out `shouldSatisfy` T.isInfixOf "TechArticle"
            out `shouldSatisfy` T.isInfixOf "sabela-noscript-notebook"
            out `shouldSatisfy` T.isInfixOf "Interactive scatter plot."
            out `shouldSatisfy` T.isInfixOf "language-haskell"

        it "is idempotent when enriching an already-enriched share at serve time" $ do
            let s = sampleShare "ca1f0001" "California Housing"
                once =
                    enrichShareHtml
                        chrome
                        "ca1f0001"
                        (Just s)
                        (Just "DataHaskell")
                        ["dataframe"]
                        (Just "hello")
                        rawIde
                twice =
                    enrichShareHtml
                        chrome
                        "ca1f0001"
                        (Just s)
                        (Just "DataHaskell")
                        ["dataframe"]
                        (Just "hello")
                        once
            twice `shouldBe` once

    describe "HTTP routes" $ do
        it "serves /robots.txt as text/plain" $ do
            (app, _, _) <- makeAppFull
            resp <- runSession (request (setPath defaultRequest "/robots.txt")) app
            simpleStatus resp `shouldBe` status200
            lookup hContentType (simpleHeaders resp)
                `shouldBe` Just "text/plain; charset=utf-8"
            LC8.unpack (simpleBody resp) `shouldSatisfy` isInfixOf "Sitemap:"

        it "serves /llms.txt and /llms-full.txt as text/markdown" $ do
            (app, store, gallery) <- makeAppFull
            publishShareRaw
                store
                (sampleShare "ca1f0001" "California Housing")
                "<html></html>"
                (Just "# Housing")
            addFeatured gallery "ca1f0001"
            r1 <- runSession (request (setPath defaultRequest "/llms.txt")) app
            r2 <- runSession (request (setPath defaultRequest "/llms-full.txt")) app
            simpleStatus r1 `shouldBe` status200
            simpleStatus r2 `shouldBe` status200
            lookup hContentType (simpleHeaders r1)
                `shouldBe` Just "text/markdown; charset=utf-8"
            LC8.unpack (simpleBody r1) `shouldSatisfy` isInfixOf "/s/ca1f0001"
            LC8.unpack (simpleBody r2) `shouldSatisfy` isInfixOf "ghc-lib-parser"

        it "serves /playground and /gallery/og.png from configured assets" $ do
            base <- getTemporaryDirectory
            let assets = base </> "sabela-seo-assets-test"
            createDirectoryIfMissing True assets
            BS.writeFile (assets </> "og.png") "\x89PNG\r\n\x1a\n"
            BS.writeFile
                (assets </> "wasm-index.html")
                "<!doctype html><html><head><title>Sabela Notebook</title></head><body></body></html>"
            ms <- newMockState
            let cfg = testConfig{hcAssetsDir = T.pack assets}
            sm <- newSessionManager (mockEcsBackend ms) cfg
            mgr <- HC.newManager TLS.tlsManagerSettings
            store <- newShareStore (assets </> "shares")
            users <- newUserStore (assets </> "users") Nothing
            gallery <- newGalleryStore (assets </> "gallery")
            app <- hubApp sm store users gallery mgr
            rOg <- runSession (request (setPath defaultRequest "/gallery/og.png")) app
            rPg <- runSession (request (setPath defaultRequest "/playground")) app
            simpleStatus rOg `shouldBe` status200
            lookup hContentType (simpleHeaders rOg) `shouldBe` Just "image/png"
            simpleStatus rPg `shouldBe` status200
            LC8.unpack (simpleBody rPg)
                `shouldSatisfy` isInfixOf "<title>Haskell Playground"

        it "dynamically enriches legacy /s/<slug> shares on serve" $ do
            (app, store, _) <- makeAppFull
            publishShareRaw
                store
                (sampleShare "ca1f0001" "California Housing")
                "<!doctype html><html><head><title>Sabela Notebook</title></head><body></body></html>"
                Nothing
            writeShareSource store "ca1f0001" "## Regression\n\nLinear model in Haskell."
            resp <- runSession (request (setPath defaultRequest "/s/ca1f0001")) app
            simpleStatus resp `shouldBe` status200
            let body = LC8.unpack (simpleBody resp)
            body `shouldSatisfy` isInfixOf "<title>California Housing"
            body `shouldSatisfy` isInfixOf "Linear model in Haskell."
            body `shouldSatisfy` isInfixOf "TechArticle"

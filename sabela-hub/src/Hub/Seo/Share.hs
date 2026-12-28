{-# LANGUAGE OverloadedStrings #-}

{- | Pure SEO/GEO HTML enrichment for shared notebooks (@/s/<slug>@): upgrades
generic IDE or dashboard shells with notebook @<title>@, canonical/OpenGraph
tags, @TechArticle@ JSON-LD, and crawlable @<noscript>@ prose and code.
-}
module Hub.Seo.Share (
    enrichShareHtml,
    noscriptNotebookHtml,
) where

import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Hub.Gallery.Chrome (GalleryChrome (..))
import Hub.Gallery.SeedRender (renderBody)
import Hub.Seo (
    SeoMeta (..),
    defaultSeoMeta,
    htmlAttrEscape,
    renderSeoHead,
 )
import Hub.Seo.Schema (curatedSummary, shareJsonLd)
import Hub.Share (Share (..))

noscriptNotebookHtml :: Text -> Text -> Text
noscriptNotebookHtml title md =
    "<noscript><article class=\"sabela-noscript-notebook\"><h1>"
        <> htmlAttrEscape title
        <> "</h1>"
        <> renderBody md
        <> "</article></noscript>"

enrichShareHtml ::
    GalleryChrome ->
    Text ->
    Maybe Share ->
    Maybe Text ->
    [Text] ->
    Maybe Text ->
    BS.ByteString ->
    BS.ByteString
enrichShareHtml chrome slug mShare mAuthor tags mSource rawHtml =
    withNoscript (withHead upgradedTitle)
  where
    rawTitle = maybe "Haskell Notebook" shareTitle mShare
    fullTitle = rawTitle <> " \8212 Interactive Haskell Notebook | Sabela"
    desc =
        fromMaybe
            ("Interactive reactive Haskell notebook on Sabela: " <> rawTitle <> ".")
            (curatedSummary slug)
    origin = gcOrigin chrome
    seo =
        (defaultSeoMeta origin fullTitle desc ("/s/" <> slug))
            { smOgType = "article"
            , smJsonLd = Just (shareJsonLd origin slug rawTitle mAuthor tags)
            }
    mdLink =
        "<link rel=\"alternate\" type=\"text/markdown\" title=\"Notebook Markdown source\" href=\""
            <> htmlAttrEscape (origin <> "/_hub/source/" <> slug)
            <> "\">"
    seoBytes = TE.encodeUtf8 (renderSeoHead seo <> mdLink)
    titleBytes =
        TE.encodeUtf8 ("<title>" <> htmlAttrEscape fullTitle <> "</title>")

    upgradedTitle
        | "<title>Sabela Notebook</title>" `BS.isInfixOf` rawHtml =
            replaceFirstBs "<title>Sabela Notebook</title>" titleBytes rawHtml
        | "<title>Sabela Dashboard</title>" `BS.isInfixOf` rawHtml =
            replaceFirstBs "<title>Sabela Dashboard</title>" titleBytes rawHtml
        | "<title>Sabela Slideshow</title>" `BS.isInfixOf` rawHtml =
            replaceFirstBs "<title>Sabela Slideshow</title>" titleBytes rawHtml
        | otherwise = rawHtml

    strippedDefaultDesc =
        stripDefaultEditorDesc upgradedTitle

    withHead bs
        | "rel=\"canonical\"" `BS.isInfixOf` bs = bs
        | otherwise = injectAfter "<head>" seoBytes strippedDefaultDesc

    withNoscript bs = case mSource of
        Just md
            | not (T.null (T.strip md))
            , not ("sabela-noscript-notebook" `BS.isInfixOf` bs)
            , not ("<main class=\"doc\">" `BS.isInfixOf` bs) ->
                injectAfterOpenBody
                    (TE.encodeUtf8 (noscriptNotebookHtml rawTitle md))
                    bs
        _ -> bs

stripDefaultEditorDesc :: BS.ByteString -> BS.ByteString
stripDefaultEditorDesc =
    replaceFirstBs
        "<meta name=\"description\" content=\"Sabela \8212 reactive notebook IDE and interactive playground for Haskell, plotting, widgets, and data science.\" />"
        ""

replaceFirstBs ::
    BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
replaceFirstBs needle repl hay =
    case BS.breakSubstring needle hay of
        (before, rest)
            | not (BS.null rest) ->
                before <> repl <> BS.drop (BS.length needle) rest
        _ -> hay

injectAfter :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
injectAfter marker payload hay =
    case BS.breakSubstring marker hay of
        (before, rest)
            | not (BS.null rest) ->
                before <> marker <> payload <> BS.drop (BS.length marker) rest
        _ -> hay

injectAfterOpenBody :: BS.ByteString -> BS.ByteString -> BS.ByteString
injectAfterOpenBody payload hay =
    case BS.breakSubstring "<body" hay of
        (_, rest) | BS.null rest -> hay
        (before, rest) ->
            case BS.elemIndex 0x3e rest of
                Nothing -> hay
                Just i ->
                    let (openTag, afterBody) = BS.splitAt (i + 1) rest
                     in before <> openTag <> payload <> afterBody

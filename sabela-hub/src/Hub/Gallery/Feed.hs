{-# LANGUAGE OverloadedStrings #-}

module Hub.Gallery.Feed (
    renderFeed,
    renderSitemap,
) where

import Control.Monad (join)
import Data.Char (isDigit)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T

import Hub.Gallery.Chrome (GalleryChrome (..), htmlEscape)
import Hub.Gallery.Store (CollectionView (..), GalleryItem (..))
import Hub.Seo.Schema (itemSummary)
import Hub.Share (Share (..), validSlug)

itemRel :: GalleryItem -> Text
itemRel (GItemShare s _ _)
    | validSlug (shareSlug s) = "/s/" <> shareSlug s
    | otherwise = "#"
itemRel (GItemCollection cv)
    | validSlug (cvCid cv) = "/c/" <> cvCid cv
    | otherwise = "#"

itemTitle' :: GalleryItem -> Text
itemTitle' (GItemShare s _ _) = shareTitle s
itemTitle' (GItemCollection cv) = cvTitle cv

absUrl :: GalleryChrome -> GalleryItem -> Text
absUrl chrome i = gcOrigin chrome <> itemRel i

renderFeed :: GalleryChrome -> [GalleryItem] -> Text
renderFeed chrome items =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        <> "<rss version=\"2.0\" xmlns:atom=\"http://www.w3.org/2005/Atom\"><channel>"
        <> "<title>Sabela — Reactive Haskell Notebooks, Playground &amp; Data Science</title>"
        <> "<link>"
        <> gcOrigin chrome
        <> "/</link>"
        <> "<atom:link href=\""
        <> gcOrigin chrome
        <> "/gallery/feed.xml\" rel=\"self\" type=\"application/rss+xml\"/>"
        <> "<description>Interactive reactive Haskell notebooks, browser WebAssembly playground examples, plotting, and data science tutorials.</description>"
        <> "<language>en</language>"
        <> T.concat (map entry items)
        <> "</channel></rss>"
  where
    entry i =
        let url = absUrl chrome i
         in "<item><title>"
                <> htmlEscape (itemTitle' i)
                <> "</title><link>"
                <> url
                <> "</link><description>"
                <> htmlEscape (itemSummary i)
                <> "</description><guid isPermaLink=\"true\">"
                <> url
                <> "</guid>"
                <> T.concat ["<category>" <> htmlEscape t <> "</category>" | t <- itemTags i]
                <> "</item>"
    itemTags (GItemShare _ ts _) = ts
    itemTags (GItemCollection cv) = cvTags cv

renderSitemap :: GalleryChrome -> [GalleryItem] -> Text
renderSitemap chrome items =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        <> "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">"
        <> T.concat [renderUrl u mDate | (u, mDate) <- dedup entries]
        <> "</urlset>"
  where
    origin = gcOrigin chrome
    coreEntries =
        [ (origin <> "/", Nothing)
        , (origin <> "/playground", Nothing)
        , (origin <> "/gallery", Nothing)
        , (origin <> "/llms.txt", Nothing)
        , (origin <> "/llms-full.txt", Nothing)
        ]
    entries = coreEntries ++ concatMap itemEntries items
    itemEntries (GItemShare s _ _)
        | validSlug (shareSlug s) =
            [(origin <> "/s/" <> shareSlug s, isoDate (shareCreatedAt s))]
        | otherwise = []
    itemEntries (GItemCollection cv)
        | validSlug (cvCid cv) =
            (origin <> "/c/" <> cvCid cv, Nothing)
                : [ (origin <> "/s/" <> shareSlug s, isoDate (shareCreatedAt s))
                  | s <- cvMembers cv
                  , validSlug (shareSlug s)
                  ]
        | otherwise = []
    isoDate ts =
        let d = T.take 10 ts
         in if isIsoDay d then Just d else Nothing
    isIsoDay d =
        T.length d == 10
            && T.index d 4 == '-'
            && T.index d 7 == '-'
            && T.all (\c -> isDigit c || c == '-') d
    dedup pairs =
        let urls = nub (map fst pairs)
         in [(u, join (lookup u pairs)) | u <- urls]
    renderUrl u Nothing = "<url><loc>" <> htmlEscape u <> "</loc></url>"
    renderUrl u (Just d) =
        "<url><loc>"
            <> htmlEscape u
            <> "</loc><lastmod>"
            <> htmlEscape d
            <> "</lastmod></url>"

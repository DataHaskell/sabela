{-# LANGUAGE OverloadedStrings #-}

{- | Collection index and interactive chapter-reader pages (@/c/<cid>@ and
@/c/<cid>/<n>@) with @Course@ JSON-LD structured data.
-}
module Hub.Gallery.Collection (
    renderCollectionPage,
    renderCollectionReader,
) where

import Data.Text (Text)
import qualified Data.Text as T

import Hub.Gallery.Chrome (GalleryChrome (..), htmlEscape, pageWithSeo)
import Hub.Gallery.Store (CollectionView (..))
import Hub.Seo (SeoMeta (..), defaultSeoMeta)
import Hub.Seo.Schema (collectionJsonLd)
import Hub.Share (Share (..), validSlug)
import Hub.Theme (shell)

relCollection :: CollectionView -> Text
relCollection cv = if validSlug (cvCid cv) then "/c/" <> cvCid cv else "#"

readerPath :: CollectionView -> Int -> Text
readerPath cv i = relCollection cv <> "/" <> T.pack (show i)

sideRow :: Bool -> Text -> Text -> Text
sideRow on href label =
    "<a class=\"row"
        <> (if on then " active" else "")
        <> "\" href=\""
        <> href
        <> "\">"
        <> label
        <> "</a>"

row :: Text -> Text -> Text -> Text -> Text
row lead href title actions =
    "<article class=\"item\">"
        <> lead
        <> "<div class=\"what\"><a class=\"name\" href=\""
        <> href
        <> "\">"
        <> htmlEscape title
        <> "</a></div><div class=\"acts\">"
        <> actions
        <> "</div></article>"

collectionSidebar :: CollectionView -> Text
collectionSidebar cv =
    sideRow False "/gallery" "All notebooks"
        <> if null (cvTags cv)
            then ""
            else
                "<div class=\"side-head\">Tags</div>"
                    <> T.concat
                        [ sideRow False ("/gallery?tag=" <> t) (htmlEscape t)
                        | t <- cvTags cv
                        ]

renderCollectionPage :: GalleryChrome -> CollectionView -> Text
renderCollectionPage chrome cv =
    pageWithSeo chrome seo (htmlEscape (cvTitle cv)) "" body
  where
    origin = gcOrigin chrome
    colTitle' = cvTitle cv <> " \8212 Interactive Haskell Notebooks | Sabela"
    seo =
        (defaultSeoMeta origin colTitle' (cvDescription cv) (relCollection cv))
            { smJsonLd = Just (collectionJsonLd origin cv)
            }
    body =
        shell (collectionSidebar cv) $
            "<h1>"
                <> htmlEscape (cvTitle cv)
                <> "</h1><p class=\"sub\">"
                <> htmlEscape (cvDescription cv)
                <> "</p>"
                <> listing'
    listing'
        | null (cvMembers cv) =
            "<div class=\"card empty\">This collection has no notebooks yet.</div>"
        | otherwise =
            "<div class=\"card\">"
                <> T.concat (zipWith memberRow [0 ..] (cvMembers cv))
                <> "</div>"
    memberRow i s =
        row
            ("<span class=\"num\">" <> T.pack (show (i + 1)) <> "</span>")
            (readerPath cv i)
            (shareTitle s)
            ("<a class=\"btn outline\" href=\"" <> readerPath cv i <> "\">Read</a>")

renderCollectionReader :: GalleryChrome -> CollectionView -> Int -> Text
renderCollectionReader chrome cv n =
    pageWithSeo chrome seo location (prev <> next) body
  where
    members = cvMembers cv
    total = length members
    current = drop n members
    slug = case current of
        (s : _) -> shareSlug s
        [] -> ""
    chTitle = case current of
        (s : _) -> shareTitle s <> " \8212 " <> cvTitle cv <> " | Sabela"
        [] -> cvTitle cv <> " | Sabela"
    seo =
        defaultSeoMeta
            (gcOrigin chrome)
            chTitle
            (cvDescription cv)
            (readerPath cv n)
    location =
        "<a href=\"" <> relCollection cv <> "\">" <> htmlEscape (cvTitle cv) <> "</a>"
    frame
        | validSlug slug =
            "<iframe class=\"reader\" sandbox=\"allow-scripts allow-popups allow-forms\" src=\"/s/"
                <> slug
                <> "\"></iframe>"
        | otherwise = "<p class=\"empty\">Notebook unavailable.</p>"
    step i label =
        "<a class=\"btn outline\" href=\""
            <> readerPath cv i
            <> "\">"
            <> label
            <> "</a>"
    prev
        | n > 0 = step (n - 1) "Previous"
        | otherwise = ""
    next
        | n < total - 1 = step (n + 1) "Next"
        | otherwise = ""
    chapters =
        T.concat
            [ sideRow
                (i == n)
                (readerPath cv i)
                ( "<span class=\"n\">"
                    <> T.pack (show (i + 1))
                    <> "</span>"
                    <> htmlEscape (shareTitle s)
                )
            | (i, s) <- zip [0 ..] members
            ]
    body =
        "<div class=\"layout\"><nav class=\"sidebar\">"
            <> chapters
            <> "</nav><main class=\"reader-wrap\">"
            <> frame
            <> "</main></div>"

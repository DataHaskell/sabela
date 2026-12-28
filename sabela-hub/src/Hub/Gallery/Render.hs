{-# LANGUAGE OverloadedStrings #-}

module Hub.Gallery.Render (
    GalleryChrome (..),
    htmlEscape,
    itemTitle,
    itemRelPath,
    renderGallery,
    renderCollectionPage,
    renderCollectionReader,
) where

import Data.List (nub, sort)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T

import Hub.Gallery.Chrome (
    GalleryChrome (..),
    htmlEscape,
    pageWithSeo,
 )
import Hub.Gallery.Collection (
    renderCollectionPage,
    renderCollectionReader,
 )
import Hub.Gallery.Landing (
    faqSection,
    heroSection,
    modesSection,
    pillarsSection,
 )
import Hub.Gallery.Store (CollectionView (..), GalleryItem (..))
import Hub.Seo (
    SeoMeta (..),
    defaultSeoMeta,
    tagTopicMeta,
 )
import Hub.Seo.Schema (itemSummary, landingJsonLd)
import Hub.Share (Share (..), validSlug)

itemTitle :: GalleryItem -> Text
itemTitle (GItemShare s _ _) = shareTitle s
itemTitle (GItemCollection cv) = cvTitle cv

itemRelPath :: GalleryItem -> Text
itemRelPath (GItemShare s _ _)
    | validSlug (shareSlug s) = "/s/" <> shareSlug s
    | otherwise = "#"
itemRelPath (GItemCollection cv)
    | validSlug (cvCid cv) = "/c/" <> cvCid cv
    | otherwise = "#"

itemTags :: GalleryItem -> [Text]
itemTags (GItemShare _ ts _) = ts
itemTags (GItemCollection cv) = cvTags cv

renderGallery :: GalleryChrome -> Maybe Text -> [GalleryItem] -> Text
renderGallery chrome activeFilter items =
    pageWithSeo chrome seo "" "" body
  where
    known = sort (nub (concatMap itemTags items))
    valid = activeFilter >>= \t -> if t `elem` known then Just t else Nothing
    shown = maybe items (\t -> filter ((t `elem`) . itemTags) items) valid
    origin = gcOrigin chrome
    ldItems = [(itemTitle i, itemRelPath i, itemSummary i) | i <- shown]
    seo = case valid of
        Nothing ->
            ( defaultSeoMeta
                origin
                "Sabela \8212 Reactive Haskell Notebooks, Playground, Plotting & Data Science"
                "Open-source reactive notebooks and in-browser WebAssembly playground for interactive Haskell, plotting, DataFrames, widgets, and data science. Plain Markdown notebooks."
                "/"
            )
                { smJsonLd = Just (landingJsonLd origin (gcRepoUrl chrome) ldItems)
                }
        Just t ->
            let (tTitle, tDesc) = tagTopicMeta t
             in defaultSeoMeta origin tTitle tDesc ("/gallery?tag=" <> t)
    body =
        heroSection
            <> "<section id=\"gallery\" class=\"flex-grow-1 py-5\"><div class=\"container-lg\">"
            <> "<div class=\"mb-4\">"
            <> "<h2 class=\"h4 fw-bold mb-0\">"
            <> maybe
                "Examples"
                (\t -> "Tag: #" <> htmlEscape t)
                valid
            <> "</h2></div>"
            <> cardGrid (isNothing valid) shown
            <> "</div></section>"
            <> (if isNothing valid then pillarsSection <> modesSection <> faqSection (gcRepoUrl chrome) else "")

cardGrid :: Bool -> [GalleryItem] -> Text
cardGrid _ [] = "<div class=\"alert alert-secondary\">Nothing featured yet.</div>"
cardGrid spotlight (x : xs) =
    "<div class=\"row g-3 mt-1\">"
        <> galleryCard spotlight x
        <> T.concat (map (galleryCard False) xs)
        <> "</div>"

galleryCard :: Bool -> GalleryItem -> Text
galleryCard spot item@(GItemShare s _ author) =
    cardWrap
        spot
        (cardPreview (shareSlug s) False)
        "Notebook"
        (htmlEscape (T.take 10 (shareCreatedAt s)))
        (itemRelPath item)
        (shareTitle s)
        (itemSummary item)
        (maybe "" (\a -> "by " <> htmlEscape a) author)
        ( "<a class=\"btn btn-sm btn-primary\" href=\""
            <> itemRelPath item
            <> "\">Open</a>"
            <> shareActions (shareSlug s)
        )
galleryCard spot item@(GItemCollection cv) =
    cardWrap
        spot
        (cardPreview (cvCid cv) True)
        "Collection"
        (T.pack (show (length (cvMembers cv))) <> " chapters")
        (itemRelPath item)
        (cvTitle cv)
        (cvDescription cv)
        ""
        ( "<a class=\"btn btn-sm btn-primary\" href=\""
            <> itemRelPath item
            <> "\">Start reading</a>"
        )

cardWrap ::
    Bool ->
    Text ->
    Text ->
    Text ->
    Text ->
    Text ->
    Text ->
    Text ->
    Text ->
    Text
cardWrap spot preview kind metaTxt href title desc byline actions =
    "<div class=\""
        <> (if spot then "col-12" else "col-12 col-md-6 col-lg-4")
        <> "\"><article class=\"card h-100 shadow-sm overflow-hidden"
        <> (if spot then " border-primary" else "")
        <> "\">"
        <> "<a class=\"card-preview text-decoration-none\" href=\""
        <> href
        <> "\" aria-hidden=\"true\" tabindex=\"-1\">"
        <> preview
        <> "</a>"
        <> "<div class=\"card-body d-flex flex-column gap-2\">"
        <> "<div class=\"d-flex justify-content-between align-items-center\">"
        <> "<span class=\"badge text-bg-secondary\">"
        <> kind
        <> "</span><span class=\"small text-body-secondary font-monospace\">"
        <> metaTxt
        <> "</span></div>"
        <> "<h3 class=\""
        <> (if spot then "h4" else "h5")
        <> " card-title mb-0\"><a class=\"link-body-emphasis text-decoration-none\" href=\""
        <> href
        <> "\">"
        <> htmlEscape title
        <> "</a></h3>"
        <> ( if T.null desc
                then ""
                else
                    "<p class=\"card-text small text-body-secondary mb-0\">"
                        <> htmlEscape desc
                        <> "</p>"
           )
        <> ( if T.null byline
                then ""
                else
                    "<p class=\"small text-body-secondary font-monospace mb-0\">"
                        <> byline
                        <> "</p>"
           )
        <> "</div><div class=\"card-footer bg-transparent d-flex flex-wrap gap-2\">"
        <> actions
        <> "</div></article></div>"

cardPreview :: Text -> Bool -> Text
cardPreview slug isCol
    | isCol = bookPreview
    | slug `elem` ["ca1f0001", "1a150001", "f0070001"] = scatterPreview
    | slug == "c56a0001" = solidPreview
    | slug == "f12a0001" = wavePreview
    | slug == "c0de0001" = polyglotPreview
    | otherwise = cellPreview

scatterPreview :: Text
scatterPreview =
    "<svg viewBox=\"0 0 260 96\">"
        <> "<line x1=\"24\" y1=\"80\" x2=\"244\" y2=\"80\" stroke=\"currentColor\" stroke-opacity=\"0.2\"/>"
        <> "<line x1=\"24\" y1=\"14\" x2=\"24\" y2=\"80\" stroke=\"currentColor\" stroke-opacity=\"0.2\"/>"
        <> "<ellipse cx=\"168\" cy=\"42\" rx=\"46\" ry=\"24\" fill=\"#5a287f\" fill-opacity=\"0.10\" stroke=\"#5a287f\" stroke-dasharray=\"4 3\" stroke-width=\"1.2\"/>"
        <> "<g fill=\"#1a73e8\" fill-opacity=\"0.75\"><circle cx=\"48\" cy=\"68\" r=\"4\"/><circle cx=\"62\" cy=\"61\" r=\"4\"/><circle cx=\"56\" cy=\"72\" r=\"4\"/><circle cx=\"74\" cy=\"65\" r=\"4\"/><circle cx=\"82\" cy=\"58\" r=\"4\"/></g>"
        <> "<g fill=\"#5a287f\" fill-opacity=\"0.85\"><circle cx=\"142\" cy=\"48\" r=\"4.5\"/><circle cx=\"156\" cy=\"38\" r=\"4.5\"/><circle cx=\"168\" cy=\"44\" r=\"4.5\"/><circle cx=\"178\" cy=\"32\" r=\"4.5\"/><circle cx=\"192\" cy=\"40\" r=\"4.5\"/><circle cx=\"162\" cy=\"52\" r=\"4.5\"/></g>"
        <> "<g fill=\"#0f766e\" fill-opacity=\"0.75\"><circle cx=\"212\" cy=\"24\" r=\"4\"/><circle cx=\"226\" cy=\"29\" r=\"4\"/><circle cx=\"220\" cy=\"18\" r=\"4\"/></g>"
        <> "</svg>"

solidPreview :: Text
solidPreview =
    "<svg viewBox=\"0 0 260 96\">"
        <> "<polygon points=\"130,12 186,34 130,56 74,34\" fill=\"#5a287f\" fill-opacity=\"0.16\" stroke=\"#5a287f\" stroke-width=\"1.6\"/>"
        <> "<polygon points=\"74,34 130,56 130,86 74,64\" fill=\"#1a73e8\" fill-opacity=\"0.18\" stroke=\"#1a73e8\" stroke-width=\"1.6\"/>"
        <> "<polygon points=\"186,34 130,56 130,86 186,64\" fill=\"#1a73e8\" fill-opacity=\"0.30\" stroke=\"#1a73e8\" stroke-width=\"1.6\"/>"
        <> "<ellipse cx=\"130\" cy=\"34\" rx=\"18\" ry=\"8\" fill=\"var(--bs-body-bg,#fff)\" stroke=\"#5a287f\" stroke-width=\"1.4\"/>"
        <> "</svg>"

wavePreview :: Text
wavePreview =
    "<svg viewBox=\"0 0 260 96\">"
        <> "<line x1=\"16\" y1=\"48\" x2=\"244\" y2=\"48\" stroke=\"currentColor\" stroke-opacity=\"0.16\" stroke-dasharray=\"3 3\"/>"
        <> "<path d=\"M16 48 Q44 10 72 48 T128 48 T184 48 T240 48\" fill=\"none\" stroke=\"#1a73e8\" stroke-width=\"2.4\" stroke-linecap=\"round\"/>"
        <> "<path d=\"M16 48 Q44 74 72 48 T128 48 T184 48 T240 48\" fill=\"none\" stroke=\"#5a287f\" stroke-width=\"1.8\" stroke-opacity=\"0.65\" stroke-dasharray=\"4 3\"/>"
        <> "<circle cx=\"128\" cy=\"48\" r=\"4.5\" fill=\"#5a287f\"/>"
        <> "</svg>"

polyglotPreview :: Text
polyglotPreview =
    "<svg viewBox=\"0 0 260 96\">"
        <> "<rect x=\"24\" y=\"52\" width=\"24\" height=\"28\" rx=\"3\" fill=\"#5a287f\" fill-opacity=\"0.75\"/>"
        <> "<rect x=\"62\" y=\"36\" width=\"24\" height=\"44\" rx=\"3\" fill=\"#1a73e8\" fill-opacity=\"0.8\"/>"
        <> "<rect x=\"100\" y=\"24\" width=\"24\" height=\"56\" rx=\"3\" fill=\"#5a287f\" fill-opacity=\"0.75\"/>"
        <> "<rect x=\"138\" y=\"42\" width=\"24\" height=\"38\" rx=\"3\" fill=\"#1a73e8\" fill-opacity=\"0.8\"/>"
        <> "<rect x=\"176\" y=\"18\" width=\"24\" height=\"62\" rx=\"3\" fill=\"#5a287f\" fill-opacity=\"0.75\"/>"
        <> "<rect x=\"214\" y=\"30\" width=\"24\" height=\"50\" rx=\"3\" fill=\"#1a73e8\" fill-opacity=\"0.8\"/>"
        <> "</svg>"

bookPreview :: Text
bookPreview =
    "<svg viewBox=\"0 0 260 96\">"
        <> "<rect x=\"26\" y=\"16\" width=\"96\" height=\"64\" rx=\"5\" fill=\"var(--bs-body-bg,#fff)\" stroke=\"#5a287f\" stroke-width=\"1.5\"/>"
        <> "<rect x=\"138\" y=\"16\" width=\"96\" height=\"64\" rx=\"5\" fill=\"var(--bs-body-bg,#fff)\" stroke=\"#1a73e8\" stroke-width=\"1.5\"/>"
        <> "<path d=\"M40 32h48M40 44h64M40 56h42\" stroke=\"#5a287f\" stroke-width=\"2.2\" stroke-linecap=\"round\" stroke-opacity=\"0.7\"/>"
        <> "<path d=\"M152 32h56M152 44h44M152 56h62\" stroke=\"#1a73e8\" stroke-width=\"2.2\" stroke-linecap=\"round\" stroke-opacity=\"0.7\"/>"
        <> "<path d=\"M122 48h16\" stroke=\"currentColor\" stroke-opacity=\"0.35\" stroke-width=\"1.5\"/>"
        <> "</svg>"

cellPreview :: Text
cellPreview =
    "<svg viewBox=\"0 0 260 96\">"
        <> "<rect x=\"24\" y=\"14\" width=\"212\" height=\"26\" rx=\"4\" fill=\"var(--bs-body-bg,#fff)\" stroke=\"#5a287f\" stroke-width=\"1.4\"/>"
        <> "<rect x=\"24\" y=\"54\" width=\"212\" height=\"28\" rx=\"4\" fill=\"var(--bs-body-bg,#fff)\" stroke=\"#1a73e8\" stroke-width=\"1.4\"/>"
        <> "<path d=\"M38 27h74\" stroke=\"#5a287f\" stroke-width=\"2.2\" stroke-linecap=\"round\"/>"
        <> "<path d=\"M38 68h110\" stroke=\"#1a73e8\" stroke-width=\"2.2\" stroke-linecap=\"round\"/>"
        <> "<path d=\"M130 40v14\" stroke=\"currentColor\" stroke-opacity=\"0.4\" stroke-width=\"1.5\"/>"
        <> "</svg>"

shareActions :: Text -> Text
shareActions slug
    | not (validSlug slug) = ""
    | otherwise =
        "<a class=\"btn btn-sm btn-outline-dark\" href=\"/_hub/source/"
            <> slug
            <> "\">Download .md</a>"
            <> "<form method=\"post\" action=\"/_hub/fork/"
            <> slug
            <> "\" class=\"m-0 d-inline-flex\"><button class=\"btn btn-sm btn-outline-primary\">Fork</button></form>"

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
    page,
 )
import Hub.Gallery.Store (CollectionView (..), GalleryItem (..))
import Hub.Share (Share (..), validSlug)
import Hub.Theme (shell)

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
    page chrome "Sabela \8212 Reactive Haskell Notebooks" "/gallery" "" "" body
  where
    known = sort (nub (concatMap itemTags items))
    valid = activeFilter >>= \t -> if t `elem` known then Just t else Nothing
    shown = maybe items (\t -> filter ((t `elem`) . itemTags) items) valid
    body =
        heroSection
            <> "<section id=\"gallery\" class=\"gallery-section\"><div class=\"wrap\">"
            <> "<div class=\"section-head\"><div><h2>"
            <> maybe "Featured notebooks" (\t -> "Tag: #" <> htmlEscape t) valid
            <> "</h2><p class=\"sub\">Read any notebook in your browser, download its Markdown, or fork it to run yourself.</p></div></div>"
            <> chipRow valid known
            <> cardGrid (isNothing valid) shown
            <> "</div></section>"

heroSection :: Text
heroSection =
    "<section class=\"hero\"><div class=\"wrap\">"
        <> "<span class=\"kicker\">Reactive notebooks for Haskell</span>"
        <> "<h1>Interactive notebooks for Haskell, right in your browser.</h1>"
        <> "<p class=\"lead\">Edit a cell and every dependent cell re-runs automatically. Explore data, build charts and dashboards, and publish interactive notebooks to share.</p>"
        <> "<div class=\"hero-cta\">"
        <> "<a class=\"btn primary lg\" href=\"/_hub/login\">Sign in with Google</a>"
        <> "<a class=\"btn outline lg\" href=\"#gallery\">Browse gallery</a>"
        <> "<a class=\"btn lg\" href=\"https://github.com/DataHaskell/sabela\">View on GitHub</a>"
        <> "</div>"
        <> "<div class=\"pillars\">"
        <> pillar "Reactive cells" "Dependency-tracked execution keeps code, tables, and plots in sync as you edit."
        <> pillar "Built for data" "Typed dataframes, interactive charts, widgets, and inline Python out of the box."
        <> pillar "Share &amp; fork" "Publish single-file dashboards or WASM-runnable notebooks, and fork any example in one click."
        <> "</div>"
        <> "</div></section>"
  where
    pillar title desc =
        "<div class=\"pillar\"><h3>" <> title <> "</h3><p>" <> desc <> "</p></div>"

chipRow :: Maybe Text -> [Text] -> Text
chipRow active tags =
    "<nav class=\"chips\" aria-label=\"Filter by tag\">"
        <> chip (isNothing active) "/gallery" "All"
        <> T.concat
            [ chip (Just t == active) ("/gallery?tag=" <> t) ("#" <> htmlEscape t)
            | t <- tags
            ]
        <> "</nav>"
  where
    chip on href label =
        "<a class=\"chip"
            <> (if on then " active" else "")
            <> "\" href=\""
            <> href
            <> "\">"
            <> label
            <> "</a>"

cardGrid :: Bool -> [GalleryItem] -> Text
cardGrid _ [] = "<div class=\"card empty\">Nothing featured yet.</div>"
cardGrid spotlight (x : xs) =
    "<div class=\"grid\">"
        <> galleryCard spotlight x
        <> T.concat (map (galleryCard False) xs)
        <> "</div>"

galleryCard :: Bool -> GalleryItem -> Text
galleryCard spot item@(GItemShare s tags author) =
    cardWrap
        spot
        "Notebook"
        (htmlEscape (T.take 10 (shareCreatedAt s)))
        (itemRelPath item)
        (shareTitle s)
        ""
        (maybe "" (\a -> "by " <> htmlEscape a) author)
        tags
        ( "<a class=\"btn primary\" href=\""
            <> itemRelPath item
            <> "\">Open</a>"
            <> shareActions (shareSlug s)
        )
galleryCard spot item@(GItemCollection cv) =
    cardWrap
        spot
        "Collection"
        (T.pack (show (length (cvMembers cv))) <> " chapters")
        (itemRelPath item)
        (cvTitle cv)
        (cvDescription cv)
        ""
        (cvTags cv)
        ("<a class=\"btn primary\" href=\"" <> itemRelPath item <> "\">Start reading</a>")

cardWrap ::
    Bool ->
    Text ->
    Text ->
    Text ->
    Text ->
    Text ->
    Text ->
    [Text] ->
    Text ->
    Text
cardWrap spot kind metaTxt href title desc byline tags actions =
    "<article class=\"gcard"
        <> (if spot then " spotlight" else "")
        <> "\"><div class=\"gcard-top\"><span class=\"badge\">"
        <> kind
        <> "</span><span class=\"gcard-meta\">"
        <> metaTxt
        <> "</span></div>"
        <> "<h3><a href=\""
        <> href
        <> "\">"
        <> htmlEscape title
        <> "</a></h3>"
        <> (if T.null desc then "" else "<p class=\"gcard-desc\">" <> htmlEscape desc <> "</p>")
        <> (if T.null byline then "" else "<p class=\"gcard-by\">" <> byline <> "</p>")
        <> ( if null tags
                then ""
                else "<p class=\"gcard-tags\">" <> T.concat (map tagLink tags) <> "</p>"
           )
        <> "<div class=\"gcard-foot\">"
        <> actions
        <> "</div></article>"

sideRow :: Bool -> Text -> Text -> Text
sideRow on href label =
    "<a class=\"row"
        <> (if on then " active" else "")
        <> "\" href=\""
        <> href
        <> "\">"
        <> label
        <> "</a>"

row :: Text -> Text -> Text -> Text -> [Text] -> Text -> Text
row lead href title desc info actions =
    "<article class=\"item\">"
        <> lead
        <> "<div class=\"what\"><a class=\"name\" href=\""
        <> href
        <> "\">"
        <> htmlEscape title
        <> "</a>"
        <> (if T.null desc then "" else "<p class=\"sub\">" <> htmlEscape desc <> "</p>")
        <> (if null info then "" else "<p class=\"info\">" <> spans info <> "</p>")
        <> "</div><div class=\"acts\">"
        <> actions
        <> "</div></article>"
  where
    spans xs = T.concat ["<span>" <> x <> "</span>" | x <- xs]

tagLink :: Text -> Text
tagLink t
    | T.null t = ""
    | otherwise =
        "<a href=\"/gallery?tag=" <> htmlEscape t <> "\">#" <> htmlEscape t <> "</a>"

shareActions :: Text -> Text
shareActions slug
    | not (validSlug slug) = ""
    | otherwise =
        "<a class=\"btn\" href=\"/_hub/source/"
            <> slug
            <> "\">Download .md</a>"
            <> "<form method=\"post\" action=\"/_hub/fork/"
            <> slug
            <> "\"><button class=\"btn outline\">Fork</button></form>"

relCollection :: CollectionView -> Text
relCollection cv = if validSlug (cvCid cv) then "/c/" <> cvCid cv else "#"

renderCollectionPage :: GalleryChrome -> CollectionView -> Text
renderCollectionPage chrome cv =
    page chrome (cvTitle cv) (relCollection cv) (htmlEscape (cvTitle cv)) "" body
  where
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
            ""
            []
            ("<a class=\"btn outline\" href=\"" <> readerPath cv i <> "\">Read</a>")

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

renderCollectionReader :: GalleryChrome -> CollectionView -> Int -> Text
renderCollectionReader chrome cv n =
    page chrome (cvTitle cv) (relCollection cv) location (prev <> next) body
  where
    members = cvMembers cv
    total = length members
    slug = case drop n members of
        (s : _) -> shareSlug s
        [] -> ""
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

readerPath :: CollectionView -> Int -> Text
readerPath cv i = relCollection cv <> "/" <> T.pack (show i)

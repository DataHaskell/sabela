{-# LANGUAGE OverloadedStrings #-}

module Hub.Gallery.Public (
    chromeFrom,
    galleryHeaders,
    serveGallery,
    serveCollection,
    serveCollectionReader,
    serveFeed,
    serveSitemap,
    serveRobotsTxt,
    serveLlmsTxt,
    serveLlmsFullTxt,
    serveSource,
) where

import qualified Data.ByteString.Lazy as BL
import Data.Char (isAsciiLower, isDigit)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types
import Network.Wai
import Text.Read (readMaybe)

import Hub.Gallery (
    GalleryStore,
    cvMembers,
    listGallery,
    resolveCollection,
    validTag,
 )
import Hub.Gallery.Chrome (GalleryChrome (..))
import Hub.Gallery.Feed (renderFeed, renderSitemap)
import Hub.Gallery.Render (
    renderCollectionPage,
    renderCollectionReader,
    renderGallery,
 )
import Hub.Pages (shareNotFoundHtml)
import Hub.Seo (renderRobotsTxt)
import Hub.Seo.Llms (renderLlmsFullTxt, renderLlmsTxt)
import Hub.Share (
    Share (..),
    ShareStore,
    listAllShares,
    lookupShareSource,
    validSlug,
 )
import Hub.Types (HubConfig (..))

chromeFrom :: HubConfig -> GalleryChrome
chromeFrom cfg =
    GalleryChrome
        { gcOrigin = originOf (hcGoogleRedirectUri cfg)
        , gcContact = hcAdminContact cfg
        , gcRepoUrl = "https://github.com/DataHaskell/sabela"
        }
  where
    originOf uri = T.intercalate "/" (take 3 (T.splitOn "/" uri))

galleryHeaders :: [Header]
galleryHeaders =
    [ ("Content-Type", "text/html; charset=utf-8")
    , ("X-Content-Type-Options", "nosniff")
    , ("X-Frame-Options", "SAMEORIGIN")
    , ("Content-Security-Policy", "frame-ancestors 'self'")
    ]

html :: Status -> [Header] -> Text -> Response
html st hdrs t = responseLBS st hdrs (BL.fromStrict (TE.encodeUtf8 t))

htmlOk :: Text -> Response
htmlOk = html status200 galleryHeaders

notFound :: Response
notFound = html status404 galleryHeaders shareNotFoundHtml

serveGallery ::
    HubConfig ->
    GalleryStore ->
    ShareStore ->
    Request ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
serveGallery cfg gallery shares req respond = do
    items <- listGallery gallery shares
    let raw = case lookup "tag" (queryString req) of
            Just (Just bs) -> Just (TE.decodeUtf8 bs)
            _ -> Nothing
        active = raw >>= \t -> if validTag t then Just t else Nothing
    respond $ htmlOk (renderGallery (chromeFrom cfg) active items)

serveCollection ::
    HubConfig ->
    GalleryStore ->
    ShareStore ->
    Text ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
serveCollection cfg gallery shares cid respond = do
    mcv <- resolveCollection gallery shares cid
    respond $ case mcv of
        Just cv -> htmlOk (renderCollectionPage (chromeFrom cfg) cv)
        Nothing -> notFound

serveCollectionReader ::
    HubConfig ->
    GalleryStore ->
    ShareStore ->
    Text ->
    Text ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
serveCollectionReader cfg gallery shares cid nTxt respond = do
    mcv <- resolveCollection gallery shares cid
    respond $ case (mcv, readMaybe (T.unpack nTxt) :: Maybe Int) of
        (Just cv, Just n)
            | n >= 0 && n < length (cvMembers cv) ->
                htmlOk (renderCollectionReader (chromeFrom cfg) cv n)
        _ -> notFound

serveFeed ::
    HubConfig ->
    GalleryStore ->
    ShareStore ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
serveFeed cfg gallery shares respond = do
    items <- listGallery gallery shares
    respond $
        html
            status200
            [("Content-Type", "application/rss+xml; charset=utf-8")]
            (renderFeed (chromeFrom cfg) items)

serveSitemap ::
    HubConfig ->
    GalleryStore ->
    ShareStore ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
serveSitemap cfg gallery shares respond = do
    items <- listGallery gallery shares
    respond $
        html
            status200
            [("Content-Type", "application/xml; charset=utf-8")]
            (renderSitemap (chromeFrom cfg) items)

serveRobotsTxt ::
    HubConfig ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
serveRobotsTxt cfg respond =
    let chrome = chromeFrom cfg
     in respond $
            html
                status200
                [ ("Content-Type", "text/plain; charset=utf-8")
                , ("X-Content-Type-Options", "nosniff")
                ]
                (renderRobotsTxt (gcOrigin chrome))

serveLlmsTxt ::
    HubConfig ->
    GalleryStore ->
    ShareStore ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
serveLlmsTxt cfg gallery shares respond = do
    items <- listGallery gallery shares
    let chrome = chromeFrom cfg
    respond $
        html
            status200
            [ ("Content-Type", "text/markdown; charset=utf-8")
            , ("X-Content-Type-Options", "nosniff")
            ]
            (renderLlmsTxt (gcOrigin chrome) (gcRepoUrl chrome) items)

serveLlmsFullTxt ::
    HubConfig ->
    GalleryStore ->
    ShareStore ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
serveLlmsFullTxt cfg gallery shares respond = do
    items <- listGallery gallery shares
    let chrome = chromeFrom cfg
    respond $
        html
            status200
            [ ("Content-Type", "text/markdown; charset=utf-8")
            , ("X-Content-Type-Options", "nosniff")
            ]
            (renderLlmsFullTxt (gcOrigin chrome) (gcRepoUrl chrome) items)

serveSource ::
    ShareStore ->
    Text ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
serveSource shares slug respond =
    if not (validSlug slug)
        then respond notFound
        else do
            msrc <- lookupShareSource shares slug
            title <-
                maybe "" shareTitle . find ((== slug) . shareSlug) <$> listAllShares shares
            let disp = "attachment; filename=\"" <> downloadName title <> "\""
            respond $ case msrc of
                Just src ->
                    responseLBS
                        status200
                        [ ("Content-Type", "text/markdown; charset=utf-8")
                        , ("Content-Disposition", TE.encodeUtf8 disp)
                        , ("X-Content-Type-Options", "nosniff")
                        ]
                        (BL.fromStrict src)
                Nothing -> notFound

downloadName :: Text -> Text
downloadName title =
    let mapped =
            T.map (\c -> if isAsciiLower c || isDigit c then c else '-') (T.toLower title)
        collapsed = T.intercalate "-" (filter (not . T.null) (T.splitOn "-" mapped))
        capped = T.dropWhileEnd (== '-') (T.take 60 collapsed)
     in (if T.null capped then "sabela-notebook" else capped) <> ".md"

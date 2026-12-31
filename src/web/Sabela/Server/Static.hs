{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Sabela.Server.Static (
    indexHtml,
    dashboardHtml,
    slideshowHtml,
    staticApp,
    dashboardApp,
    slideshowApp,
    sandboxFrameApp,
    sandboxFrameHtml,
    assetApp,
    uploadApp,
    safeUploadName,
    assetContentType,
) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Network.HTTP.Types (
    hContentType,
    status200,
    status304,
    status400,
    status404,
 )
import Network.Wai (
    Application,
    Request,
    getRequestBodyChunk,
    queryString,
    requestHeaders,
    responseFile,
    responseLBS,
 )
import System.Directory (
    canonicalizePath,
    createDirectoryIfMissing,
    doesFileExist,
 )
import System.FilePath (makeRelative, takeExtension, takeFileName, (</>))

import Sabela.Api (errorJson)
import Sabela.Server.Files (isSafeWriteTarget, isWithinPath)
import Sabela.State (App (..))
import Sabela.State.Environment (Environment (..))

indexHtml :: BS.ByteString
indexHtml = $(makeRelativeToProject "static/index.html" >>= embedFile)
{-# NOINLINE indexHtml #-}

dashboardHtml :: BS.ByteString
dashboardHtml = $(makeRelativeToProject "static/dashboard.html" >>= embedFile)
{-# NOINLINE dashboardHtml #-}

slideshowHtml :: BS.ByteString
slideshowHtml = $(makeRelativeToProject "static/slideshow.html" >>= embedFile)
{-# NOINLINE slideshowHtml #-}

htmlEtag :: BS.ByteString -> BS.ByteString
htmlEtag bs = "\"" <> B8.pack (take 16 (show (hash bs :: Digest SHA256))) <> "\""

indexEtag, dashboardEtag, slideshowEtag :: BS.ByteString
indexEtag = htmlEtag indexHtml
{-# NOINLINE indexEtag #-}
dashboardEtag = htmlEtag dashboardHtml
{-# NOINLINE dashboardEtag #-}
slideshowEtag = htmlEtag slideshowHtml
{-# NOINLINE slideshowEtag #-}

serveEmbeddedHtml :: BS.ByteString -> BS.ByteString -> Application
serveEmbeddedHtml body etag req resp
    | lookup "If-None-Match" (requestHeaders req) == Just etag =
        resp $
            responseLBS
                status304
                [("ETag", etag), ("Cache-Control", "public, max-age=0, must-revalidate")]
                ""
    | otherwise =
        resp $
            responseLBS
                status200
                [ (hContentType, "text/html; charset=utf-8")
                , ("ETag", etag)
                , ("Cache-Control", "public, max-age=0, must-revalidate")
                ]
                (LBS.fromStrict body)

staticApp :: Application
staticApp = serveEmbeddedHtml indexHtml indexEtag

dashboardApp :: Application
dashboardApp = serveEmbeddedHtml dashboardHtml dashboardEtag

slideshowApp :: Application
slideshowApp = serveEmbeddedHtml slideshowHtml slideshowEtag

{- | Minimal host page for output iframes. It waits for the editor's
@sabelaFrameDoc@ message and @document.write@s it, so the output keeps this
page's own CSP rather than the shell's hash-locked one.
-}
sandboxFrameHtml :: BS.ByteString
sandboxFrameHtml =
    "<!doctype html><meta charset=\"utf-8\"><script>(function(){"
        <> "if(window.parent===window)return;"
        <> "window.addEventListener(\"message\",function(e){"
        <> "var d=e.data;if(e.source!==parent||!d||d.type!==\"sabelaFrameDoc\"||typeof d.html!==\"string\")return;"
        <> "document.open();document.write(\"<!doctype html>\"+d.html);document.close();"
        <> "parent.postMessage({type:\"sabelaFrameRendered\"},\"*\")});"
        <> "parent.postMessage({type:\"sabelaFrameReady\"},\"*\")})();</script>"

sandboxFrameApp :: Application
sandboxFrameApp _req resp =
    resp $
        responseLBS
            status200
            [ (hContentType, "text/html; charset=utf-8")
            , ("Cache-Control", "public, max-age=86400, immutable")
            ]
            (LBS.fromStrict sandboxFrameHtml)

assetApp :: App -> Application
assetApp app req resp = do
    let workDir = envWorkDir (appEnv app)
        mPath = do
            (_, v) <- lookupQuery "path" (queryString req)
            TE.decodeUtf8With lenientDecode <$> v
    case mPath of
        Nothing -> notFound
        Just relText -> do
            rootCanon <- canonicalizePath workDir
            fileCanon <- canonicalizePath (workDir </> T.unpack relText)
            exists <- doesFileExist fileCanon
            if not (isWithinPath rootCanon fileCanon) || not exists
                then notFound
                else
                    resp $
                        responseFile
                            status200
                            [ (hContentType, assetContentType fileCanon)
                            , ("Cache-Control", "no-cache")
                            ]
                            fileCanon
                            Nothing
  where
    lookupQuery k q = case [p | p@(key, _) <- q, key == k] of
        (x : _) -> Just x
        [] -> Nothing
    notFound =
        resp $
            responseLBS
                status404
                [(hContentType, "text/plain; charset=utf-8")]
                "asset not found"

assetContentType :: FilePath -> BS.ByteString
assetContentType p = case map toLower (takeExtension p) of
    ".png" -> "image/png"
    ".jpg" -> "image/jpeg"
    ".jpeg" -> "image/jpeg"
    ".gif" -> "image/gif"
    ".webp" -> "image/webp"
    ".avif" -> "image/avif"
    ".svg" -> "image/svg+xml"
    ".bmp" -> "image/bmp"
    ".ico" -> "image/x-icon"
    ".pdf" -> "application/pdf"
    ".mp4" -> "video/mp4"
    ".webm" -> "video/webm"
    ".mov" -> "video/quicktime"
    ".mp3" -> "audio/mpeg"
    ".wav" -> "audio/wav"
    ".ogg" -> "audio/ogg"
    ".m4a" -> "audio/mp4"
    ".flac" -> "audio/flac"
    _ -> "application/octet-stream"

safeUploadName :: Text -> Maybe Text
safeUploadName raw =
    let n = takeFileName (T.unpack (T.strip raw))
     in if n `elem` ["", ".", ".."] then Nothing else Just (T.pack n)

maxUploadBytes :: Int
maxUploadBytes = 10 * 1024 * 1024

uploadApp :: App -> Application
uploadApp app req resp = do
    let workDir = envWorkDir (appEnv app)
        q = queryString req
        mDir = TE.decodeUtf8With lenientDecode <$> (lookupQ "dir" q >>= snd)
        mName = TE.decodeUtf8With lenientDecode <$> (lookupQ "name" q >>= snd)
    case mName >>= safeUploadName of
        Nothing -> bad "missing or invalid file name"
        Just name -> do
            let destDir = workDir </> maybe "" T.unpack mDir
            rootCanon <- canonicalizePath workDir
            destCanon <- canonicalizePath destDir
            if not (isWithinPath rootCanon destCanon)
                then bad "directory is outside the workspace"
                else do
                    createDirectoryIfMissing True destCanon
                    let dest = destCanon </> T.unpack name
                    safe <- isSafeWriteTarget rootCanon dest
                    if not safe
                        then bad "destination escapes workspace or is a symlink"
                        else do
                            mBody <- readBodyCapped req maxUploadBytes
                            case mBody of
                                Nothing ->
                                    resp $
                                        responseLBS
                                            (toEnum 413)
                                            [(hContentType, "application/json")]
                                            (encode (errorJson "upload exceeds size limit"))
                                Just body -> do
                                    LBS.writeFile dest body
                                    putStrLn $ "[sabela] Uploaded: " ++ dest
                                    resp $
                                        responseLBS
                                            status200
                                            [(hContentType, "application/json")]
                                            ( encode
                                                ( object
                                                    [ "path" .= T.pack (makeRelative rootCanon dest)
                                                    , "name" .= name
                                                    ]
                                                )
                                            )
  where
    lookupQ k qq = case [p | p@(key, _) <- qq, key == k] of
        (x : _) -> Just x
        [] -> Nothing
    bad msg = do
        putStrLn ("[sabela] Upload rejected: " ++ T.unpack msg)
        resp $
            responseLBS
                status400
                [(hContentType, "application/json")]
                (encode (errorJson msg))

readBodyCapped :: Request -> Int -> IO (Maybe LBS.ByteString)
readBodyCapped req cap = go [] 0
  where
    go acc n = do
        chunk <- getRequestBodyChunk req
        if BS.null chunk
            then pure (Just (LBS.fromChunks (reverse acc)))
            else
                let n' = n + BS.length chunk
                 in if n' > cap then pure Nothing else go (chunk : acc) n'

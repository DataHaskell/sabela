{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Sabela.Server.Import (
    importUrlApp,
    isSafeRemoteUrl,
) where

import Control.Exception (SomeException, try)
import Control.Monad (join)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Types as HT
import Network.Wai (Application, queryString, responseLBS)
import System.Directory (canonicalizePath, createDirectoryIfMissing)
import System.FilePath (makeRelative, (</>))

import Sabela.Api (errorJson)
import Sabela.Server.Files (isSafeWriteTarget, isWithinPath)
import Sabela.Server.Import.Host (isSafeHost, isSafeRemoteUrl, resolvedHostSafe)
import Sabela.Server.Static (safeUploadName)
import Sabela.State (App (..))
import Sabela.State.Environment (Environment (..))
import Sabela.Url (rewriteDataUrl)

maxImportBytes :: Int
maxImportBytes = 25 * 1024 * 1024

importUrlApp :: App -> Application
importUrlApp app req resp = do
    let q = queryString req
        param k = TE.decodeUtf8With lenientDecode <$> join (lookup k q)
    case (param "url", param "name" >>= safeUploadName) of
        (Nothing, _) -> bad HT.status400 "missing url"
        (_, Nothing) -> bad HT.status400 "missing or invalid file name"
        (Just rawUrl, Just name) -> do
            let url = rewriteDataUrl rawUrl
            case appHttpMgr app of
                Nothing -> bad HT.status400 "URL import unavailable (no HTTP manager)"
                Just mgr
                    | not (isSafeRemoteUrl url) ->
                        bad HT.status400 "only http(s) URLs to public hosts can be imported"
                    | otherwise -> do
                        eBytes <- fetchUrl mgr (T.unpack url)
                        case eBytes of
                            Left msg -> bad HT.status502 msg
                            Right bytes
                                | isDataName name && looksLikeHtml bytes ->
                                    bad HT.status400 htmlInsteadOfData
                                | otherwise ->
                                    writeImport app (param "dir") name bytes
                                        >>= either (bad HT.status400) (ok name)
  where
    bad st msg =
        resp
            (responseLBS st [(HT.hContentType, "application/json")] (encode (errorJson msg)))
    ok name rel =
        resp $
            responseLBS
                HT.status200
                [(HT.hContentType, "application/json")]
                (encode (object ["path" .= rel, "name" .= name]))

-- | Reject HTML sign-in pages saved under data file extensions.
htmlInsteadOfData :: Text
htmlInsteadOfData =
    "the link returned a web page, not a data file; make sure it is shared publicly (anyone with the link can view)"

isDataName :: Text -> Bool
isDataName n =
    any
        (`T.isSuffixOf` T.toLower n)
        [".csv", ".tsv", ".parquet", ".arrow", ".feather", ".json"]

looksLikeHtml :: BS.ByteString -> Bool
looksLikeHtml bs =
    let start = T.toLower (T.stripStart (TE.decodeUtf8With lenientDecode (BS.take 256 bs)))
     in any (`T.isPrefixOf` start) ["<!doctype html", "<html", "<?xml"]

data FetchStep = StepErr Text | StepRedirect String | StepOk BS.ByteString

fetchUrl :: HTTP.Manager -> String -> IO (Either Text BS.ByteString)
fetchUrl mgr = go (5 :: Int)
  where
    go hops url
        | not (isSafeRemoteUrl (T.pack url)) =
            pure (Left "redirect target is not a public http(s) URL")
        | otherwise = do
            eReq <- try (HTTP.parseRequest url) :: IO (Either SomeException HTTP.Request)
            case eReq of
                Left _ -> pure (Left "could not parse the URL")
                Right req0
                    | not (isSafeHost (TE.decodeUtf8With lenientDecode (HTTP.host req0))) ->
                        pure (Left "only public hosts can be imported")
                    | otherwise -> do
                        dnsOk <- resolvedHostSafe (HTTP.host req0) (HTTP.port req0)
                        if not dnsOk
                            then pure (Left "host resolves to a private or unreachable address")
                            else do
                                let req =
                                        req0
                                            { HTTP.requestHeaders = [("User-Agent", "sabela-import")]
                                            , HTTP.responseTimeout = HTTP.responseTimeoutMicro (45 * 1000000)
                                            , HTTP.redirectCount = 0
                                            }
                                eRes <-
                                    try (HTTP.withResponse req mgr (readStep req0 hops)) ::
                                        IO (Either SomeException FetchStep)
                                case eRes of
                                    Left e -> pure (Left ("fetch failed: " <> T.takeWhile (/= '\n') (T.pack (show e))))
                                    Right (StepErr msg) -> pure (Left msg)
                                    Right (StepOk bs) -> pure (Right bs)
                                    Right (StepRedirect next) -> go (hops - 1) next

    readStep req0 hops resp
        | sc `elem` [301, 302, 303, 307, 308] =
            pure
                (resolveRedirect req0 hops (lookup HT.hLocation (HTTP.responseHeaders resp)))
        | sc < 200 || sc >= 300 =
            pure (StepErr ("remote returned HTTP " <> T.pack (show sc)))
        | otherwise = do
            mBytes <- drainCapped (HTTP.responseBody resp) maxImportBytes
            pure (maybe (StepErr "file exceeds the 25 MB import limit") StepOk mBytes)
      where
        sc = HT.statusCode (HTTP.responseStatus resp)

resolveRedirect :: HTTP.Request -> Int -> Maybe BS.ByteString -> FetchStep
resolveRedirect _ hops _ | hops <= 0 = StepErr "too many redirects"
resolveRedirect _ _ Nothing = StepErr "redirect missing Location header"
resolveRedirect req0 _ (Just rawLoc)
    | "http://" `T.isPrefixOf` low || "https://" `T.isPrefixOf` low =
        StepRedirect (T.unpack loc)
    | "/" `T.isPrefixOf` loc && not ("//" `T.isPrefixOf` loc) =
        let sch = if HTTP.secure req0 then "https://" else "http://"
            rawH = TE.decodeUtf8With lenientDecode (HTTP.host req0)
            h = if T.any (== ':') rawH then "[" <> rawH <> "]" else rawH
         in StepRedirect
                (T.unpack (sch <> h <> ":" <> T.pack (show (HTTP.port req0)) <> loc))
    | otherwise = StepErr "unsupported redirect location"
  where
    loc = TE.decodeUtf8With lenientDecode rawLoc
    low = T.toLower loc

drainCapped :: IO BS.ByteString -> Int -> IO (Maybe BS.ByteString)
drainCapped readChunk capBytes = go [] 0
  where
    go acc n = do
        chunk <- readChunk
        if BS.null chunk
            then pure (Just (BS.concat (reverse acc)))
            else
                let n' = n + BS.length chunk
                 in if n' > capBytes then pure Nothing else go (chunk : acc) n'

writeImport ::
    App -> Maybe Text -> Text -> BS.ByteString -> IO (Either Text Text)
writeImport app mDir name bytes = do
    let workDir = envWorkDir (appEnv app)
        destDir = workDir </> maybe "" T.unpack mDir
    rootCanon <- canonicalizePath workDir
    destCanon <- canonicalizePath destDir
    if not (isWithinPath rootCanon destCanon)
        then pure (Left "destination directory is outside the workspace")
        else do
            createDirectoryIfMissing True destCanon
            let dest = destCanon </> T.unpack name
            safe <- isSafeWriteTarget rootCanon dest
            if not safe
                then pure (Left "destination escapes workspace or is a symlink")
                else do
                    BS.writeFile dest bytes
                    putStrLn $ "[sabela] Imported: " ++ dest
                    pure (Right (T.pack (makeRelative rootCanon dest)))

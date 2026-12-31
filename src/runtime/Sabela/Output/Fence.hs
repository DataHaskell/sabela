{-# LANGUAGE OverloadedStrings #-}

{- | The comments an emitted widget wraps its runtime in, plus content-addressed
materialization of embedded JS blobs so GHCi reads UTF-8 files lazily instead
of lexing 145 KB of escaped string literals on every session start.
-}
module Sabela.Output.Fence (
    wrapRuntime,
    runtimeOpen,
    runtimeClose,
    runtimeJsExpr,
) where

import Control.Exception (SomeException, try)
import Crypto.Hash (Digest, SHA256, hash)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (
    XdgDirectory (XdgCache),
    createDirectoryIfMissing,
    doesFileExist,
    getTemporaryDirectory,
    getXdgDirectory,
    renameFile,
 )
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import System.Process (getCurrentPid)

runtimeOpen :: Text -> Text
runtimeOpen name = "/*sabela:runtime:" <> name <> "*/"

runtimeClose :: Text
runtimeClose = "/*:sabela*/"

-- | A runtime fenced by the comments that name it.
wrapRuntime :: Text -> Text -> Text
wrapRuntime name js = runtimeOpen name <> js <> runtimeClose

{- | Write a fenced JS runtime once to a content-addressed file and return the
purely-aliased Haskell expression that reads it lazily in GHCi as UTF-8.
-}
runtimeJsExpr :: Text -> Text -> Text
runtimeJsExpr name js =
    let fenced = wrapRuntime name js
        path = unsafePerformIO (materializeRuntimeFile name fenced)
     in "SabelaUnsafe.unsafePerformIO (SabelaBase.openFile "
            <> T.pack (show path)
            <> " SabelaBase.ReadMode SabelaBase.>>= \\h -> "
            <> "SabelaBase.hSetEncoding h SabelaBase.utf8 SabelaBase.>> "
            <> "SabelaBase.hGetContents h)"

materializeRuntimeFile :: Text -> Text -> IO FilePath
materializeRuntimeFile name fenced = do
    let bytes = TE.encodeUtf8 fenced
        digest = take 16 (show (hash bytes :: Digest SHA256))
        fileName = T.unpack name <> "-" <> digest <> ".js"
    eDir <-
        try (getXdgDirectory XdgCache ("sabela" </> "runtime-js")) ::
            IO (Either SomeException FilePath)
    baseDir <- case eDir of
        Right d -> pure d
        Left _ -> (</> "sabela-runtime-js") <$> getTemporaryDirectory
    createDirectoryIfMissing True baseDir
    let dest = baseDir </> fileName
    exists <- doesFileExist dest
    if exists
        then pure dest
        else do
            pid <- getCurrentPid
            let tmp = dest <> ".tmp-" <> show pid
            BS.writeFile tmp bytes
            r <- try (renameFile tmp dest) :: IO (Either SomeException ())
            case r of
                Right () -> pure dest
                Left _ -> BS.writeFile dest bytes >> pure dest

{-# LANGUAGE OverloadedStrings #-}

module Sabela.Server.Files (
    listFilesH,
    readFileH,
    readFilePreviewH,
    createFileH,
    writeFileH,
    deleteFileH,
    renameFileH,
    isWithinPath,
    isPrefixOfPath,
    isSafeWriteTarget,
    isSymlink,
) where

import Control.Exception (IOException, try)
import Control.Monad (forM)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf, sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import qualified Data.Text.IO as TIO
import Servant (Handler, NoContent (..))
import System.Directory (
    canonicalizePath,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesPathExist,
    getFileSize,
    listDirectory,
    pathIsSymbolicLink,
    removeDirectoryRecursive,
    removeFile,
    renamePath,
 )
import System.FilePath (
    makeRelative,
    normalise,
    splitDirectories,
    takeDirectory,
    (</>),
 )
import System.IO (
    IOMode (ReadMode),
    SeekMode (AbsoluteSeek),
    hSeek,
    withFile,
 )

import Sabela.Api
import Sabela.Platform (isWithinPath)
import Sabela.State (App (..))
import Sabela.State.Environment (Environment (..))

listFilesH :: App -> Maybe Text -> Handler [FileEntry]
listFilesH app mPath = liftIO $ do
    let workDir = envWorkDir (appEnv app)
        requested = workDir </> maybe "." T.unpack mPath
    rootCanon <- canonicalizePath workDir
    pathCanon <- canonicalizePath requested
    exists <- doesDirectoryExist pathCanon
    if not (isWithinPath rootCanon pathCanon) || not exists
        then pure []
        else do
            entries <- listDirectory pathCanon
            fes <- forM (sort entries) (toFileEntry rootCanon pathCanon)
            pure (sortDirsFirst fes)

toFileEntry :: FilePath -> FilePath -> String -> IO FileEntry
toFileEntry rootCanon dirCanon name = do
    let full = dirCanon </> name
    isDir <- doesDirectoryExist full
    pure
        FileEntry
            { feName = T.pack name
            , fePath = T.pack (makeRelative rootCanon full)
            , feIsDir = isDir
            }

sortDirsFirst :: [FileEntry] -> [FileEntry]
sortDirsFirst fes =
    let (dirs, files) =
            foldr
                (\e (ds, fs) -> if feIsDir e then (e : ds, fs) else (ds, e : fs))
                ([], [])
                fes
     in dirs ++ files

maxReadFileBytes :: Integer
maxReadFileBytes = 10 * 1024 * 1024

readFileH :: App -> Maybe Text -> Handler Text
readFileH app mPath = liftIO $ do
    let workDir = envWorkDir (appEnv app)
        relPath = maybe "" T.unpack mPath
        absPath = workDir </> relPath
    rootCanon <- canonicalizePath workDir
    canon <- canonicalizePath absPath
    if not (isWithinPath rootCanon canon)
        then pure "(access denied)"
        else do
            sz <- getFileSize canon
            if sz > maxReadFileBytes
                then pure "(file exceeds 10 MB read limit)"
                else TIO.readFile canon

defaultPreviewLimit :: Int
defaultPreviewLimit = 256 * 1024

maxPreviewLimit :: Int
maxPreviewLimit = 4 * 1024 * 1024

readFilePreviewH ::
    App -> Maybe Text -> Maybe Int -> Maybe Int -> Handler FilePreview
readFilePreviewH app mPath mOffset mLimit = liftIO $ do
    let workDir = envWorkDir (appEnv app)
        relPath = maybe "" T.unpack mPath
        absPath = workDir </> relPath
        offset = max 0 (fromMaybe 0 mOffset)
        limit = min maxPreviewLimit (max 1 (fromMaybe defaultPreviewLimit mLimit))
    rootCanon <- canonicalizePath workDir
    canon <- canonicalizePath absPath
    if not (isWithinPath rootCanon canon)
        then pure (FilePreview "(access denied)" 0 0 0 True)
        else do
            total <- fromIntegral <$> getFileSize canon
            chunk <- withFile canon ReadMode $ \h -> do
                hSeek h AbsoluteSeek (fromIntegral offset)
                BS.hGet h limit
            let returned = BS.length chunk
                content = TE.decodeUtf8With lenientDecode chunk
                eof = offset + returned >= total
            pure (FilePreview content offset returned total eof)

createFileH :: App -> CreateFileRequest -> Handler FileEntry
createFileH app req = liftIO $ do
    let (relPath, isDir) = case req of
            CreateDir p -> (p, True)
            CreateFile p _ -> (p, False)
        workDir = envWorkDir (appEnv app)
        absPath = workDir </> T.unpack relPath
    rootCanon <- canonicalizePath workDir
    safe <- isSafeWriteTarget rootCanon absPath
    if not safe
        then pure (FileEntry relPath relPath False)
        else do
            createFileOrDir absPath req
            pure (mkFileEntry relPath isDir)

createFileOrDir :: FilePath -> CreateFileRequest -> IO ()
createFileOrDir absPath (CreateDir _) = do
    createDirectoryIfMissing True absPath
    putStrLn $ "[sabela] Created: " ++ absPath
createFileOrDir absPath (CreateFile _ content) = do
    createDirectoryIfMissing True (takeDirectory absPath)
    TIO.writeFile absPath content
    putStrLn $ "[sabela] Created: " ++ absPath

mkFileEntry :: Text -> Bool -> FileEntry
mkFileEntry relPath isDir =
    FileEntry
        { feName = T.pack (last (splitPath' (T.unpack relPath)))
        , fePath = relPath
        , feIsDir = isDir
        }
  where
    splitPath' p = case break (== '/') p of
        (a, []) -> [a]
        (a, _ : bs) -> a : splitPath' bs

writeFileH :: App -> WriteFileRequest -> Handler Text
writeFileH app (WriteFileRequest relPath content) = liftIO $ do
    let workDir = envWorkDir (appEnv app)
        absPath = workDir </> T.unpack relPath
    rootCanon <- canonicalizePath workDir
    safe <- isSafeWriteTarget rootCanon absPath
    if not safe
        then pure "access denied"
        else do TIO.writeFile absPath content; pure "ok"

deleteFileH :: App -> DeleteFileRequest -> Handler NoContent
deleteFileH app (DeleteFileRequest relPath) = liftIO $ do
    let workDir = envWorkDir (appEnv app)
        absPath = workDir </> T.unpack relPath
    rootCanon <- canonicalizePath workDir
    canon <- canonicalizePath absPath
    if not (isWithinPath rootCanon canon) || canon == rootCanon
        then pure NoContent
        else do
            isDir <- doesDirectoryExist canon
            if isDir
                then removeDirectoryRecursive canon
                else removeFile canon
            pure NoContent

renameFileH :: App -> RenameFileRequest -> Handler NoContent
renameFileH app (RenameFileRequest oldRelPath newRelPath) = liftIO $ do
    let workDir = envWorkDir (appEnv app)
        oldAbs = workDir </> T.unpack oldRelPath
        newAbs = workDir </> T.unpack newRelPath
    rootCanon <- canonicalizePath workDir
    oldCanon <- canonicalizePath oldAbs
    safeNew <- isSafeWriteTarget rootCanon newAbs
    if not (isWithinPath rootCanon oldCanon) || oldCanon == rootCanon || not safeNew
        then pure NoContent
        else do renamePath oldAbs newAbs; pure NoContent

-- | True when parent and any existing/symlink target stay inside canonical root.
isSafeWriteTarget :: FilePath -> FilePath -> IO Bool
isSafeWriteTarget rootCanon targetPath = do
    parentCanon <- canonicalizePath (takeDirectory targetPath)
    sym <- isSymlink targetPath
    exists <- doesPathExist targetPath
    targetInside <-
        if exists
            then isWithinPath rootCanon <$> canonicalizePath targetPath
            else pure True
    pure (isWithinPath rootCanon parentCanon && not sym && targetInside)

-- | True when a path is a symbolic link, including dangling symlinks.
isSymlink :: FilePath -> IO Bool
isSymlink p = do
    r <- try (pathIsSymbolicLink p) :: IO (Either IOException Bool)
    pure $ case r of
        Right True -> True
        _ -> False

isPrefixOfPath :: FilePath -> FilePath -> Bool
isPrefixOfPath prefix path =
    let prefixParts = splitDirectories (normalise prefix)
        pathParts = splitDirectories (normalise path)
     in prefixParts `isPrefixOf` pathParts

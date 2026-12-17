{-# LANGUAGE OverloadedStrings #-}

{- | @POST /api/import-path@: bring a file the browser could only name, not
read, into the workspace. On ChromeOS a drag from the Files app hands a web
page the file's path while refusing it the bytes; the server, which runs in
the Linux container, can read that path once it is mapped from the host's
view of the share to the container's. A file already in the workspace is
used where it is; any other is copied into the data folder.
-}
module Sabela.Server.ImportPath (
    ImportPathRequest (..),
    ImportPathResult (..),
    importPathH,
    containerPath,
) where

import Control.Exception (IOException, try)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.List (isPrefixOf)
import qualified Data.List as L
import Data.Text (Text)
import qualified Data.Text as T
import Servant (Handler)
import System.Directory (
    canonicalizePath,
    copyFile,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    doesPathExist,
    getHomeDirectory,
    pathIsSymbolicLink,
 )
import System.FilePath (makeRelative, splitDirectories, takeFileName, (</>))

import Sabela.Server.Files (isWithinPath)
import Sabela.State (App (..))
import Sabela.State.Environment (Environment (..))

newtype ImportPathRequest = ImportPathRequest {ipPath :: Text}

instance FromJSON ImportPathRequest where
    parseJSON = withObject "ImportPathRequest" $ \o -> ImportPathRequest <$> o .: "ipPath"

data ImportPathResult = ImportPathResult
    { iprPath :: Maybe Text
    -- ^ The workspace-relative path to read, when the file could be brought in.
    , iprError :: Maybe Text
    }

instance ToJSON ImportPathResult where
    toJSON r = object ["iprPath" .= iprPath r, "iprError" .= iprError r]

importPathH :: App -> ImportPathRequest -> Handler ImportPathResult
importPathH app (ImportPathRequest raw) = liftIO $ do
    home <- getHomeDirectory
    let workDir = envWorkDir (appEnv app)
        candidates = containerPath home (T.unpack (T.strip raw))
    found <- firstExisting candidates
    case found of
        Nothing ->
            pure (ImportPathResult Nothing (Just (unsharedMsg raw)))
        Just path -> do
            rootCanon <- canonicalizePath workDir
            pathCanon <- canonicalizePath path
            shareRoots <- chromeOsShareRoots
            if isWithinPath rootCanon pathCanon
                then
                    pure
                        (ImportPathResult (Just (T.pack (makeRelative rootCanon pathCanon))) Nothing)
                else
                    if any (`isWithinPath` pathCanon) shareRoots
                        then copyIntoData rootCanon pathCanon
                        else
                            pure
                                ( ImportPathResult
                                    Nothing
                                    (Just "Path is outside the workspace and allowed share roots.")
                                )
  where
    firstExisting [] = pure Nothing
    firstExisting (p : ps) = do
        ok <- doesFileExist p
        if ok then pure (Just p) else firstExisting ps

unsharedMsg :: Text -> Text
unsharedMsg raw =
    "ChromeOS keeps "
        <> raw
        <> " on the host, where Linux cannot see it. In the Files app, "
        <> "right-click the folder it is in and choose \"Share with Linux\", "
        <> "or move the file into \"Linux files\", then drop it again."

chromeOsShareRoots :: IO [FilePath]
chromeOsShareRoots = do
    let shareRoot = "/mnt/chromeos"
    exists <- doesDirectoryExist shareRoot
    if exists then (: []) <$> canonicalizePath shareRoot else pure []

copyIntoData :: FilePath -> FilePath -> IO ImportPathResult
copyIntoData rootCanon pathCanon = do
    let destDir = rootCanon </> "data"
    createDirectoryIfMissing True destDir
    destDirCanon <- canonicalizePath destDir
    let dest = destDirCanon </> takeFileName pathCanon
    destSym <- isSymlink dest
    destExists <- doesPathExist dest
    destInside <-
        if destExists
            then isWithinPath rootCanon <$> canonicalizePath dest
            else pure True
    if not (isWithinPath rootCanon destDirCanon) || destSym || not destInside
        then
            pure
                ( ImportPathResult
                    Nothing
                    (Just "Refusing to write to a symlink or path outside the workspace.")
                )
        else do
            copyFile pathCanon dest
            pure (ImportPathResult (Just (T.pack (makeRelative rootCanon dest))) Nothing)

isSymlink :: FilePath -> IO Bool
isSymlink p = do
    r <- try (pathIsSymbolicLink p) :: IO (Either IOException Bool)
    pure $ case r of
        Right True -> True
        _ -> False

{- | Map a ChromeOS host path to its container mount under Crostini or
@/mnt/chromeos@. Raw host paths are never returned directly.
-}
containerPath :: FilePath -> FilePath -> [FilePath]
containerPath home p = crostini ++ shared
  where
    parts = splitDirectories p
    crostini = case parts of
        ("/" : "media" : "fuse" : share : rest)
            | "crostini_" `isPrefixOf` share -> [L.foldl' (</>) home rest]
        _ -> []
    shared = case parts of
        ("/" : "home" : "chronos" : _ : "MyFiles" : rest) ->
            [L.foldl' (</>) "/mnt/chromeos/MyFiles" rest]
        ("/" : "media" : "removable" : rest) -> [L.foldl' (</>) "/mnt/chromeos/removable" rest]
        ("/" : "media" : "fuse" : drive : "root" : rest)
            | "drivefs-" `isPrefixOf` drive ->
                [L.foldl' (</>) "/mnt/chromeos/GoogleDrive/MyDrive" rest]
        ("/" : "media" : "fuse" : drive : "team_drives" : rest)
            | "drivefs-" `isPrefixOf` drive ->
                [L.foldl' (</>) "/mnt/chromeos/GoogleDrive/SharedDrives" rest]
        ("/" : "media" : "fuse" : drive : "Computers" : rest)
            | "drivefs-" `isPrefixOf` drive ->
                [L.foldl' (</>) "/mnt/chromeos/GoogleDrive/Computers" rest]
        ("/" : "media" : "archive" : rest) -> [L.foldl' (</>) "/mnt/chromeos/archive" rest]
        _ -> []

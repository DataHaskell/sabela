{-# LANGUAGE OverloadedStrings #-}

{- | Whether a session should overlay the workspace's components. It does,
unless they were found not to build and have not changed since.
-}
module Sabela.Components.Overlay (
    sessionPackages,
    componentsFingerprint,
    switchComponentsOff,
    componentsOff,
) where

import Control.Monad (forM)
import Data.IORef (readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import System.FilePath (takeFileName, (</>))

import Sabela.Components (
    Component (..),
    componentsDirName,
    listComponents,
    withComponentOverlay,
 )
import Sabela.Components.Failure
import Sabela.Model (NotebookEvent (..))
import Sabela.State.App (App (..))
import Sabela.State.Environment (Environment (..))
import Sabela.State.EventBus (broadcast)

componentsFingerprint :: FilePath -> IO Text
componentsFingerprint workDir = do
    comps <- listComponents workDir
    fingerprintOf
        <$> forM comps (\c -> (,) (cmPath c) <$> TIO.readFile (workDir </> cmPath c))

{- | The record of broken components, if it still describes the sources on
disk. Once they have changed it is dropped, and the page told so.
-}
componentsOff :: App -> IO (Maybe ComponentsOff)
componentsOff app = do
    off <- readIORef (appComponentsOff app)
    case off of
        Nothing -> pure Nothing
        Just o -> do
            now <- componentsFingerprint (envWorkDir (appEnv app))
            if now == coFingerprint o
                then pure (Just o)
                else do
                    writeIORef (appComponentsOff app) Nothing
                    broadcast (appEvents app) (EvComponents "componentsOff" "" "")
                    pure Nothing

-- | The packages a session overlays, with the components only when they build.
sessionPackages :: App -> [FilePath] -> IO [FilePath]
sessionPackages app pkgs = do
    withOverlay <- withComponentOverlay (envWorkDir (appEnv app)) pkgs
    off <- componentsOff app
    pure $ case off of
        Just _ -> filter ((/= componentsDirName) . takeFileName) withOverlay
        Nothing -> withOverlay

-- | Record that the components do not build, and tell the page.
switchComponentsOff :: App -> Text -> Text -> IO ()
switchComponentsOff app modName message = do
    fp <- componentsFingerprint (envWorkDir (appEnv app))
    writeIORef (appComponentsOff app) (Just (ComponentsOff modName message fp))
    broadcast (appEvents app) (EvComponents "componentsOff" modName message)

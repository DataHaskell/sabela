{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Sabela.Session.Project (
    ReplSupport (..),
    buildTimeSupportDir,
    setupReplProject,
    writeFileIfChanged,
) where

import Control.Monad (unless)
import Data.FileEmbed (makeRelativeToProject)
import qualified Data.Text as T
import ScriptHs.Parser (CabalMeta (..))
import ScriptHs.Run (renderCabalFile, renderCabalProject)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO (readFile')
import System.Info (os)

buildTimeSupportDir :: FilePath
buildTimeSupportDir = $(makeRelativeToProject "sabela-notebook" >>= \p -> [|p|])

supportPackageName :: String
supportPackageName = "sabela-notebook"

data ReplSupport = WithNotebookSupport | WithNotebookAnd [T.Text] | BareRepl
    deriving (Eq, Show)

setupReplProject :: ReplSupport -> [FilePath] -> FilePath -> CabalMeta -> IO ()
setupReplProject support localPkgs dir meta = do
    createDirectoryIfMissing True dir
    _ <-
        writeFileIfChanged
            (dir </> "cabal.project")
            ( T.unpack
                ( renderCabalProject
                    localPkgs
                    (metaSourceRepos meta)
                    (metaExtraLibDirs meta)
                    (metaExtraIncludeDirs meta)
                )
                <> haddockStanza
            )
    ensureFile (dir </> "Main.hs") "main :: IO ()\nmain = pure ()\n"
    let extraDeps = case support of
            WithNotebookSupport -> [T.pack supportPackageName]
            WithNotebookAnd more -> T.pack supportPackageName : more
            BareRepl -> []
    _ <-
        writeFileIfChanged
            (dir </> "sabela-repl.cabal")
            (renderCabalFile "sabela-repl" (extraDeps <> impliedDeps meta) meta)
    pure ()

{- | Packages a declared dependency needs the session to have beside it. A
notebook embedding Python gets @unix@, which the harness uses to make the
interpreter's library visible to Python's C modules
('Sabela.Output.Optional.inlinePythonDefs'); it ships with GHC, so it costs no
build.
-}
impliedDeps :: CabalMeta -> [T.Text]
impliedDeps meta
    | os /= "mingw32" && "inline-python" `elem` map depName (metaDeps meta) = ["unix"]
    | otherwise = []
  where
    depName = T.takeWhile (\c -> c /= ' ' && c /= '>' && c /= '<' && c /= '=')

haddockStanza :: String
haddockStanza = "\npackage *\n  ghc-options: -haddock\n"

ensureFile :: FilePath -> String -> IO ()
ensureFile path content = do
    exists <- doesFileExist path
    unless exists $ writeFile path content

writeFileIfChanged :: FilePath -> String -> IO Bool
writeFileIfChanged path content = do
    exists <- doesFileExist path
    same <- if exists then (== content) <$> readFile' path else pure False
    if same then pure False else True <$ writeFile path content

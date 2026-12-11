{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Sabela.Session.Project (
    ReplSupport (..),
    HaddockScope (..),
    ProjectBuildPolicy (..),
    readProjectBuildPolicy,
    renderProjectTail,
    buildTimeSupportDir,
    setupReplProject,
    setupReplProjectWith,
    stripIndexStateFromProject,
    writeFileIfChanged,
) where

import Control.Monad (unless)
import Data.Char (isAlphaNum, toLower)
import Data.FileEmbed (makeRelativeToProject)
import Data.List (nub)
import qualified Data.Text as T
import ScriptHs.Parser (CabalMeta (..))
import ScriptHs.Run (renderCabalFile, renderCabalProject)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (readFile')
import System.Info (os)

buildTimeSupportDir :: FilePath
buildTimeSupportDir = $(makeRelativeToProject "sabela-notebook" >>= \p -> [|p|])

supportPackageName :: String
supportPackageName = "sabela-notebook"

data ReplSupport = WithNotebookSupport | WithNotebookAnd [T.Text] | BareRepl
    deriving (Eq, Show)

data HaddockScope
    = HaddockAll
    | HaddockDirectAndSatellites
    | HaddockNone
    deriving (Eq, Show)

data ProjectBuildPolicy = ProjectBuildPolicy
    { pbpIndexState :: Maybe T.Text
    , pbpDynamicOnly :: Bool
    , pbpHaddockScope :: HaddockScope
    }
    deriving (Eq, Show)

readProjectBuildPolicy :: IO ProjectBuildPolicy
readProjectBuildPolicy = do
    mIdx <- lookupEnv "SABELA_INDEX_STATE"
    mDyn <- lookupEnv "SABELA_DYNAMIC_ONLY"
    mHad <- lookupEnv "SABELA_HADDOCK_SCOPE"
    let idx = case fmap (map toLower . T.unpack . T.strip . T.pack) mIdx of
            Nothing -> Nothing
            Just "" -> Nothing
            Just "none" -> Nothing
            Just "head" -> Nothing
            Just _ -> fmap (T.strip . T.pack) mIdx
        dyn = case fmap (map toLower) mDyn of
            Just "0" -> False
            Just "false" -> False
            _ -> True
        had = case fmap (map toLower) mHad of
            Just "all" -> HaddockAll
            Just "none" -> HaddockNone
            _ -> HaddockDirectAndSatellites
    pure
        ProjectBuildPolicy
            { pbpIndexState = idx
            , pbpDynamicOnly = dyn
            , pbpHaddockScope = had
            }

setupReplProject :: ReplSupport -> [FilePath] -> FilePath -> CabalMeta -> IO ()
setupReplProject support localPkgs dir meta = do
    policy <- readProjectBuildPolicy
    setupReplProjectWith policy support localPkgs dir meta

setupReplProjectWith ::
    ProjectBuildPolicy -> ReplSupport -> [FilePath] -> FilePath -> CabalMeta -> IO ()
setupReplProjectWith policy support localPkgs dir meta = do
    createDirectoryIfMissing True dir
    let extraDeps = case support of
            WithNotebookSupport -> [T.pack supportPackageName]
            WithNotebookAnd more -> T.pack supportPackageName : more
            BareRepl -> []
        allDeps = extraDeps <> impliedDeps meta <> metaDeps meta
        projContent =
            T.unpack
                ( renderCabalProject
                    localPkgs
                    (metaSourceRepos meta)
                    (metaExtraLibDirs meta)
                    (metaExtraIncludeDirs meta)
                )
                <> renderProjectTail policy allDeps
    _ <- writeFileIfChanged (dir </> "cabal.project") projContent
    ensureFile (dir </> "Main.hs") "main :: IO ()\nmain = pure ()\n"
    _ <-
        writeFileIfChanged
            (dir </> "sabela-repl.cabal")
            (renderCabalFile "sabela-repl" (extraDeps <> impliedDeps meta) meta)
    pure ()

renderProjectTail :: ProjectBuildPolicy -> [T.Text] -> String
renderProjectTail policy deps =
    concat
        [ indexStateStanza (pbpIndexState policy)
        , dynamicOnlyStanza (pbpDynamicOnly policy)
        , haddockStanza (pbpHaddockScope policy) deps
        ]

indexStateStanza :: Maybe T.Text -> String
indexStateStanza Nothing = ""
indexStateStanza (Just ts) = "\nindex-state: " <> T.unpack ts <> "\n"

dynamicOnlyStanza :: Bool -> String
dynamicOnlyStanza False = ""
dynamicOnlyStanza True =
    "\npackage *\n  shared: True\n  library-vanilla: False\n  executable-dynamic: True\n"

haddockStanza :: HaddockScope -> [T.Text] -> String
haddockStanza HaddockNone _ = ""
haddockStanza HaddockAll _ = "\npackage *\n  ghc-options: -haddock\n"
haddockStanza HaddockDirectAndSatellites deps =
    let pkgs = nub (concatMap expandSatellites (map depName deps))
     in concatMap (\p -> "\npackage " <> T.unpack p <> "\n  ghc-options: -haddock\n") pkgs
  where
    expandSatellites "dataframe" =
        [ "dataframe"
        , "dataframe-core"
        , "dataframe-operations"
        , "dataframe-csv"
        , "dataframe-parquet"
        , "dataframe-json"
        , "dataframe-viz"
        , "dataframe-learn"
        , "dataframe-lazy"
        , "dataframe-th"
        ]
    expandSatellites p
        | T.null p = []
        | otherwise = [p]

{- | Remove any @index-state:@ line from @<dir>/cabal.project@ so a solver retry
can resolve packages published after the pinned snapshot. Returns True if removed.
-}
stripIndexStateFromProject :: FilePath -> IO Bool
stripIndexStateFromProject dir = do
    let path = dir </> "cabal.project"
    exists <- doesFileExist path
    if not exists
        then pure False
        else do
            raw <- readFile' path
            let ls = lines raw
                filtered = filter (not . ("index-state:" `T.isPrefixOf`) . T.stripStart . T.pack) ls
            if length filtered == length ls
                then pure False
                else do
                    writeFile path (unlines filtered)
                    pure True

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

depName :: T.Text -> T.Text
depName = T.takeWhile (\c -> isAlphaNum c || c == '-') . T.strip

ensureFile :: FilePath -> String -> IO ()
ensureFile path content = do
    exists <- doesFileExist path
    unless exists $ writeFile path content

writeFileIfChanged :: FilePath -> String -> IO Bool
writeFileIfChanged path content = do
    exists <- doesFileExist path
    same <- if exists then (== content) <$> readFile' path else pure False
    if same then pure False else True <$ writeFile path content

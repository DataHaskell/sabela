{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Cache keys: what a cell's stored values are a function of.

Haskell values cannot in general be hashed by content, so a key hashes what
produced them instead (marimo's "execution path"):

* the resolved build — the repl project's cabal plan, and the sources of every
  local package in it, so editing a library overlay invalidates;
* the notebook's ambient context — every import, flag and pragma, every cell
  that declares instances, defaults or splices, and the prelude — which
  reaches cells without any name linking them;
* the cell's own code, as tokens (comments and spacing do not count);
* the keys of the cells it depends on, so an upstream edit invalidates;
* the cell's widget values, the bridge values it reads, and the files it
  names (literal paths and @-- cache: watch@ entries).

Coarse on purpose: anything that might change a value changes its key.
-}
module Sabela.Cache.Key (
    cacheKeyVersion,
    envFingerprint,
    ambientText,
    depGraphFromSymbols,
    cellKeys,
    cellKeysWithDeps,
    literalPaths,
    fileFingerprint,
    sha256Text,
) where

import Control.Exception (SomeException, try)
import Control.Monad (forM)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (Value (..), eitherDecodeStrict')
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.Foldable (toList)
import Data.List (sort)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory (
    doesDirectoryExist,
    doesFileExist,
    getFileSize,
    getModificationTime,
    listDirectory,
 )
import System.FilePath (
    dropTrailingPathSeparator,
    equalFilePath,
    normalise,
    takeExtension,
    (</>),
 )

import Sabela.Model (Cell (..))
import Sabela.Output (displayPrelude)
import Sabela.Output.Optional (OptionalDisplay (..), optionalDisplays)
import Sabela.Parse (CellSymbols (..), cellSymbols)
import Sabela.Parse.Change (codeSignature)
import Sabela.Topo (TopoResult (..), topoSort)
import ScriptHs.Parser (Line (..), ScriptFile (..), parseScriptNumbered)

-- | Bump when anything about how values are stored or restored changes.
cacheKeyVersion :: Text
cacheKeyVersion = "sabela-cell-cache-1"

sha256Text :: Text -> Text
sha256Text t = T.pack (show (hash (TE.encodeUtf8 t) :: Digest SHA256))

{- | The resolved build, from the repl project's cabal plan: its bytes (unit
ids, versions, flags, compiler) plus the size and mtime of every source file
of every local package in it. Unit ids of local packages do not change when
their sources do, which is why the sources are walked.
-}
envFingerprint :: FilePath -> IO Text
envFingerprint projectDir = do
    let planPath = projectDir </> "dist-newstyle" </> "cache" </> "plan.json"
    planBytes <-
        either (\(_ :: SomeException) -> BS.empty) id <$> try (BS.readFile planPath)
    -- The repl project itself is listed as a local package, but everything in
    -- it is generated from the notebook (dependencies are in the plan, compiled
    -- cells in the ambient text) and rewritten with fresh mtimes, so skip it.
    let ownDir = dropTrailingPathSeparator (normalise projectDir)
        locals =
            sort
                [ d
                | d <- localPackageDirs planBytes
                , not (equalFilePath (dropTrailingPathSeparator (normalise d)) ownDir)
                ]
    trees <- forM locals $ \d -> do
        files <- sourceTree d
        pure (T.pack d <> "\n" <> T.unlines files)
    pure (sha256Text (T.unlines (T.pack (show (hash planBytes :: Digest SHA256)) : trees)))

localPackageDirs :: BS.ByteString -> [FilePath]
localPackageDirs raw = case eitherDecodeStrict' raw of
    Right (Object o)
        | Just (Array units) <- KM.lookup "install-plan" o ->
            S.toList . S.fromList $
                [ T.unpack p
                | Object u <- toList units
                , Just (Object src) <- [KM.lookup "pkg-src" u]
                , Just (String "local") <- [KM.lookup "type" src]
                , Just (String p) <- [KM.lookup "path" src]
                ]
    _ -> []

-- | Every source-like file under a package directory, as @path size mtime@.
sourceTree :: FilePath -> IO [Text]
sourceTree root = go ""
  where
    go rel = do
        names <-
            either (\(_ :: SomeException) -> []) id <$> try (listDirectory (root </> rel))
        fmap concat . forM (sort names) $ \n -> do
            let relPath = if null rel then n else rel </> n
                full = root </> relPath
            isDir <- doesDirectoryExist full
            if isDir
                then if n `elem` skippedDirs || take 1 n == "." then pure [] else go relPath
                else
                    if takeExtension n `elem` sourceExts
                        then do
                            size <- getFileSize full
                            mtime <- getModificationTime full
                            pure [T.pack (relPath <> " " <> show size <> " " <> show mtime)]
                        else pure []
    skippedDirs = ["dist-newstyle", "dist", "ghci-objs", "node_modules", "_build"]
    sourceExts = [".hs", ".lhs", ".hsc", ".hs-boot", ".cabal", ".c", ".h", ".x", ".y", ".chs"]

preludeHash :: Text
preludeHash = sha256Text (T.unlines (displayPrelude : map odDefs optionalDisplays))

{- | The parts of a notebook that change what every cell means without any
name linking them, in notebook order. A cell contributes its imports, flags,
pragmas and dependency declarations; one declaring instances, defaults,
deriving clauses, splices or quasi-quotes contributes all its code. A compiled
cell is otherwise keyed like any other, through the (unpruned) dependency
graph: a cell using a compiled function or type depends on the cell defining
it, so editing a compiled cell invalidates only what uses it.
-}
ambientText :: [Cell] -> Text
ambientText cells =
    T.unlines $
        cacheKeyVersion
            : preludeHash
            : concatMap contribution cells
  where
    contribution c =
        let (sf, numbered) = parseScriptNumbered (cellSource c)
            ls = map snd numbered
            scoped = [t | l <- ls, Just t <- [scopeLine l]]
         in T.pack (show (scriptMeta sf))
                : scoped
                ++ [codeSignature (cellSource c) | ambientCode ls]
    scopeLine (Import t) = Just t
    scopeLine (Pragma t) = Just t
    scopeLine (GhciCommand t) = Just t
    scopeLine _ = Nothing
    ambientCode = any (ambientLine . lineOf)
    lineOf (HaskellLine t) = T.stripStart t
    lineOf _ = ""
    ambientLine t =
        any
            (`T.isPrefixOf` t)
            [ "instance "
            , "deriving "
            , "default "
            , "default("
            , "$("
            , "type instance "
            , "type family "
            ]
            || "|]" `T.isInfixOf` t

-- | Build the unpruned dependency graph from pre-parsed 'CellSymbols'.
depGraphFromSymbols :: M.Map Int CellSymbols -> [Cell] -> M.Map Int (S.Set Int)
depGraphFromSymbols syms cells = M.fromList [(cellId c, depsOf c) | c <- cells]
  where
    defsOf cid = maybe S.empty csDefs (M.lookup cid syms)
    defMap = L.foldl' addDefs M.empty cells
    addDefs dm c =
        let ds = defsOf (cellId c)
         in if any (`M.member` dm) (S.toAscList ds)
                then dm
                else S.foldl' (\m n -> M.insert n (cellId c) m) dm ds
    methods = S.unions [csClassMethods s | s <- M.elems syms]
    inv f =
        M.fromListWith
            S.union
            [(n, S.singleton i) | (i, s) <- M.toList syms, n <- S.toList (f s)]
    provMap = inv (\s -> csProvides s `S.intersection` methods)
    mutMap = inv csMutates
    instMap = inv csInstanceTypes
    surf =
        M.fromList
            [(n, maybe (S.singleton n) defsOf (M.lookup n defMap)) | n <- M.keys instMap]
    touched u = S.fromList [n | (n, sf) <- M.toList surf, not (S.disjoint sf u)]
    provs pm own u =
        [ p
        | n <- S.toList u
        , S.notMember n own
        , p <- S.toList (M.findWithDefault S.empty n pm)
        ]
    depsOf c = case M.lookup (cellId c) syms of
        Nothing -> S.empty
        Just s ->
            let u = csUses s
                own = [d | n <- S.toList u, Just d <- [M.lookup n defMap]]
                allD =
                    own
                        ++ provs provMap S.empty u
                        ++ provs mutMap (csMutates s) u
                        ++ provs instMap (csInstanceTypes s) (touched u)
             in S.delete (cellId c) (S.fromList allD)

-- | Keys for every Haskell code cell, folding upstream keys in topo order.
cellKeys :: Text -> Text -> M.Map Int Text -> [Cell] -> M.Map Int Text
cellKeys env ambient extra cells =
    let syms = M.fromList [(cellId c, cellSymbols (cellSource c)) | c <- cells]
     in cellKeysWithDeps env ambient extra (depGraphFromSymbols syms cells) cells

-- | Key every cell using a precomputed dependency graph.
cellKeysWithDeps ::
    Text ->
    Text ->
    M.Map Int Text ->
    M.Map Int (S.Set Int) ->
    [Cell] ->
    M.Map Int Text
cellKeysWithDeps env ambient extra deps cells =
    L.foldl' step M.empty (trOrdered (topoSort cells deps))
  where
    amb = sha256Text ambient
    step acc c =
        let cid = cellId c
            upKeys = [M.lookup u acc | u <- S.toList (M.findWithDefault S.empty cid deps)]
            parts =
                [ cacheKeyVersion
                , env
                , amb
                , codeSignature (cellSource c)
                , M.findWithDefault "" cid extra
                ]
         in if Nothing `elem` upKeys
                then acc
                else
                    M.insert cid (sha256Text (T.unlines (parts ++ sort (catMaybes upKeys)))) acc

{- | String literals in a cell that look like file paths, the inputs a cell
most often reads without the notebook knowing.
-}
literalPaths :: Text -> [FilePath]
literalPaths src =
    [ T.unpack lit
    | line <- T.lines src
    , not ("--" `T.isPrefixOf` T.stripStart line)
    , lit <- stringLiterals line
    , not (T.null lit)
    , T.any (`elem` ("./" :: String)) lit
    , not (T.any (`elem` ("\n\\" :: String)) lit)
    ]

stringLiterals :: Text -> [Text]
stringLiterals t = case T.breakOn "\"" t of
    (_, "") -> []
    (_, rest) ->
        let (lit, after) = T.breakOn "\"" (T.drop 1 rest)
         in if T.null after then [] else lit : stringLiterals (T.drop 1 after)

{- | File size and mtime fingerprint; the flag marks mtimes under 2s as racy
so values computed from recently modified files are not cached.
-}
fileFingerprint :: FilePath -> IO (Text, Bool)
fileFingerprint path = do
    exists <- doesFileExist path
    if not exists
        then pure (T.pack path <> " absent", False)
        else do
            size <- getFileSize path
            mtime <- getModificationTime path
            now <- getCurrentTime
            pure
                ( T.pack (path <> " " <> show size <> " " <> show mtime)
                , diffUTCTime now mtime < 2
                )

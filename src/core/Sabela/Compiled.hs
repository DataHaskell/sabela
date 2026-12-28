{-# LANGUAGE OverloadedStrings #-}

module Sabela.Compiled (
    defaultModuleName,
    objectCodeOptions,
    verifyDirective,
    VerifyMode (..),
    compiledDirective,
    isCompiledCell,
    CompilePlan (..),
    emptyCompilePlan,
    planCompiledModules,
    moduleFilePath,
    pruneIntraModuleDeps,
    compiledRootExpansion,
) where

import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Sabela.Deps (sabelaDefaultExts)
import Sabela.Model (Cell (..), CellError (..), bareCellError)
import qualified Sabela.Topo as Topo
import ScriptHs.Compiled (
    CellChunk (..),
    CompileIssue (..),
    checkCompilable,
    isValidModuleName,
    linePragmaTag,
    renderCompiledModule,
 )
import ScriptHs.Parser (
    CabalMeta (..),
    CompileDirective (..),
    Line (..),
    ScriptFile (..),
    parseScriptNumbered,
 )

defaultModuleName :: Text
defaultModuleName = "SabelaCompiled"

objectCodeOptions :: Text
objectCodeOptions =
    "{-# OPTIONS_GHC -fobject-code -O2 -fexpose-all-unfoldings #-}"

data VerifyMode
    = VerifyDefault
    | VerifyFpExact
    deriving (Eq, Show)

-- | Recognize @-- verify@, @-- verify: ModName@, or @-- verify-fp-exact@ in a cell.
verifyDirective :: Cell -> Maybe (VerifyMode, CompileDirective)
verifyDirective c = go (T.lines (cellSource c))
  where
    go [] = Nothing
    go (l : ls) =
        let s = T.strip l
         in case T.stripPrefix "-- verify-fp-exact:" s of
                Just rest -> Just (VerifyFpExact, CompileNamed (T.strip rest))
                Nothing
                    | s == "-- verify-fp-exact" -> Just (VerifyFpExact, CompileDefault)
                    | Just rest <- T.stripPrefix "-- verify:" s ->
                        Just (VerifyDefault, CompileNamed (T.strip rest))
                    | s == "-- verify" -> Just (VerifyDefault, CompileDefault)
                    | otherwise -> go ls

verifyPluginOptions :: VerifyMode -> Text
verifyPluginOptions VerifyDefault =
    "{-# OPTIONS_GHC -Wno-orphans -fplugin=DataFrame.Verify -fplugin-opt=DataFrame.Verify:json #-}"
verifyPluginOptions VerifyFpExact =
    "{-# OPTIONS_GHC -Wno-orphans -fplugin=DataFrame.Verify -fplugin-opt=DataFrame.Verify:json -fplugin-opt=DataFrame.Verify:fp-exact #-}"

compiledDirective :: Cell -> Maybe CompileDirective
compiledDirective c =
    case verifyDirective c of
        Just (_, dir) -> Just dir
        Nothing -> scriptCompile . fst . parseScriptNumbered . cellSource $ c

isCompiledCell :: Cell -> Bool
isCompiledCell = isJust . compiledDirective

directiveModule :: CompileDirective -> Text
directiveModule CompileDefault = defaultModuleName
directiveModule (CompileNamed n) = n

data CompilePlan = CompilePlan
    { cpModules :: M.Map Text Text
    , cpCellModule :: M.Map Int Text
    , cpModuleDeps :: M.Map Text (S.Set Text)
    , cpViolations :: M.Map Int [CellError]
    }
    deriving (Eq, Show)

emptyCompilePlan :: CompilePlan
emptyCompilePlan = CompilePlan M.empty M.empty M.empty M.empty

moduleFilePath :: Text -> FilePath
moduleFilePath name = T.unpack (T.replace "." "/" name) <> ".hs"

planCompiledModules :: M.Map Int Int -> [Cell] -> CompilePlan
planCompiledModules posMap allCode =
    let (defMap, redefMap) = Topo.buildDefMap allCode
        candidates =
            [ (c, directiveModule dir)
            | c <- allCode
            , not (M.member (cellId c) redefMap)
            , Just dir <- [compiledDirective c]
            ]
        violations =
            M.fromListWith
                (++)
                (concatMap (cellViolations posMap defMap candidates) candidates)
        valid = [cm | cm@(c, _) <- candidates, not (M.member (cellId c) violations)]
        cellModule = M.fromList [(cellId c, m) | (c, m) <- valid]
        modDeps = moduleDeps defMap cellModule valid
        cycleViolations = moduleCycleViolations posMap cellModule modDeps valid
        violations' = M.unionWith (++) violations cycleViolations
        valid' = [cm | cm@(c, _) <- valid, not (M.member (cellId c) violations')]
        cellModule' = M.fromList [(cellId c, m) | (c, m) <- valid']
        modDeps' = moduleDeps defMap cellModule' valid'
     in CompilePlan
            { cpModules = renderModules modDeps' valid'
            , cpCellModule = cellModule'
            , cpModuleDeps = modDeps'
            , cpViolations = violations'
            }

cellViolations ::
    M.Map Int Int ->
    M.Map Text Int ->
    [(Cell, Text)] ->
    (Cell, Text) ->
    [(Int, [CellError])]
cellViolations posMap defMap candidates (c, modName) =
    [(cellId c, errs) | not (null errs)]
  where
    compiledIds = S.fromList [cellId cc | (cc, _) <- candidates]
    (_, numbered) = parseScriptNumbered (cellSource c)
    (_, uses) = Topo.cellNames (cellSource c)
    nameErrs =
        [ planError
            ( "invalid module name '"
                <> modName
                <> "' — use dot-separated capitalized segments, e.g. 'Training.Core'"
            )
        | not (isValidModuleName modName)
        ]
    declErrs =
        [ bareCellError (Just (ciLine i)) Nothing (ciReason i)
        | i <- checkCompilable (maskDeclQuasiQuotes numbered)
        ]
    bridgeErrs =
        [ planError
            "compiled cells cannot use bridge values (_bridge_*) — they exist only at the prompt; read them in an interpreted cell and pass the result as an argument"
        | any ("_bridge_" `T.isPrefixOf`) (S.toList uses)
        ]
    interpErrs =
        [ planError
            ( "'"
                <> name
                <> "' is defined in interpreted cell "
                <> position posMap definer
                <> "; a compiled cell cannot use prompt definitions. Mark that cell '-- compile' or pass the value as an argument."
            )
        | name <- S.toList uses
        , Just definer <- [M.lookup name defMap]
        , definer /= cellId c
        , not (S.member definer compiledIds)
        ]
    errs = nameErrs ++ declErrs ++ bridgeErrs ++ interpErrs

planError :: Text -> CellError
planError = bareCellError Nothing Nothing

-- | Drop top-level declaration quasiquote blocks (@[schema| ... |]@) before
-- passing lines to @scripths@'s 'checkCompilable', which otherwise treats
-- lines inside a quasiquote as top-level expressions.
maskDeclQuasiQuotes :: [(Int, Line)] -> [(Int, Line)]
maskDeclQuasiQuotes = go False
  where
    go _ [] = []
    go False (item@(_, HaskellLine l) : rest)
        | isOpenDeclQQ l =
            if "|]" `T.isInfixOf` T.drop 1 (snd (T.breakOn "|" l))
                then go False rest
                else go True rest
        | otherwise = item : go False rest
    go False (item : rest) = item : go False rest
    go True ((_, HaskellLine l) : rest)
        | "|]" `T.isInfixOf` l = go False rest
        | otherwise = go True rest
    go True (_ : rest) = go True rest

isOpenDeclQQ :: Text -> Bool
isOpenDeclQQ l =
    let s = T.stripStart l
     in "[" `T.isPrefixOf` s
            && not ("[]" `T.isPrefixOf` s)
            && "|" `T.isInfixOf` s
            && not (T.isPrefixOf "[|" s)

position :: M.Map Int Int -> Int -> Text
position posMap cid = T.pack (show (M.findWithDefault cid cid posMap))

moduleDeps ::
    M.Map Text Int -> M.Map Int Text -> [(Cell, Text)] -> M.Map Text (S.Set Text)
moduleDeps defMap cellModule valid =
    M.fromListWith
        S.union
        ( [(m, S.empty) | (_, m) <- valid]
            ++ [ (m, S.singleton depMod)
               | (c, m) <- valid
               , let (_, uses) = Topo.cellNames (cellSource c)
               , name <- S.toList uses
               , Just definer <- [M.lookup name defMap]
               , Just depMod <- [M.lookup definer cellModule]
               , depMod /= m
               ]
        )

moduleCycleViolations ::
    M.Map Int Int ->
    M.Map Int Text ->
    M.Map Text (S.Set Text) ->
    [(Cell, Text)] ->
    M.Map Int [CellError]
moduleCycleViolations _posMap _cellModule modDeps valid =
    let cyclic = cyclicModules modDeps
        msg =
            "modules {"
                <> T.intercalate ", " (S.toAscList cyclic)
                <> "} import each other in a cycle — give the mutually recursive cells the same '-- compile:' module name"
     in M.fromList
            [ (cellId c, [planError msg])
            | (c, m) <- valid
            , S.member m cyclic
            ]
  where
    cyclicModules deps =
        let mods = M.keys deps
            shrink ms =
                let leaves =
                        [ m
                        | m <- S.toList ms
                        , S.null (S.intersection ms (M.findWithDefault S.empty m deps))
                        ]
                 in if null leaves then ms else shrink (ms `S.difference` S.fromList leaves)
         in shrink (S.fromList mods)

renderModules :: M.Map Text (S.Set Text) -> [(Cell, Text)] -> M.Map Text Text
renderModules modDeps valid =
    M.fromList
        [ (m, renderOne m cellsOf)
        | (m, cellsOf) <- M.toList grouped
        ]
  where
    grouped = M.fromListWith (flip (++)) [(m, [c]) | (c, m) <- valid]
    renderOne m cellsOf =
        let exts = sabelaDefaultExts ++ concatMap cellExts cellsOf
            imports =
                ["import " <> dep | dep <- S.toAscList (M.findWithDefault S.empty m modDeps)]
            chunks = map toChunk cellsOf
            qqBlocks = concatMap extractDeclQuasiQuotes cellsOf
            verifyModes = [vm | c <- cellsOf, Just (vm, _) <- [verifyDirective c]]
            verifyHdr = case verifyModes of
                [] -> ""
                ms
                    | VerifyFpExact `elem` ms -> verifyPluginOptions VerifyFpExact <> "\n"
                    | otherwise -> verifyPluginOptions VerifyDefault <> "\n"
            rendered = renderCompiledModule m exts imports chunks
            withQQ = insertQuasiQuotes qqBlocks rendered
         in objectCodeOptions <> "\n" <> verifyHdr <> withQQ
    cellExts = metaExts . scriptMeta . fst . parseScriptNumbered . cellSource
    toChunk c =
        CellChunk
            { ccTag = linePragmaTag (cellId c)
            , ccLines = maskDeclQuasiQuotes (snd (parseScriptNumbered (cellSource c)))
            }

-- | Extract top-level declaration quasiquote blocks (@[schema| ... |]@) from a
-- cell, tagged with their original @{-# LINE ... #-}@ pragma.
extractDeclQuasiQuotes :: Cell -> [Text]
extractDeclQuasiQuotes c = go False [] (snd (parseScriptNumbered (cellSource c)))
  where
    tag = linePragmaTag (cellId c)
    lineHdr n = "{-# LINE " <> T.pack (show n) <> " \"" <> tag <> "\" #-}"
    go _ _ [] = []
    go False _ ((n, HaskellLine l) : rest)
        | isOpenDeclQQ l =
            if "|]" `T.isInfixOf` T.drop 1 (snd (T.breakOn "|" l))
                then (lineHdr n <> "\n" <> l) : go False [] rest
                else go True [l, lineHdr n] rest
        | otherwise = go False [] rest
    go False _ (_ : rest) = go False [] rest
    go True acc ((_, HaskellLine l) : rest)
        | "|]" `T.isInfixOf` l =
            T.unlines (reverse (l : acc)) : go False [] rest
        | otherwise = go True (l : acc) rest
    go True acc (_ : rest) = go True acc rest

-- | Insert extracted declaration quasiquote blocks after the import section
-- (right before the first non-import declaration) so types generated by
-- @[schema| ... |]@ are in scope for all functions in the module.
insertQuasiQuotes :: [Text] -> Text -> Text
insertQuasiQuotes [] src = src
insertQuasiQuotes qqs src =
    let ls = T.lines src
        -- Find the last `import ` line (or `module ... where` if no imports).
        idx = lastImportOrModIdx ls
        (before, after) = splitAt (idx + 1) ls
     in T.unlines (before ++ [""] ++ qqs ++ after)
  where
    lastImportOrModIdx ls =
        let numbered = zip [0 :: Int ..] ls
            impIdxs = [i | (i, l) <- numbered, "import " `T.isPrefixOf` T.stripStart l]
            modIdxs = [i | (i, l) <- numbered, "module " `T.isPrefixOf` T.stripStart l]
         in case reverse impIdxs of
                (i : _) -> i
                [] -> case reverse modIdxs of
                    (i : _) -> i
                    [] -> length ls - 1

pruneIntraModuleDeps ::
    M.Map Int Text -> M.Map Int (S.Set Int) -> M.Map Int (S.Set Int)
pruneIntraModuleDeps cellModule =
    M.mapWithKey $ \cid deps -> case M.lookup cid cellModule of
        Nothing -> deps
        Just m -> S.filter (\d -> M.lookup d cellModule /= Just m) deps

compiledRootExpansion :: CompilePlan -> S.Set Int -> S.Set Int
compiledRootExpansion cplan affected =
    let touched =
            S.fromList
                [m | (cid, m) <- M.toList (cpCellModule cplan), S.member cid affected]
        importers = Topo.reverseGraph (cpModuleDeps cplan)
        closure = Topo.reachableFrom touched importers
     in S.fromList
            [cid | (cid, m) <- M.toList (cpCellModule cplan), S.member m closure]

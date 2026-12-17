{-# LANGUAGE OverloadedStrings #-}

-- | Pure Haskell vocabulary and package-token helpers shared across core and AI.
module Sabela.Parse.Vocab (
    harnessNames,
    knownExtensions,
    stripPkgVersion,
    splitPkgVersion,
    pinnedDep,
    depName,
) where

import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T

harnessNames :: [Text]
harnessNames =
    [ "_sabela"
    , "ghciStepIO"
    , "SABELA_PURE_"
    ]

knownExtensions :: [Text]
knownExtensions =
    [ "OverloadedStrings"
    , "TemplateHaskell"
    , "ScopedTypeVariables"
    , "TypeApplications"
    , "FlexibleContexts"
    , "FlexibleInstances"
    , "MultiParamTypeClasses"
    , "RankNTypes"
    , "GADTs"
    , "DataKinds"
    , "DeriveFunctor"
    , "DeriveGeneric"
    , "DeriveAnyClass"
    , "GeneralizedNewtypeDeriving"
    , "DerivingStrategies"
    , "StandaloneDeriving"
    , "TupleSections"
    , "LambdaCase"
    , "MultiWayIf"
    , "RecordWildCards"
    , "NamedFieldPuns"
    , "BangPatterns"
    , "ViewPatterns"
    , "ConstraintKinds"
    , "KindSignatures"
    , "PolyKinds"
    , "TypeFamilies"
    , "TypeOperators"
    , "InstanceSigs"
    , "ExistentialQuantification"
    , "FunctionalDependencies"
    , "QuasiQuotes"
    , "BlockArguments"
    , "ImportQualifiedPost"
    , "NumericUnderscores"
    , "OverloadedLabels"
    ]

stripPkgVersion :: Text -> Text
stripPkgVersion u
    | null kept = u
    | otherwise = T.intercalate "-" kept
  where
    parts = T.splitOn "-" u
    kept = reverse (dropWhile isVer (reverse parts))
    isVer p = not (T.null p) && T.all (\c -> isDigit c || c == '.') p

-- | @text-2.0.2@ -> @("text", Just "2.0.2")@; a version-less token keeps Nothing.
splitPkgVersion :: Text -> (Text, Maybe Text)
splitPkgVersion tok
    | name == tok = (tok, Nothing)
    | otherwise = (name, Just (T.drop (T.length name + 1) tok))
  where
    name = stripPkgVersion tok

-- | Pin a dependency entry to the version its evidence names.
pinnedDep :: Text -> Maybe Text -> Text
pinnedDep name = maybe name (\v -> name <> " ==" <> v)

-- | The package name of a dependency entry, its constraint dropped.
depName :: Text -> Text
depName = T.strip . T.takeWhile (`notElem` (" =<>^" :: String)) . T.strip

{-# LANGUAGE OverloadedStrings #-}

{- | The @-- cache:@ directive a cell opts into the persistent cache with:

> -- cache: persist
> -- cache: watch data/train.csv

@persist@ stores the values the cell binds on disk, so a kernel restart or a
compile replay binds them back instead of running the cell; @watch@ names a
file whose contents the cached values depend on beyond the paths written
literally in the cell; @off@ wins over everything. The directive is an
ordinary comment, so GHCi never sees it as code.
-}
module Sabela.Cache.Directive (
    CacheDirective (..),
    cacheDirective,
) where

import Data.Text (Text)
import qualified Data.Text as T

data CacheDirective = CacheDirective
    { cdPersist :: Bool
    , cdWatch :: [FilePath]
    }
    deriving (Eq, Show)

cacheDirective :: Text -> CacheDirective
cacheDirective src =
    let ds = concatMap directiveWords (T.lines src)
        off = any (== ["off"]) ds
     in CacheDirective
            { cdPersist = not off && any (== ["persist"]) ds
            , cdWatch = [T.unpack (T.unwords ps) | ("watch" : ps@(_ : _)) <- ds]
            }

directiveWords :: Text -> [[Text]]
directiveWords line = case T.stripPrefix "--" (T.stripStart line) of
    Just rest
        | Just body <- T.stripPrefix "cache:" (T.stripStart rest) ->
            [T.words body]
    _ -> []

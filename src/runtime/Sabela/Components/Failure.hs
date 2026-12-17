{-# LANGUAGE OverloadedStrings #-}

{- | When the workspace's components do not build. A session's log is read
for the component at fault, and the kernel is then started without the
components package, so one broken module costs the notebooks that import it
and no others. The record carries a fingerprint of the component sources, so
the next start tries them again as soon as any of them has changed.
-}
module Sabela.Components.Failure (
    ComponentsOff (..),
    componentFailureIn,
    fingerprintOf,
) where

import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T

data ComponentsOff = ComponentsOff
    { coModule :: Text
    -- ^ The module the build stopped on, or empty when the log does not say.
    , coMessage :: Text
    , coFingerprint :: Text
    }
    deriving (Eq, Show)

{- | The component a build log blames: the first compiler error located in a
file under @Components/@, with the lines that explain it. Nothing when the
log's failure is not the components package's.
-}
componentFailureIn :: Text -> Maybe (Text, Text)
componentFailureIn buildLog = case break isComponentError ls of
    (_, l : rest) -> Just (moduleOf l, T.unlines (l : takeWhile continues (take 12 rest)))
    _
        | any blamesPackage ls -> Just ("", T.unlines (filter blamesPackage ls))
        | otherwise -> Nothing
  where
    ls = T.lines buildLog
    blamesPackage l = "sabela-components" `T.isInfixOf` l && "ailed to build" `T.isInfixOf` l
    isComponentError l = case T.breakOn "Components/" l of
        (_, rest)
            | T.null rest -> False
            | otherwise ->
                let (path, after) = T.breakOn ".hs:" rest
                 in not (T.null after)
                        && T.any isDigit (T.take 4 (T.drop 4 after))
                        && "error" `T.isInfixOf` after
                        && not (T.any (== ' ') path)
    moduleOf l =
        let rest = snd (T.breakOn "Components/" l)
         in T.replace "/" "." (fst (T.breakOn ".hs:" rest))
    continues l = T.null (T.strip l) || T.isPrefixOf " " l || T.isPrefixOf "\t" l

-- | What the component sources say, taken together: the same text, the same build.
fingerprintOf :: [(FilePath, Text)] -> Text
fingerprintOf files = T.concat [T.pack p <> "\0" <> src <> "\0" | (p, src) <- files]

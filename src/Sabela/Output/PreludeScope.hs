{-# LANGUAGE OverloadedStrings #-}

{- | When the display prelude has to go back into a kernel. It is ordinary
interactive code, so it lasts until something takes it out of scope:
a fresh process, a @:load@ (which drops every interactive binding), a cell
that runs a GHCi command reshaping the scope itself, or a cell that shadows a
name the harness relies on (@exportBridge@, @display@, a @_sabela@ helper).
Everything else leaves it standing, so it is injected once per such epoch
rather than before every cell.
-}
module Sabela.Output.PreludeScope (
    disturbsPreludeScope,
    preludeNames,
) where

import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Sabela.Output (displayPrelude)
import Sabela.Output.Optional (OptionalDisplay (..), optionalDisplays)
import Sabela.Parse (cellNames)

{- | Whether running this cell source could take the prelude out of scope,
so the next cell must put it back first. GHCi accepts any unambiguous prefix
of a command, so a command word counts when it is a prefix of one of the
scope-resetting commands; erring towards a re-injection only costs time.
-}
disturbsPreludeScope :: Text -> Bool
disturbsPreludeScope src =
    any resets (T.lines src) || any shadowsHarness (fst (cellNames src))
  where
    resets line = case T.words (T.stripStart line) of
        (w : _)
            | Just cmd <- T.stripPrefix ":" w
            , not (T.null cmd) ->
                any (cmd `T.isPrefixOf`) scopeCommands
        _ -> False
    shadowsHarness name =
        name `S.member` preludeNames || "_sabela" `T.isPrefixOf` name

scopeCommands :: [Text]
scopeCommands = ["load", "module", "reload", "add", "script", "unadd"]

{- | Every name the prelude and its optional display blocks define. A cell
redefining one shadows the harness's copy until the prelude runs again.
-}
preludeNames :: Set Text
preludeNames =
    S.unions (map (fst . cellNames) (displayPrelude : map odDefs optionalDisplays))

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

{- | The AnyWidget AFM runtime and form controller, embedded so every
AnyWidget carries its own self-contained host with nothing to fetch.
-}
module Sabela.Output.AnyWidget (anyWidgetDefs, sabelaAnyWidgetJs) where

import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Sabela.Output.Fence (runtimeJsExpr)

sabelaAnyWidgetJs :: Text
sabelaAnyWidgetJs =
    TE.decodeUtf8
        $(makeRelativeToProject "static/src/widgets/sabela-anywidget.js" >>= embedFile)
{-# NOINLINE sabelaAnyWidgetJs #-}

-- | Prelude binding splicing the fenced AnyWidget runtime string.
anyWidgetDefs :: Text
anyWidgetDefs =
    T.unlines
        [ "_sabelaAnyWidgetJs :: SabelaBase.String"
        , "_sabelaAnyWidgetJs = " <> runtimeJsExpr "anywidget" sabelaAnyWidgetJs
        ]
{-# NOINLINE anyWidgetDefs #-}

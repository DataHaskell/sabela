{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

{- | The table view's runtime: the JavaScript a rendered table carries with
it, so an exported notebook or a shared page shows the same grid the editor
does with nothing to fetch.
-}
module Sabela.Output.Grid (gridDefs, gridWidgetJs) where

import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Sabela.Output.Fence (runtimeJsExpr)

gridModelJs :: Text
gridModelJs =
    TE.decodeUtf8
        $(makeRelativeToProject "static/src/widgets/grid-model.js" >>= embedFile)

gridEditModelJs :: Text
gridEditModelJs =
    TE.decodeUtf8
        $(makeRelativeToProject "static/src/widgets/grid-edit-model.js" >>= embedFile)

gridViewJs :: Text
gridViewJs =
    TE.decodeUtf8
        $(makeRelativeToProject "static/src/widgets/grid-view.js" >>= embedFile)

gridQueryJs :: Text
gridQueryJs =
    TE.decodeUtf8
        $(makeRelativeToProject "static/src/widgets/grid-query.js" >>= embedFile)

gridDrawerJs :: Text
gridDrawerJs =
    TE.decodeUtf8
        $(makeRelativeToProject "static/src/widgets/grid-drawer.js" >>= embedFile)

gridEditJs :: Text
gridEditJs =
    TE.decodeUtf8
        $(makeRelativeToProject "static/src/widgets/grid-edit.js" >>= embedFile)

gridPagerJs :: Text
gridPagerJs =
    TE.decodeUtf8
        $(makeRelativeToProject "static/src/widgets/grid-pager.js" >>= embedFile)

gridExploreJs :: Text
gridExploreJs =
    TE.decodeUtf8
        $(makeRelativeToProject "static/src/widgets/grid-explore.js" >>= embedFile)

gridBodyJs :: Text
gridBodyJs =
    TE.decodeUtf8
        $(makeRelativeToProject "static/src/widgets/grid-body.js" >>= embedFile)

{- | The runtime in dependency order: typing and statistics, pure edit model,
chrome, expression box, row drawer, inline editor, pager, then the body.
-}
gridWidgetJs :: Text
gridWidgetJs =
    T.intercalate
        "\n"
        [ gridModelJs
        , gridEditModelJs
        , gridViewJs
        , gridQueryJs
        , gridDrawerJs
        , gridEditJs
        , gridPagerJs
        , gridExploreJs
        , gridBodyJs
        ]
{-# NOINLINE gridWidgetJs #-}

{- | The runtime as a binding the injected prelude can splice into the markup
it prints.
-}
gridDefs :: Text
gridDefs =
    T.unlines
        [ "_sabelaGridJs :: SabelaBase.String"
        , "_sabelaGridJs = " <> runtimeJsExpr "grid" gridWidgetJs
        ]
{-# NOINLINE gridDefs #-}

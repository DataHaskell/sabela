{- | Declarative Haskell widget builders returning FRP 'Event' streams,
together with ready-made presets in "Sabela.Notebook.Widget.Presets".
-}
module Sabela.Notebook.Widget (
    module Sabela.Notebook.Widget.Controls,
    module Sabela.Notebook.Widget.DataEditor,
    module Sabela.Notebook.Widget.Presets,
    module Sabela.Notebook.Widget.Scatter,
    module Sabela.Notebook.Widget.Standard,
    WidgetBuilder,
    WidgetStore,
    ControlSlot,
    InteractionLog,
    renderWidget,
    valueOf,
    describeWidgetBuilder,
    slotsOf,
) where

import Sabela.Notebook.Widget.Builder (ControlSlot, InteractionLog, WidgetBuilder)
import Sabela.Notebook.Widget.Controls
import Sabela.Notebook.Widget.DataEditor
import Sabela.Notebook.Widget.Presets
import Sabela.Notebook.Widget.Scatter
import Sabela.Notebook.Widget.Standard
import Sabela.Notebook.Widget.Renderer (
    WidgetStore,
    describeWidgetBuilder,
    evaluateWidgetBuilder,
    slotsOf,
    valueOf,
 )
import Sabela.Notebook.Widget.Runtime (runtimeCss, runtimeJs)

{- | Renders a 'WidgetBuilder' to HTML and evaluates its current Haskell value.
Matches Sabela's @htmlWidget@ signature: widget name, cell id, and store.
-}
renderWidget :: WidgetBuilder a -> String -> String -> WidgetStore -> (String, a)
renderWidget program name cell store = (markup, value)
  where
    (body, value) = evaluateWidgetBuilder name store program
    elId = "sbw_" ++ cell ++ "_" ++ name
    markup =
        concat
            [ "<style>"
            , runtimeCss
            , "</style><div id='"
            , elId
            , "' class='sbw'>"
            , body
            , "</div><script>"
            , runtimeJs
            , "sabelaUi({cid:"
            , cell
            , ",root:'"
            , elId
            , "'});"
            , "</script>"
            ]

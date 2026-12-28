{- | Compiled AnyWidget builder for interactive lasso-selectable scatter plots.

Replaces hand-rolled JSON string assembly with typed 'AnyWidgetBuilder' props
and in-place selection synchronization.
-}
module Sabela.Notebook.Widget.Scatter (
    ScatterConfig (..),
    defaultScatterConfig,
    scatterBuilder,
) where

import Sabela.Notebook.AnyWidget (
    AnyWidgetBuilder,
    anyWidgetBuilder,
    withProps,
 )
import Sabela.Notebook.Markup.JsVal (Js (..), ToJsVal (..))

-- | Visual and axis configuration for 'scatterBuilder'.
data ScatterConfig = ScatterConfig
    { scWidth :: Int
    , scHeight :: Int
    , scColor :: String
    , scAlpha :: Double
    , scRadius :: Double
    , scSelColor :: String
    , scTitle :: String
    , scXLabel :: String
    , scYLabel :: String
    , scXBounds :: Maybe (Double, Double)
    , scYBounds :: Maybe (Double, Double)
    , scColorBy :: [Double]
    , scEqualAspect :: Bool
    }
    deriving (Eq, Show)

-- | Default scatter plot styling and auto-fitted bounds.
defaultScatterConfig :: ScatterConfig
defaultScatterConfig =
    ScatterConfig
        { scWidth = 560
        , scHeight = 360
        , scColor = "#509ee3"
        , scAlpha = 0.65
        , scRadius = 3
        , scSelColor = "#ed6e6e"
        , scTitle = ""
        , scXLabel = ""
        , scYLabel = ""
        , scXBounds = Nothing
        , scYBounds = Nothing
        , scColorBy = []
        , scEqualAspect = False
        }

-- | Builds an interactive scatter plot returning selected point indices.
scatterBuilder ::
    String ->
    ScatterConfig ->
    [(Double, Double)] ->
    AnyWidgetBuilder [Int]
scatterBuilder name cfg pts =
    anyWidgetBuilder name ([] :: [Int]) scatterEsm
        `withProps` [ ("pts", toJsVal pts)
                    , ("cval", toJsVal (scColorBy cfg))
                    , ("w", toJsVal (scWidth cfg))
                    , ("h", toJsVal (scHeight cfg))
                    , ("r", toJsVal (scRadius cfg))
                    , ("alpha", toJsVal (scAlpha cfg))
                    , ("color", toJsVal (scColor cfg))
                    , ("selColor", toJsVal (scSelColor cfg))
                    , ("title", toJsVal (scTitle cfg))
                    , ("xlab", toJsVal (scXLabel cfg))
                    , ("ylab", toJsVal (scYLabel cfg))
                    , ("xb", toJsVal (scXBounds cfg))
                    , ("yb", toJsVal (scYBounds cfg))
                    , ("eq", toJsVal (scEqualAspect cfg))
                    ]

scatterEsm :: Js
scatterEsm =
    Js $
        unlines
            [ "export default {"
            , "  render({ model, el }) {"
            , "    if (typeof window.sabelaScatterMountAnyWidget === 'function') {"
            , "      return window.sabelaScatterMountAnyWidget(el, model);"
            , "    }"
            , "    el.textContent = 'Scatter runtime unavailable';"
            , "  }"
            , "};"
            ]

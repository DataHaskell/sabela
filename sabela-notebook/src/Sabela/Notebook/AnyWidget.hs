{- | Composable AnyWidget builder for Sabela notebooks.

Author custom interactive widgets with compile-time checked @[js|...|]@ and
@[css|...|]@ following the AnyWidget Front-end Module (AFM) specification:
@export default { initialize({ model }), render({ model, el }) }@.
-}
module Sabela.Notebook.AnyWidget (
    AnyWidgetBuilder (..),
    WidgetCodec (..),
    FromJsonVal (..),
    anyWidgetBuilder,
    withStyle,
    withProps,
    withPropsOf,
    renderAnyWidgetBuilder,
    decodeAnyWidgetValue,
) where

import Data.Maybe (fromMaybe)
import Sabela.Notebook.AnyWidget.Codec (
    FromJsonVal (..),
    WidgetCodec (..),
    decodeWidgetModel,
    encodeWidgetModel,
 )
import Sabela.Notebook.Markup (
    Css (..),
    Js (..),
    JsVal (..),
    escapeHtmlAttr,
    escapeScriptBody,
    escapeStyleBody,
    jsObj,
    toJsVal,
 )

-- | Declarative specification for an AnyWidget-compatible interactive widget.
data AnyWidgetBuilder a = AnyWidgetBuilder
    { awbName :: String
    , awbInitial :: a
    , awbEsm :: Js
    , awbCss :: Css
    , awbProps :: [(String, JsVal)]
    }
    deriving (Eq, Show)

-- | Creates an 'AnyWidgetBuilder' with a slot name, initial value, and ESM module.
anyWidgetBuilder :: (WidgetCodec a) => String -> a -> Js -> AnyWidgetBuilder a
anyWidgetBuilder name initial esm =
    AnyWidgetBuilder
        { awbName = name
        , awbInitial = initial
        , awbEsm = esm
        , awbCss = mempty
        , awbProps = []
        }

-- | Attaches CSS styles (from @[css|...|]@) to an 'AnyWidgetBuilder'.
withStyle :: AnyWidgetBuilder a -> Css -> AnyWidgetBuilder a
withStyle b style = b{awbCss = awbCss b <> style}

{- | Attaches read-only props accessible via @model.get(key)@ in JS without
echoing them back on @model.save_changes()@.
-}
withProps :: AnyWidgetBuilder a -> [(String, JsVal)] -> AnyWidgetBuilder a
withProps b props = b{awbProps = awbProps b ++ props}

-- | Attaches all traits of a 'WidgetCodec' value as read-only props.
withPropsOf :: (WidgetCodec p) => AnyWidgetBuilder a -> p -> AnyWidgetBuilder a
withPropsOf b p = withProps b (encodeWidgetTraits p)

-- | Decodes the current widget value from a cell's widget store.
decodeAnyWidgetValue :: (WidgetCodec a) => AnyWidgetBuilder a -> [(String, String)] -> a
decodeAnyWidgetValue b slots =
    fromMaybe (awbInitial b) (lookup (awbName b) slots >>= decodeWidgetModel)

{- | Renders an 'AnyWidgetBuilder' into self-contained HTML given the embedded
AnyWidget host runtime script, cell id, and current widget store.
-}
renderAnyWidgetBuilder ::
    (WidgetCodec a) =>
    String ->
    AnyWidgetBuilder a ->
    String ->
    String ->
    [(String, String)] ->
    (String, a)
renderAnyWidgetBuilder runtimeJs b name cell slots = (markup, current)
  where
    slotName = if null name then awbName b else name
    current = decodeAnyWidgetValue b{awbName = slotName} slots
    elId = "saw_" ++ cell ++ "_" ++ slotName
    stateJson = escapeScriptBody (unJsVal (encodeWidgetModel current))
    propsJson = escapeScriptBody (unJsVal (jsObj (awbProps b)))
    esmJson = escapeScriptBody (unJsVal (toJsVal (unJs (awbEsm b))))
    styleBlock =
        if null (unCss (awbCss b))
            then ""
            else "<style class=\"sabela-aw-css\">" ++ escapeStyleBody (unCss (awbCss b)) ++ "</style>"
    markup =
        concat
            [ "<div id=\""
            , escapeHtmlAttr elId
            , "\" class=\"sabela-anywidget\" data-aw-name=\""
            , escapeHtmlAttr slotName
            , "\" data-aw-cid=\""
            , escapeHtmlAttr cell
            , "\">"
            , styleBlock
            , "<div class=\"sabela-aw-el\"></div>"
            , "<script type=\"application/json\" class=\"sabela-aw-state\">"
            , stateJson
            , "</script>"
            , "<script type=\"application/json\" class=\"sabela-aw-props\">"
            , propsJson
            , "</script>"
            , "<script type=\"application/json\" class=\"sabela-aw-esm\">"
            , esmJson
            , "</script>"
            , "</div><script>"
            , runtimeJs
            , "\nsabelaAnyWidgetMountAll();</script>"
            ]

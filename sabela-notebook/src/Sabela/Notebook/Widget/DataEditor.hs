{- | Compiled AnyWidget builder and patch applier for editable tables and
DataFrames. Replaces hand-rolled prelude JSON parsing with typed
'WidgetCodec' synchronization over @sabela-anywidget.js@.
-}
module Sabela.Notebook.Widget.DataEditor (
    GridOp (..),
    GridPatch (..),
    applyGridOps,
    dataEditorBuilder,
) where

import Data.Maybe (catMaybes)
import Sabela.Notebook.AnyWidget (
    AnyWidgetBuilder,
    FromJsonVal (..),
    WidgetCodec (..),
    anyWidgetBuilder,
    withProps,
 )
import Sabela.Notebook.Markup.JsVal (Js (..), ToJsVal (..), jsObj)
import Sabela.Notebook.Markup.Json (JsonVal (..))

-- | One atomic row or cell mutation emitted by the interactive table editor.
data GridOp
    = SetCell Int Int String
    | AddRow [String]
    | DupRow Int
    | DelRow Int
    deriving (Eq, Show)

-- | Ordered list of edits synchronized as the AnyWidget model's @ops@ trait.
newtype GridPatch = GridPatch {gpOps :: [GridOp]}
    deriving (Eq, Show)

instance ToJsVal GridOp where
    toJsVal (SetCell r c v) =
        jsObj [("op", toJsVal "set"), ("row", toJsVal r), ("col", toJsVal c), ("val", toJsVal v)]
    toJsVal (AddRow vs) =
        jsObj [("op", toJsVal "add"), ("values", toJsVal vs)]
    toJsVal (DupRow r) =
        jsObj [("op", toJsVal "dup"), ("row", toJsVal r)]
    toJsVal (DelRow r) =
        jsObj [("op", toJsVal "del"), ("row", toJsVal r)]

instance FromJsonVal GridOp where
    fromJsonVal (JObj kvs) = case lookup "op" kvs of
        Just (JStr "set") ->
            SetCell
                <$> (lookup "row" kvs >>= fromJsonVal)
                <*> (lookup "col" kvs >>= fromJsonVal)
                <*> (lookup "val" kvs >>= fromJsonVal)
        Just (JStr "add") -> case lookup "values" kvs of
            Just (JArr vs) -> Just (AddRow (map jsonToCell vs))
            _ -> Just (AddRow [])
        Just (JStr "dup") -> DupRow <$> (lookup "row" kvs >>= fromJsonVal)
        Just (JStr "del") -> DelRow <$> (lookup "row" kvs >>= fromJsonVal)
        _ -> Nothing
    fromJsonVal _ = Nothing

jsonToCell :: JsonVal -> String
jsonToCell (JStr s) = s
jsonToCell (JInt n) = show n
jsonToCell (JNum d) = show d
jsonToCell (JBool True) = "True"
jsonToCell (JBool False) = "False"
jsonToCell _ = ""

instance WidgetCodec GridPatch where
    encodeWidgetTraits (GridPatch ops) = [("ops", toJsVal ops)]
    decodeWidgetTraits kvs = case lookup "ops" kvs of
        Just (JArr xs) -> Just (GridPatch (catMaybes (map fromJsonVal xs)))
        _ -> Just (GridPatch [])

-- | Replays grid edit operations onto base string rows in order.
applyGridOps :: Int -> [[String]] -> [GridOp] -> [[String]]
applyGridOps nCols base = foldl (step nCols) (map (fit nCols) base)
  where
    fit k r = take k (r ++ replicate k "")
    step k rs (SetCell r c v)
        | r < 0 || c < 0 || c >= k = rs
        | otherwise = case splitAt r rs of
            (pre, row : post) -> case splitAt c row of
                (l, _ : r') -> pre ++ ((l ++ (v : r')) : post)
                _ -> rs
            _ -> rs
    step k rs (AddRow vs) = rs ++ [fit k vs]
    step _ rs (DupRow r)
        | r < 0 = rs
        | otherwise = case splitAt r rs of
            (pre, row : post) -> pre ++ (row : row : post)
            _ -> rs
    step _ rs (DelRow r)
        | r < 0 = rs
        | otherwise = case splitAt r rs of
            (pre, _ : post) -> pre ++ post
            _ -> rs

{- | Builds an 'AnyWidgetBuilder' for an editable table carrying columns,
optional Haskell types, initial display rows, and total row count as props.
-}
dataEditorBuilder ::
    String ->
    [String] ->
    [String] ->
    [[String]] ->
    Int ->
    AnyWidgetBuilder GridPatch
dataEditorBuilder name cols tys rows total =
    anyWidgetBuilder name (GridPatch []) dataEditorEsm
        `withProps` [ ("cols", toJsVal cols)
                    , ("types", toJsVal tys)
                    , ("rows", toJsVal rows)
                    , ("total", toJsVal total)
                    ]

dataEditorEsm :: Js
dataEditorEsm =
    Js $
        unlines
            [ "export default {"
            , "  render({ model, el }) {"
            , "    if (typeof window.sabelaGridMountAnyWidget === 'function') {"
            , "      return window.sabelaGridMountAnyWidget(el, model);"
            , "    }"
            , "    el.textContent = 'Grid runtime unavailable';"
            , "  }"
            , "};"
            ]

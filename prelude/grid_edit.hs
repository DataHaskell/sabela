{- | Editable table widget support: parses the JSON edit op-log emitted by
the grid UI, applies cell/row mutations cleanly, and exposes 'editTable' for
any tabular data without external dependencies.
-}
data SabelaGridOp
    = SabelaGridOpSet SabelaBase.Int SabelaBase.Int SabelaBase.String
    | SabelaGridOpAdd [SabelaBase.String]
    | SabelaGridOpDup SabelaBase.Int
    | SabelaGridOpDel SabelaBase.Int

data SabelaGridJson
    = SGJStr SabelaBase.String
    | SGJInt SabelaBase.Int
    | SGJArr [SabelaGridJson]
    | SGJObj [(SabelaBase.String, SabelaGridJson)]
    | SGJOther

-- | Escapes a string for safe embedding inside a double-quoted HTML attribute.
_sabelaHtmlAttr :: SabelaBase.String -> SabelaBase.String
_sabelaHtmlAttr = SabelaBase.concatMap esc
  where
    esc '&' = "&amp;"
    esc '"' = "&quot;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc c = [c]

{- | Renders an editable grid carrying its widget name and current op-log JSON
so edits survive reactive cell re-runs with dirty highlights and undo intact.
-}
_sabelaEditableTableHtml ::
    SabelaBase.String ->
    SabelaBase.String ->
    [SabelaBase.String] ->
    [SabelaBase.String] ->
    [[SabelaBase.String]] ->
    SabelaBase.Int ->
    SabelaBase.String
_sabelaEditableTableHtml widgetName opsJson hs tys rs total =
    SabelaBase.concat
        [ "<div class=\"sabela-grid\" data-edit-widget=\""
        , _sabelaHtmlAttr widgetName
        , "\" data-edit-ops=\""
        , _sabelaHtmlAttr opsJson
        , "\">"
        , "<script type=\"application/json\" class=\"sabela-grid-data\">"
        , _sabelaGridJson hs tys rs total
        , "</script></div><script>"
        , _sabelaGridJs
        , "\nsabelaGridMountAll();</script>"
        ]

-- | Editable table widget for plain headers and string rows.
editTable ::
    SabelaBase.String ->
    [SabelaBase.String] ->
    [[SabelaBase.String]] ->
    Widget [[SabelaBase.String]]
editTable name hs rows =
    Widget
        { widgetValue =
            widgetGet name SabelaBase.>>= \mOps ->
                let ops = SabelaBase.maybe [] _sabelaParseGridOps mOps
                 in SabelaBase.pure
                        ( if SabelaBase.null ops
                            then rows
                            else _sabelaApplyGridOps (SabelaBase.length hs) rows ops
                        )
        , widgetHtml =
            widgetGet name SabelaBase.>>= \mOps ->
                SabelaBase.pure
                    ( _sabelaEditableTableHtml
                        name
                        (SabelaBase.fromMaybe "" mOps)
                        hs
                        []
                        (SabelaBase.take _sabelaRowCap rows)
                        (SabelaBase.length rows)
                    )
        , widgetSlots = [name]
        }

-- | Parses a JSON op-log payload (@{"ops":[...]}@) into grid edit operations.
_sabelaParseGridOps :: SabelaBase.String -> [SabelaGridOp]
_sabelaParseGridOps s = case _sgParseVal (_sgSkipWs s) of
    SabelaBase.Just (SGJObj kvs, _) -> case SabelaBase.lookup "ops" kvs of
        SabelaBase.Just (SGJArr xs) -> SabelaBase.catMaybes (SabelaBase.map _sgDecodeOp xs)
        _ -> []
    SabelaBase.Just (SGJArr xs, _) -> SabelaBase.catMaybes (SabelaBase.map _sgDecodeOp xs)
    _ -> []

_sgDecodeOp :: SabelaGridJson -> SabelaBase.Maybe SabelaGridOp
_sgDecodeOp (SGJObj kvs) = case SabelaBase.lookup "op" kvs of
    SabelaBase.Just (SGJStr "set") ->
        case (SabelaBase.lookup "row" kvs, SabelaBase.lookup "col" kvs, SabelaBase.lookup "val" kvs) of
            (SabelaBase.Just (SGJInt r), SabelaBase.Just (SGJInt c), SabelaBase.Just (SGJStr v)) ->
                SabelaBase.Just (SabelaGridOpSet r c v)
            _ -> SabelaBase.Nothing
    SabelaBase.Just (SGJStr "add") -> case SabelaBase.lookup "values" kvs of
        SabelaBase.Just (SGJArr vs) -> SabelaBase.Just (SabelaGridOpAdd (SabelaBase.map _sgToStr vs))
        _ -> SabelaBase.Just (SabelaGridOpAdd [])
    SabelaBase.Just (SGJStr "dup") -> case SabelaBase.lookup "row" kvs of
        SabelaBase.Just (SGJInt r) -> SabelaBase.Just (SabelaGridOpDup r)
        _ -> SabelaBase.Nothing
    SabelaBase.Just (SGJStr "del") -> case SabelaBase.lookup "row" kvs of
        SabelaBase.Just (SGJInt r) -> SabelaBase.Just (SabelaGridOpDel r)
        _ -> SabelaBase.Nothing
    _ -> SabelaBase.Nothing
_sgDecodeOp _ = SabelaBase.Nothing

_sgToStr :: SabelaGridJson -> SabelaBase.String
_sgToStr (SGJStr s) = s
_sgToStr (SGJInt n) = SabelaBase.show n
_sgToStr _ = ""

-- | Replays grid edit ops on string rows, matching JS sabelaGridApplyOps.
_sabelaApplyGridOps ::
    SabelaBase.Int ->
    [[SabelaBase.String]] ->
    [SabelaGridOp] ->
    [[SabelaBase.String]]
_sabelaApplyGridOps nCols base ops =
    SabelaBase.foldl (step nCols) (SabelaBase.map (fit nCols) base) ops
  where
    fit k r = SabelaBase.take k (r SabelaBase.++ SabelaBase.replicate k "")
    step k rs (SabelaGridOpSet r c v)
        | r SabelaBase.< 0 SabelaBase.|| c SabelaBase.< 0 SabelaBase.|| c SabelaBase.>= k = rs
        | SabelaBase.otherwise =
            case SabelaBase.splitAt r rs of
                (pre, row : post) ->
                    case SabelaBase.splitAt c row of
                        (l, _ : r') -> pre SabelaBase.++ ((l SabelaBase.++ (v : r')) : post)
                        _ -> rs
                _ -> rs
    step k rs (SabelaGridOpAdd vs) = rs SabelaBase.++ [fit k vs]
    step _ rs (SabelaGridOpDup r)
        | r SabelaBase.< 0 = rs
        | SabelaBase.otherwise =
            case SabelaBase.splitAt r rs of
                (pre, row : post) -> pre SabelaBase.++ (row : row : post)
                _ -> rs
    step _ rs (SabelaGridOpDel r)
        | r SabelaBase.< 0 = rs
        | SabelaBase.otherwise =
            case SabelaBase.splitAt r rs of
                (pre, _ : post) -> pre SabelaBase.++ post
                _ -> rs

_sgSkipWs :: SabelaBase.String -> SabelaBase.String
_sgSkipWs = SabelaBase.dropWhile SabelaBase.isSpace

_sgParseVal :: SabelaBase.String -> SabelaBase.Maybe (SabelaGridJson, SabelaBase.String)
_sgParseVal s = case _sgSkipWs s of
    ('"' : rest) -> SabelaBase.fmap (\(t, r) -> (SGJStr t, r)) (_sgParseStr rest)
    ('[' : rest) -> _sgParseArr (_sgSkipWs rest) []
    ('{' : rest) -> _sgParseObj (_sgSkipWs rest) []
    ('t' : 'r' : 'u' : 'e' : rest) -> SabelaBase.Just (SGJOther, rest)
    ('f' : 'a' : 'l' : 's' : 'e' : rest) -> SabelaBase.Just (SGJOther, rest)
    ('n' : 'u' : 'l' : 'l' : rest) -> SabelaBase.Just (SGJOther, rest)
    xs@(c : _)
        | c SabelaBase.== '-' SabelaBase.|| SabelaBase.isDigit c -> _sgParseNum xs
    _ -> SabelaBase.Nothing

_sgParseStr :: SabelaBase.String -> SabelaBase.Maybe (SabelaBase.String, SabelaBase.String)
_sgParseStr = go []
  where
    go acc ('"' : r) = SabelaBase.Just (SabelaBase.reverse acc, r)
    go acc ('\\' : c : r) = case c of
        '"' -> go ('"' : acc) r
        '\\' -> go ('\\' : acc) r
        '/' -> go ('/' : acc) r
        'n' -> go ('\n' : acc) r
        'r' -> go ('\r' : acc) r
        't' -> go ('\t' : acc) r
        'b' -> go ('\b' : acc) r
        'f' -> go ('\f' : acc) r
        'u' -> case r of
            (a : b : x : d : r')
                | SabelaBase.all SabelaBase.isHexDigit [a, b, x, d] ->
                    let code =
                            SabelaBase.foldl
                                (\n ch -> n SabelaBase.* 16 SabelaBase.+ SabelaBase.digitToInt ch)
                                0
                                [a, b, x, d]
                     in go (SabelaBase.chr code : acc) r'
            _ -> SabelaBase.Nothing
        _ -> go (c : acc) r
    go acc (c : r) = go (c : acc) r
    go _ [] = SabelaBase.Nothing

_sgParseNum :: SabelaBase.String -> SabelaBase.Maybe (SabelaGridJson, SabelaBase.String)
_sgParseNum xs =
    let (tok, rest) =
            SabelaBase.span
                (\c -> SabelaBase.isDigit c SabelaBase.|| c `SabelaBase.elem` ("-+.eE" :: SabelaBase.String))
                xs
     in case SabelaBase.reads tok of
            [(n, "")] -> SabelaBase.Just (SGJInt n, rest)
            _ -> SabelaBase.Just (SGJOther, rest)

_sgParseArr :: SabelaBase.String -> [SabelaGridJson] -> SabelaBase.Maybe (SabelaGridJson, SabelaBase.String)
_sgParseArr (']' : r) acc = SabelaBase.Just (SGJArr (SabelaBase.reverse acc), r)
_sgParseArr s acc =
    _sgParseVal s SabelaBase.>>= \(v, r) ->
        case _sgSkipWs r of
            (',' : r') -> _sgParseArr (_sgSkipWs r') (v : acc)
            (']' : r') -> SabelaBase.Just (SGJArr (SabelaBase.reverse (v : acc)), r')
            _ -> SabelaBase.Nothing

_sgParseObj ::
    SabelaBase.String ->
    [(SabelaBase.String, SabelaGridJson)] ->
    SabelaBase.Maybe (SabelaGridJson, SabelaBase.String)
_sgParseObj ('}' : r) acc = SabelaBase.Just (SGJObj (SabelaBase.reverse acc), r)
_sgParseObj ('"' : s) acc =
    _sgParseStr s SabelaBase.>>= \(k, r1) ->
        case _sgSkipWs r1 of
            (':' : r2) ->
                _sgParseVal r2 SabelaBase.>>= \(v, r3) ->
                    case _sgSkipWs r3 of
                        (',' : r4) -> _sgParseObj (_sgSkipWs r4) ((k, v) : acc)
                        ('}' : r4) -> SabelaBase.Just (SGJObj (SabelaBase.reverse ((k, v) : acc)), r4)
                        _ -> SabelaBase.Nothing
            _ -> SabelaBase.Nothing
_sgParseObj _ _ = SabelaBase.Nothing

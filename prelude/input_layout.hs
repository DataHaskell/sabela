{- | Composable layout and form-batching combinators for 'Widget' values.

Because 'Widget' carries composable HTML ('widgetHtml'), these combinators wrap
heterogeneous 'Applicative' groups of controls into a single themed layout.
-}
_sabelaLayoutCss :: SabelaBase.String
_sabelaLayoutCss =
    "<style>"
        SabelaBase.++ ".sw-hstack{display:flex;flex-wrap:wrap;align-items:center;gap:14px}"
        SabelaBase.++ ".sw-vstack{display:flex;flex-direction:column;gap:12px}"
        SabelaBase.++ ".sw-labeled{display:inline-flex;align-items:center;gap:10px;font-size:13px;"
        SabelaBase.++ "font-family:var(--sabela-font-sans,'Lato',-apple-system,BlinkMacSystemFont,system-ui,sans-serif);"
        SabelaBase.++ "color:var(--sabela-fg-bright,#4c5773)}"
        SabelaBase.++ ".sw-label{color:var(--sabela-fg,#696e7b);font-weight:700;font-size:12.5px;white-space:nowrap}"
        SabelaBase.++ ".sw-panel{border:1px solid var(--sabela-border,#eeecec);border-radius:8px;"
        SabelaBase.++ "padding:14px 16px;margin:4px 0;background:var(--sabela-raised,#ffffff);"
        SabelaBase.++ "box-shadow:var(--sabela-shadow,0 1px 3px rgba(76,87,115,0.09))}"
        SabelaBase.++ ".sw-panel>legend{padding:0 8px;font-size:12px;font-weight:700;"
        SabelaBase.++ "color:var(--sabela-fg-bright,#4c5773);letter-spacing:0.01em}"
        SabelaBase.++ ".sw-form-bar{display:flex;align-items:center;gap:12px;margin-top:14px;"
        SabelaBase.++ "padding-top:12px;border-top:1px solid var(--sabela-border,#eeecec)}"
        SabelaBase.++ ".sw-submit{padding:7px 16px;border:1px solid var(--sabela-accent,#509ee3);"
        SabelaBase.++ "border-radius:6px;background:var(--sabela-accent,#509ee3);color:#ffffff;"
        SabelaBase.++ "font:inherit;font-size:13px;font-weight:700;cursor:pointer;transition:background .15s,border-color .15s}"
        SabelaBase.++ ".sw-submit:hover{background:var(--sabela-accent-soft,#2d86d4);"
        SabelaBase.++ "border-color:var(--sabela-accent-soft,#2d86d4);color:#ffffff}"
        SabelaBase.++ ".sw-form-dirty{display:none;font-size:12px;font-weight:700;"
        SabelaBase.++ "color:var(--sabela-accent,#509ee3);background:var(--sabela-accent-dim,#eef6fc);"
        SabelaBase.++ "padding:3px 9px;border-radius:999px}"
        SabelaBase.++ ".sw-grid{display:grid;gap:14px;align-items:center}"
        SabelaBase.++ ".sw-collapse{border:1px solid var(--sabela-border,#eeecec);border-radius:8px;"
        SabelaBase.++ "padding:10px 14px;background:var(--sabela-raised,#ffffff);"
        SabelaBase.++ "box-shadow:var(--sabela-shadow,0 1px 3px rgba(76,87,115,0.09))}"
        SabelaBase.++ ".sw-collapse>summary{cursor:pointer;font-size:13px;font-weight:700;"
        SabelaBase.++ "color:var(--sabela-fg-bright,#4c5773);user-select:none}"
        SabelaBase.++ ".sw-collapse-body{margin-top:12px;padding-top:10px;"
        SabelaBase.++ "border-top:1px solid var(--sabela-border,#eeecec)}"
        SabelaBase.++ ".sw-tabs{border:1px solid var(--sabela-border,#eeecec);border-radius:8px;"
        SabelaBase.++ "background:var(--sabela-raised,#ffffff);overflow:hidden;"
        SabelaBase.++ "box-shadow:var(--sabela-shadow,0 1px 3px rgba(76,87,115,0.09))}"
        SabelaBase.++ ".sw-tab-bar{display:flex;gap:4px;border-bottom:1px solid var(--sabela-border,#eeecec);"
        SabelaBase.++ "background:var(--sabela-surface,#f4f7f9);padding:4px 10px 0;flex-wrap:wrap}"
        SabelaBase.++ ".sw-tab-btn{background:transparent;border:none;border-bottom:2px solid transparent;"
        SabelaBase.++ "border-radius:0;color:var(--sabela-fg,#696e7b);padding:8px 12px;cursor:pointer;"
        SabelaBase.++ "font:inherit;font-size:13px;font-weight:700}"
        SabelaBase.++ ".sw-tab-btn:hover{color:var(--sabela-accent,#509ee3);background:transparent}"
        SabelaBase.++ ".sw-tab-btn.active{color:var(--sabela-accent,#509ee3);"
        SabelaBase.++ "border-bottom-color:var(--sabela-accent,#509ee3)}"
        SabelaBase.++ ".sw-tab-pane{padding:14px 16px}"
        SabelaBase.++ ".sw-tab-pane[hidden]{display:none}"
        SabelaBase.++ ".sw-heading{margin:2px 0;font-size:15px;font-weight:700;color:var(--sabela-fg-bright,#4c5773)}"
        SabelaBase.++ ".sw-caption{margin:0 0 2px;font-size:12.5px;color:var(--sabela-dim,#949aab);line-height:1.45}"
        SabelaBase.++ ".sw-divider{border:none;border-top:1px solid var(--sabela-border,#eeecec);margin:4px 0;width:100%}"
        SabelaBase.++ "@media(max-width:480px){.sw-grid{grid-template-columns:1fr!important}"
        SabelaBase.++ ".sw-hstack{flex-direction:column;align-items:stretch}"
        SabelaBase.++ ".sw-labeled{flex-wrap:wrap;width:100%}}"
        SabelaBase.++ "</style>"

-- | Wraps any 'Widget' with a theme-aware text label.
labeled :: SabelaBase.String -> Widget a -> Widget a
labeled lbl w =
    w
        { widgetHtml =
            widgetHtml w SabelaBase.>>= \h ->
                SabelaBase.pure
                    ( _sabelaLayoutCss
                        SabelaBase.++ "<div class=\"sw-labeled\"><span class=\"sw-label\">"
                        SabelaBase.++ _sabelaHtmlAttr lbl
                        SabelaBase.++ "</span>"
                        SabelaBase.++ h
                        SabelaBase.++ "</div>"
                    )
        }

-- | Arranges a composed 'Applicative' 'Widget' group horizontally.
hstack :: Widget a -> Widget a
hstack w =
    w
        { widgetHtml =
            widgetHtml w SabelaBase.>>= \h ->
                SabelaBase.pure (_sabelaLayoutCss SabelaBase.++ "<div class=\"sw-hstack\">" SabelaBase.++ h SabelaBase.++ "</div>")
        }

-- | Arranges a composed 'Applicative' 'Widget' group vertically.
vstack :: Widget a -> Widget a
vstack w =
    w
        { widgetHtml =
            widgetHtml w SabelaBase.>>= \h ->
                SabelaBase.pure (_sabelaLayoutCss SabelaBase.++ "<div class=\"sw-vstack\">" SabelaBase.++ h SabelaBase.++ "</div>")
        }

-- | Wraps a 'Widget' group in a titled card.
panel :: SabelaBase.String -> Widget a -> Widget a
panel title w =
    w
        { widgetHtml =
            widgetHtml w SabelaBase.>>= \h ->
                SabelaBase.pure
                    ( _sabelaLayoutCss
                        SabelaBase.++ "<fieldset class=\"sw-panel\"><legend>"
                        SabelaBase.++ _sabelaHtmlAttr title
                        SabelaBase.++ "</legend>"
                        SabelaBase.++ h
                        SabelaBase.++ "</fieldset>"
                    )
        }

-- | Stacks a homogeneous list of 'Widget' controls vertically.
widgetList :: [Widget a] -> Widget [a]
widgetList = vstack SabelaBase.. SabelaBase.sequenceA

-- | Deprecated alias for 'widgetList'.
inputList :: [Widget a] -> Widget [a]
inputList = widgetList

-- | Arranges a composed 'Applicative' 'Widget' group in an N-column CSS grid.
grid :: SabelaBase.Int -> Widget a -> Widget a
grid cols w =
    w
        { widgetHtml =
            widgetHtml w SabelaBase.>>= \h ->
                let n = if cols SabelaBase.< 1 then 1 else cols
                 in SabelaBase.pure
                        ( _sabelaLayoutCss
                            SabelaBase.++ "<div class=\"sw-grid\" style=\"grid-template-columns:repeat("
                            SabelaBase.++ SabelaBase.show n
                            SabelaBase.++ ",minmax(0,1fr))\">"
                            SabelaBase.++ h
                            SabelaBase.++ "</div>"
                        )
        }

-- | Wraps a 'Widget' group in a native collapsible section (collapsed by default).
collapsible :: SabelaBase.String -> Widget a -> Widget a
collapsible = _sabelaCollapsible SabelaBase.False

-- | Wraps a 'Widget' group in a native collapsible section (expanded by default).
collapsibleOpen :: SabelaBase.String -> Widget a -> Widget a
collapsibleOpen = _sabelaCollapsible SabelaBase.True

_sabelaCollapsible :: SabelaBase.Bool -> SabelaBase.String -> Widget a -> Widget a
_sabelaCollapsible isOpen title w =
    w
        { widgetHtml =
            widgetHtml w SabelaBase.>>= \h ->
                SabelaBase.pure
                    ( _sabelaLayoutCss
                        SabelaBase.++ "<details class=\"sw-collapse\""
                        SabelaBase.++ (if isOpen then " open" else "")
                        SabelaBase.++ "><summary>"
                        SabelaBase.++ _sabelaHtmlAttr title
                        SabelaBase.++ "</summary><div class=\"sw-collapse-body\">"
                        SabelaBase.++ h
                        SabelaBase.++ "</div></details>"
                    )
        }

-- | Marks a 'Widget' as a named tab pane inside 'tabs'.
tab :: SabelaBase.String -> Widget a -> Widget a
tab label w =
    w
        { widgetHtml =
            widgetHtml w SabelaBase.>>= \h ->
                SabelaBase.pure
                    ( "<div class=\"sw-tab-pane\" data-tab-label=\""
                        SabelaBase.++ _sabelaHtmlAttr label
                        SabelaBase.++ "\">"
                        SabelaBase.++ h
                        SabelaBase.++ "</div>"
                    )
        }

{- | Renders an 'Applicative' composition of 'tab' panes with an interactive
client-side tab bar (works in both live editor and dashboard mode).
-}
tabs :: Widget a -> Widget a
tabs w =
    w
        { widgetHtml =
            widgetHtml w SabelaBase.>>= \h ->
                SabelaBase.pure
                    ( _sabelaLayoutCss
                        SabelaBase.++ "<div class=\"sw-tabs\">"
                        SabelaBase.++ h
                        SabelaBase.++ "</div><script>"
                        SabelaBase.++ _sabelaAnyWidgetJs
                        SabelaBase.++ "\nsabelaTabsMountAll();</script>"
                    )
        }

-- | Display-only section heading composable with @(*>)@ inside layouts.
heading :: SabelaBase.String -> Widget ()
heading txt =
    Widget
        { widgetValue = SabelaBase.pure ()
        , widgetHtml =
            SabelaBase.pure
                ( _sabelaLayoutCss
                    SabelaBase.++ "<h3 class=\"sw-heading\">"
                    SabelaBase.++ _sabelaHtmlAttr txt
                    SabelaBase.++ "</h3>"
                )
        , widgetSlots = []
        }

-- | Display-only muted caption composable with @(*>)@ inside layouts.
caption :: SabelaBase.String -> Widget ()
caption txt =
    Widget
        { widgetValue = SabelaBase.pure ()
        , widgetHtml =
            SabelaBase.pure
                ( _sabelaLayoutCss
                    SabelaBase.++ "<p class=\"sw-caption\">"
                    SabelaBase.++ _sabelaHtmlAttr txt
                    SabelaBase.++ "</p>"
                )
        , widgetSlots = []
        }

-- | Display-only horizontal rule composable with @(*>)@ inside layouts.
divider :: Widget ()
divider =
    Widget
        { widgetValue = SabelaBase.pure ()
        , widgetHtml = SabelaBase.pure (_sabelaLayoutCss SabelaBase.++ "<hr class=\"sw-divider\">")
        , widgetSlots = []
        }

{- | Gates any composed 'Widget' behind a Submit button so downstream cells
only re-run once the reader submits the batch of edits.
-}
form :: SabelaBase.String -> Widget a -> Widget a
form label inner =
    Widget
        { widgetValue =
            widgetGet formSlot SabelaBase.>>= \mSnap -> case mSnap of
                SabelaBase.Nothing -> widgetValue inner
                SabelaBase.Just snapJson ->
                    _sabelaWithOverlay (_sabelaParseFlatObj snapJson) (widgetValue inner)
        , widgetHtml =
            widgetGet formSlot SabelaBase.>>= \mSnap ->
                SabelaIORef.readIORef _sabelaCellIdRef SabelaBase.>>= \cid ->
                    let pairs = SabelaBase.maybe [] _sabelaParseFlatObj mSnap
                        initJson = SabelaBase.fromMaybe "{}" mSnap
                     in _sabelaWithOverlay pairs (widgetHtml inner) SabelaBase.>>= \body ->
                            SabelaBase.pure (_sabelaFormWrap formSlot cid label initJson body)
        , widgetSlots = [formSlot]
        }
  where
    formSlot = "form:" SabelaBase.++ label

_sabelaWithOverlay :: [(SabelaBase.String, SabelaBase.String)] -> SabelaBase.IO a -> SabelaBase.IO a
_sabelaWithOverlay pairs action =
    SabelaIORef.readIORef _sabelaWidgetRef SabelaBase.>>= \prev ->
        SabelaIORef.writeIORef _sabelaWidgetRef (pairs SabelaBase.++ prev)
            SabelaBase.>> ( action SabelaBase.>>= \val ->
                                SabelaIORef.writeIORef _sabelaWidgetRef prev
                                    SabelaBase.>> SabelaBase.pure val
                          )

_sabelaFormWrap ::
    SabelaBase.String ->
    SabelaBase.String ->
    SabelaBase.String ->
    SabelaBase.String ->
    SabelaBase.String ->
    SabelaBase.String
_sabelaFormWrap slot cid label initJson body =
    SabelaBase.concat
        [ _sabelaLayoutCss
        , "<div class=\"sw-form\" data-form-slot=\""
        , _sabelaHtmlAttr slot
        , "\" data-form-cid=\""
        , _sabelaHtmlAttr cid
        , "\">"
        , body
        , "<script type=\"application/json\" class=\"sw-form-init\">"
        , initJson
        , "</script>"
        , "<div class=\"sw-form-bar\">"
        , "<button type=\"button\" class=\"sw-submit\">"
        , _sabelaHtmlAttr label
        , "</button>"
        , "<span class=\"sw-form-dirty\">Unsaved changes</span>"
        , "</div></div><script>"
        , _sabelaAnyWidgetJs
        , "\nsabelaFormMountAll();</script>"
        ]

_sabelaParseFlatObj :: SabelaBase.String -> [(SabelaBase.String, SabelaBase.String)]
_sabelaParseFlatObj s = case _sgParseVal (_sgSkipWs s) of
    SabelaBase.Just (SGJObj kvs, _) -> [(k, _sgToStr v) | (k, v) <- kvs]
    _ -> []

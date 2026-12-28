{- | Standard interactive controls authored directly on 'AnyWidgetBuilder':
sliders, dropdowns, checkboxes, text inputs, and buttons.
-}
module Sabela.Notebook.Widget.Standard (
    sliderBuilder,
    dropdownBuilder,
    checkboxBuilder,
    textInputBuilder,
    buttonBuilder,
) where

import Sabela.Notebook.AnyWidget (
    AnyWidgetBuilder,
    WidgetCodec,
    anyWidgetBuilder,
    withProps,
 )
import Sabela.Notebook.Markup.JsVal (Js (..), ToJsVal (..))

-- | Builds an interactive numeric slider widget.
sliderBuilder ::
    (Integral a, WidgetCodec a, ToJsVal a) =>
    String ->
    a ->
    a ->
    a ->
    AnyWidgetBuilder a
sliderBuilder name initial lo hi =
    anyWidgetBuilder name initial sliderEsm
        `withProps` [("min", toJsVal lo), ("max", toJsVal hi)]

-- | Builds an interactive dropdown selector widget.
dropdownBuilder :: String -> [String] -> String -> AnyWidgetBuilder String
dropdownBuilder name options initial =
    anyWidgetBuilder name initial dropdownEsm
        `withProps` [("options", toJsVal options)]

-- | Builds an interactive boolean checkbox widget.
checkboxBuilder :: String -> Bool -> AnyWidgetBuilder Bool
checkboxBuilder name initial = anyWidgetBuilder name initial checkboxEsm

-- | Builds an interactive text input widget.
textInputBuilder :: String -> String -> AnyWidgetBuilder String
textInputBuilder name initial = anyWidgetBuilder name initial textInputEsm

-- | Builds an interactive button widget returning @Just ()@ once clicked.
buttonBuilder :: String -> String -> AnyWidgetBuilder (Maybe ())
buttonBuilder label name =
    anyWidgetBuilder name Nothing buttonEsm
        `withProps` [("label", toJsVal label)]

sliderEsm :: Js
sliderEsm =
    Js $
        unlines
            [ "export default {"
            , "  render({ model, el }) {"
            , "    const input = document.createElement('input');"
            , "    input.type = 'range';"
            , "    input.min = String(model.get('min') ?? 0);"
            , "    input.max = String(model.get('max') ?? 100);"
            , "    input.value = String(model.get('value') ?? 0);"
            , "    let dragging = false;"
            , "    const endDrag = () => { dragging = false; };"
            , "    input.addEventListener('pointerdown', () => { dragging = true; });"
            , "    input.addEventListener('pointerup', endDrag);"
            , "    input.addEventListener('pointercancel', endDrag);"
            , "    input.addEventListener('blur', endDrag);"
            , "    input.addEventListener('input', () => {"
            , "      model.set('value', Number(input.value));"
            , "      model.save_changes();"
            , "    });"
            , "    const onVal = (v) => { if (!dragging) input.value = String(v ?? 0); };"
            , "    model.on('change:value', onVal);"
            , "    el.appendChild(input);"
            , "    return () => model.off('change:value', onVal);"
            , "  }"
            , "};"
            ]

dropdownEsm :: Js
dropdownEsm =
    Js $
        unlines
            [ "export default {"
            , "  render({ model, el }) {"
            , "    const sel = document.createElement('select');"
            , "    const fill = () => {"
            , "      const opts = model.get('options') || [];"
            , "      const cur = String(model.get('value') ?? '');"
            , "      sel.textContent = '';"
            , "      for (const o of opts) {"
            , "        const opt = document.createElement('option');"
            , "        opt.textContent = o;"
            , "        if (o === cur) opt.selected = true;"
            , "        sel.appendChild(opt);"
            , "      }"
            , "    };"
            , "    sel.addEventListener('change', () => {"
            , "      model.set('value', sel.value);"
            , "      model.save_changes();"
            , "    });"
            , "    model.on('change:options', fill);"
            , "    model.on('change:value', fill);"
            , "    fill();"
            , "    el.appendChild(sel);"
            , "    return () => { model.off('change:options', fill); model.off('change:value', fill); };"
            , "  }"
            , "};"
            ]

checkboxEsm :: Js
checkboxEsm =
    Js $
        unlines
            [ "export default {"
            , "  render({ model, el }) {"
            , "    const cb = document.createElement('input');"
            , "    cb.type = 'checkbox';"
            , "    cb.checked = !!model.get('value');"
            , "    cb.addEventListener('change', () => {"
            , "      model.set('value', cb.checked);"
            , "      model.save_changes();"
            , "    });"
            , "    const onVal = (v) => { cb.checked = !!v; };"
            , "    model.on('change:value', onVal);"
            , "    el.appendChild(cb);"
            , "    return () => model.off('change:value', onVal);"
            , "  }"
            , "};"
            ]

textInputEsm :: Js
textInputEsm =
    Js $
        unlines
            [ "export default {"
            , "  render({ model, el }) {"
            , "    const input = document.createElement('input');"
            , "    input.type = 'text';"
            , "    input.value = String(model.get('value') ?? '');"
            , "    const fit = () => { input.size = Math.max(10, Math.min(80, input.value.length + 1)); };"
            , "    fit();"
            , "    input.addEventListener('input', () => {"
            , "      fit();"
            , "      model.set('value', input.value);"
            , "      model.save_changes();"
            , "    });"
            , "    const onVal = (v) => {"
            , "      const s = String(v ?? '');"
            , "      if (input.value !== s) { input.value = s; fit(); }"
            , "    };"
            , "    model.on('change:value', onVal);"
            , "    el.appendChild(input);"
            , "    return () => model.off('change:value', onVal);"
            , "  }"
            , "};"
            ]

buttonEsm :: Js
buttonEsm =
    Js $
        unlines
            [ "export default {"
            , "  render({ model, el }) {"
            , "    const btn = document.createElement('button');"
            , "    btn.type = 'button';"
            , "    btn.textContent = String(model.get('label') ?? 'Click');"
            , "    btn.addEventListener('click', () => {"
            , "      model.set('value', []);"
            , "      model.save_changes();"
            , "    });"
            , "    el.appendChild(btn);"
            , "  }"
            , "};"
            ]

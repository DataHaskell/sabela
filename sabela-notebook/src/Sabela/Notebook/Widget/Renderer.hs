{- | Evaluates a 'WidgetBuilder' against a 'WidgetStore', producing both HTML
for the browser and the current Haskell value for pure testing.
-}
module Sabela.Notebook.Widget.Renderer (
    WidgetStore,
    evaluateWidgetBuilder,
    valueOf,
    describeWidgetBuilder,
    slotsOf,
) where

import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Sabela.Notebook.Behavior (Time)
import Sabela.Notebook.Event (Event, eventFromList)
import Sabela.Notebook.Markup (escapeHtml, escapeHtmlAttr, unSvg)
import Sabela.Notebook.Picture (renderSvg)
import Sabela.Notebook.Widget.Builder (
    ControlInput (..),
    ControlSlot,
    ControlSpec (..),
    InteractionLog,
    LayoutDirection (..),
    WidgetBuilder,
    WidgetStep (..),
    decodeInteractionLog,
    encodeInteractionLog,
    latestInteractionTime,
 )
import Sabela.Notebook.Widget.Free (Free (..))

-- | Browser-persisted slot values for a cell: slot name to encoded log.
type WidgetStore = [(ControlSlot, String)]

data RenderCtx = RenderCtx
    { rcWidget :: String
    , rcStore :: WidgetStore
    , rcNow :: Time
    }

type UsedKeys = [(String, Int)]

-- | Renders HTML and computes the current value of a 'WidgetBuilder'.
evaluateWidgetBuilder :: String -> WidgetStore -> WidgetBuilder a -> (String, a)
evaluateWidgetBuilder widget store program =
    let ctx = RenderCtx{rcWidget = widget, rcStore = store, rcNow = storeTime widget store}
        (parts, value, _) = go ctx [] program
     in (concat parts, value)

-- | Evaluates only the Haskell value of a 'WidgetBuilder' without HTML.
valueOf :: String -> WidgetStore -> WidgetBuilder a -> a
valueOf widget store = snd . evaluateWidgetBuilder widget store

-- | Lists every control slot requested by a 'WidgetBuilder', in order.
slotsOf :: String -> WidgetBuilder a -> [ControlSlot]
slotsOf widget program = [s | Just s <- map slotOf (describeParts widget [] program)]
  where
    slotOf (DescribeControl s _) = Just s
    slotOf _ = Nothing

-- | Produces a deterministic structural summary for golden tests.
describeWidgetBuilder :: String -> WidgetBuilder a -> [String]
describeWidgetBuilder widget program = map render (describeParts widget [] program)
  where
    render (DescribeControl s kind) = "control " ++ s ++ " " ++ kind
    render (DescribeOther s) = s

data Part = DescribeControl ControlSlot String | DescribeOther String

storeTime :: String -> WidgetStore -> Time
storeTime widget store =
    latestInteractionTime
        [decodeInteractionLog v | (k, v) <- store, (widget ++ ":") `isPrefixOf` k]

go :: RenderCtx -> UsedKeys -> WidgetBuilder a -> ([String], a, UsedKeys)
go _ used (Pure a) = ([], a, used)
go ctx used (Free step) = case step of
    TextOutput s next ->
        let (rest, a, used') = go ctx used next
         in (("<div class='sbw-say'>" ++ escapeHtml s ++ "</div>") : rest, a, used')
    CanvasOutput canvas picture next ->
        let (rest, a, used') = go ctx used next
         in (unSvg (renderSvg canvas picture) : rest, a, used')
    BeginLayout dir next ->
        let (rest, a, used') = go ctx used next
            klass = case dir of
                HorizontalLayout -> "sbw-across"
                VerticalLayout -> "sbw-down"
         in (("<div class='" ++ klass ++ "'>") : rest, a, used')
    EndLayout next ->
        let (rest, a, used') = go ctx used next
         in ("</div>" : rest, a, used')
    CurrentTime k -> go ctx used (k (rcNow ctx))
    PromptControl spec k ->
        let (slot, used') = nameSlot (rcWidget ctx) spec used
            occurrences = decodeInteractionLog (fromMaybe "" (lookup slot (rcStore ctx)))
            (rest, a, used'') = go ctx used' (k (eventOf occurrences))
         in (controlHtml slot spec occurrences : rest, a, used'')

eventOf :: InteractionLog -> Event String
eventOf = eventFromList

nameSlot :: String -> ControlSpec -> UsedKeys -> (ControlSlot, UsedKeys)
nameSlot widget spec used = (slot, bump)
  where
    key = csKey spec
    seen = fromMaybe 0 (lookup key used)
    slot = widget ++ ":" ++ key ++ (if seen == 0 then "" else "#" ++ show (seen + 1))
    bump = (key, seen + 1) : filter ((/= key) . fst) used

currentValue :: ControlInput -> InteractionLog -> String
currentValue input occurrences = case reverse occurrences of
    ((_, v) : _) -> v
    [] -> case input of
        ButtonInput -> ""
        TextInputSpec initial -> initial
        SliderInput _ _ initial -> show initial
        SwitchInput initial -> show initial
        SelectInput _ initial -> initial

controlHtml :: ControlSlot -> ControlSpec -> InteractionLog -> String
controlHtml slot spec occurrences = case csInput spec of
    ButtonInput ->
        "<button class='sbw-press' " ++ dataAttrs "press" ++ ">" ++ label ++ "</button>"
    TextInputSpec _ ->
        wrap ("<input type='text' " ++ dataAttrs "text" ++ value ++ ">")
    SliderInput lo hi _ ->
        wrap
            ( "<input type='range' min='"
                ++ show lo
                ++ "' max='"
                ++ show hi
                ++ "' step='any' "
                ++ dataAttrs "number"
                ++ value
                ++ "><span class='sbw-read'>"
                ++ escapeHtml current
                ++ "</span>"
            )
    SwitchInput _ ->
        wrap
            ( "<input type='checkbox' "
                ++ dataAttrs "switch"
                ++ (if current == "True" then " checked" else "")
                ++ ">"
            )
    SelectInput options _ ->
        wrap
            ( "<select "
                ++ dataAttrs "choice"
                ++ ">"
                ++ concatMap option options
                ++ "</select>"
            )
  where
    current = currentValue (csInput spec) occurrences
    label = escapeHtml (csLabel spec)
    value = " value='" ++ escapeHtmlAttr current ++ "'"
    dataAttrs kind =
        "data-slot='"
            ++ escapeHtmlAttr slot
            ++ "' data-kind='"
            ++ kind
            ++ "' data-log='"
            ++ escapeHtmlAttr (encodeInteractionLog occurrences)
            ++ "'"
    wrap inner =
        "<label class='sbw-field'><span>" ++ label ++ "</span>" ++ inner ++ "</label>"
    option o =
        "<option"
            ++ (if o == current then " selected" else "")
            ++ ">"
            ++ escapeHtml o
            ++ "</option>"

describeParts :: String -> UsedKeys -> WidgetBuilder a -> [Part]
describeParts _ _ (Pure _) = []
describeParts widget used (Free step) = case step of
    TextOutput s next -> DescribeOther ("say " ++ show s) : describeParts widget used next
    CanvasOutput _ _ next -> DescribeOther "draw" : describeParts widget used next
    CurrentTime k -> describeParts widget used (k 0)
    BeginLayout dir next ->
        DescribeOther ("open " ++ show dir) : describeParts widget used next
    EndLayout next -> DescribeOther "close" : describeParts widget used next
    PromptControl spec k ->
        let (slot, used') = nameSlot widget spec used
         in DescribeControl slot (kindName (csInput spec))
                : describeParts widget used' (k (eventFromList []))

kindName :: ControlInput -> String
kindName ButtonInput = "press"
kindName (TextInputSpec _) = "text"
kindName (SliderInput _ _ _) = "number"
kindName (SwitchInput _) = "switch"
kindName (SelectInput _ _) = "choice"

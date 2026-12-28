{-# LANGUAGE ScopedTypeVariables #-}

{- | Interactive controls, display primitives, and layout combinators for
building stateful Haskell widgets with 'WidgetBuilder'.
-}
module Sabela.Notebook.Widget.Controls (
    say,
    paint,
    paintOn,
    pushButton,
    textField,
    numberSlider,
    switch,
    choiceOf,
    horizontal,
    vertical,
    across,
    down,
    keyed,
    now,
    sample,
    sampleBehavior,
    numbersOf,
    latest,
) where

import Data.Maybe (mapMaybe)
import Sabela.Notebook.Behavior (Behavior, Time, at)
import Sabela.Notebook.Event (Event, eventFromList, mapE, occurrencesOf)
import Sabela.Notebook.Picture (Canvas, Picture, defaultCanvas)
import Sabela.Notebook.Widget.Builder (
    ControlInput (..),
    ControlSpec (..),
    LayoutDirection (..),
    WidgetBuilder,
    WidgetStep (..),
 )
import Sabela.Notebook.Widget.Free (hoistFree, liftF)

-- | Displays a line of text.
say :: String -> WidgetBuilder ()
say s = liftF (TextOutput s ())

-- | Displays a 'Picture' on 'defaultCanvas'.
paint :: Picture -> WidgetBuilder ()
paint = paintOn defaultCanvas

-- | Displays a 'Picture' on a chosen 'Canvas'.
paintOn :: Canvas -> Picture -> WidgetBuilder ()
paintOn canvas picture = liftF (CanvasOutput canvas picture ())

-- | A button that emits an event each time it is clicked.
pushButton :: String -> WidgetBuilder (Event ())
pushButton labelText =
    fmap (mapE (const ())) (control labelText ButtonInput)

-- | A text box emitting its updated string.
textField :: String -> String -> WidgetBuilder (Event String)
textField labelText initial = control labelText (TextInputSpec initial)

-- | A numeric slider emitting values between @lo@ and @hi@.
numberSlider :: String -> Double -> Double -> Double -> WidgetBuilder (Event Double)
numberSlider labelText lo hi initial =
    fmap numbersOf (control labelText (SliderInput lo hi initial))

-- | A boolean toggle switch.
switch :: String -> Bool -> WidgetBuilder (Event Bool)
switch labelText initial =
    fmap (mapE (== "True")) (control labelText (SwitchInput initial))

-- | A dropdown selector over a list of choices.
choiceOf :: String -> [String] -> String -> WidgetBuilder (Event String)
choiceOf labelText options initial =
    control labelText (SelectInput options initial)

-- | Lays out child controls side by side.
horizontal :: WidgetBuilder a -> WidgetBuilder a
horizontal = wrapped HorizontalLayout

-- | Lays out child controls stacked vertically.
vertical :: WidgetBuilder a -> WidgetBuilder a
vertical = wrapped VerticalLayout

-- | Synonym for 'horizontal'.
across :: WidgetBuilder a -> WidgetBuilder a
across = horizontal

-- | Synonym for 'vertical'.
down :: WidgetBuilder a -> WidgetBuilder a
down = vertical

wrapped :: LayoutDirection -> WidgetBuilder a -> WidgetBuilder a
wrapped dir inner = do
    liftF (BeginLayout dir ())
    a <- inner
    liftF (EndLayout ())
    pure a

-- | Scopes every control inside under a named prefix to preserve slot identity.
keyed :: String -> WidgetBuilder a -> WidgetBuilder a
keyed prefix = hoistFree scope
  where
    scope :: WidgetStep x -> WidgetStep x
    scope (PromptControl spec k) =
        PromptControl spec{csKey = prefix ++ "/" ++ csKey spec} k
    scope other = other

-- | Timestamp of the reader's latest interaction.
now :: WidgetBuilder Time
now = liftF (CurrentTime id)

-- | Reads a 'Behavior' at the reader's latest interaction time.
sample :: Behavior a -> WidgetBuilder a
sample = sampleBehavior

-- | Alias of 'sample' that avoids clashing with prelude bindings.
sampleBehavior :: Behavior a -> WidgetBuilder a
sampleBehavior b = fmap (at b) now

-- | Keeps only occurrences that parse as 'Double'.
numbersOf :: Event String -> Event Double
numbersOf = eventFromList . mapMaybe readNumber . occurrencesOf
  where
    readNumber (t, s) = case reads s of
        [(v, "")] -> Just (t, v)
        _ -> Nothing

-- | Most recent occurrence of an 'Event', or a fallback if none occurred.
latest :: a -> Event a -> a
latest fallback e = case occurrencesOf e of
    [] -> fallback
    xs -> snd (last xs)

control :: String -> ControlInput -> WidgetBuilder (Event String)
control labelText input =
    liftF (PromptControl (ControlSpec{csKey = labelText, csLabel = labelText, csInput = input}) id)

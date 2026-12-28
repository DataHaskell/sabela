{- | Ready-made stateful 'WidgetBuilder' presets built from
"Sabela.Notebook.Widget.Controls".
-}
module Sabela.Notebook.Widget.Presets (
    counter,
    pickOne,
    numberBox,
    onOff,
    typedText,
) where

import Sabela.Notebook.Event (accumB, mapE, merge, stepper)
import Sabela.Notebook.Widget.Builder (WidgetBuilder)
import Sabela.Notebook.Widget.Controls

-- | A labelled counter with @+@ and @-@ buttons returning its current count.
counter :: String -> Int -> WidgetBuilder Int
counter labelText start = keyed labelText $ do
    up <- pushButton "+"
    downwards <- pushButton "-"
    n <-
        sampleBehavior
            ( accumB
                start
                (merge (mapE (const (+ 1)) up) (mapE (const (subtract 1)) downwards))
            )
    say (labelText ++ ": " ++ show n)
    pure n

-- | A dropdown selector returning the currently selected option.
pickOne :: String -> [String] -> WidgetBuilder String
pickOne labelText options = keyed labelText $ do
    picked <- choiceOf labelText options first
    sampleBehavior (stepper first picked)
  where
    first = case options of
        (o : _) -> o
        [] -> ""

-- | A numeric slider returning its current value.
numberBox :: String -> Double -> Double -> Double -> WidgetBuilder Double
numberBox labelText lo hi start = keyed labelText $ do
    moved <- numberSlider labelText lo hi start
    sampleBehavior (stepper start moved)

-- | A toggle switch returning its current boolean state.
onOff :: String -> Bool -> WidgetBuilder Bool
onOff labelText start = keyed labelText $ do
    flipped <- switch labelText start
    sampleBehavior (stepper start flipped)

-- | A text field returning its current text.
typedText :: String -> String -> WidgetBuilder String
typedText labelText start = keyed labelText $ do
    typed <- textField labelText start
    sampleBehavior (stepper start typed)

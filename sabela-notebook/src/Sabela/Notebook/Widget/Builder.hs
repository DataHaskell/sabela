{- | Core types for declarative Haskell widget builders.

A 'WidgetBuilder' describes controls, layouts, and drawings as pure data,
returning FRP 'Event' streams of reader interactions.
-}
module Sabela.Notebook.Widget.Builder (
    WidgetBuilder,
    WidgetStep (..),
    LayoutDirection (..),
    ControlSpec (..),
    ControlInput (..),
    ControlSlot,
    InteractionLog,
    decodeInteractionLog,
    encodeInteractionLog,
    latestInteractionTime,
) where

import Sabela.Notebook.Behavior (Time)
import Sabela.Notebook.Event (Event)
import Sabela.Notebook.Picture (Canvas, Picture)
import Sabela.Notebook.Widget.Free (Free)

-- | Unique slot name where a control's interaction log is stored.
type ControlSlot = String

-- | Timestamped record of what the reader did to one control, in order.
type InteractionLog = [(Time, String)]

-- | A declarative widget program built with @do@ notation or 'Applicative'.
type WidgetBuilder = Free WidgetStep

-- | Direction in which a layout container arranges its children.
data LayoutDirection = HorizontalLayout | VerticalLayout
    deriving (Eq, Show)

-- | Input control variants a 'WidgetBuilder' can render.
data ControlInput
    = ButtonInput
    | TextInputSpec String
    | SliderInput Double Double Double
    | SwitchInput Bool
    | SelectInput [String] String
    deriving (Eq, Show)

-- | Identity, display label, and input variant of a single control.
data ControlSpec = ControlSpec
    { csKey :: String
    , csLabel :: String
    , csInput :: ControlInput
    }
    deriving (Eq, Show)

-- | One declarative instruction in a 'WidgetBuilder' program.
data WidgetStep next
    = TextOutput String next
    | CanvasOutput Canvas Picture next
    | PromptControl ControlSpec (Event String -> next)
    | BeginLayout LayoutDirection next
    | EndLayout next
    | CurrentTime (Time -> next)

instance Functor WidgetStep where
    fmap f (TextOutput s next) = TextOutput s (f next)
    fmap f (CanvasOutput c p next) = CanvasOutput c p (f next)
    fmap f (PromptControl spec k) = PromptControl spec (f . k)
    fmap f (BeginLayout dir next) = BeginLayout dir (f next)
    fmap f (EndLayout next) = EndLayout (f next)
    fmap f (CurrentTime k) = CurrentTime (f . k)

{- | Decodes a control's interaction log from the wire, degrading malformed
input to an empty log.
-}
decodeInteractionLog :: String -> InteractionLog
decodeInteractionLog s = case reads s of
    [(occurrences, rest)] | all (`elem` " \t\n") rest -> occurrences
    _ -> []

-- | Serializes an interaction log in the format the browser writes.
encodeInteractionLog :: InteractionLog -> String
encodeInteractionLog = show

-- | Latest timestamp across a collection of logs, or @0@ if none exist.
latestInteractionTime :: [InteractionLog] -> Time
latestInteractionTime logs = maximum (0 : map fst (concat logs))

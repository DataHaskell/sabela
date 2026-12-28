{-# LANGUAGE OverloadedStrings #-}

module Sabela.AI.ReferenceCard (
    apiReferenceCard,
) where

import Data.Text (Text)
import qualified Data.Text as T

apiReferenceCard :: Text
apiReferenceCard =
    T.unlines
        [ "## Sabela display + widgets (in scope after session start)"
        , ""
        , "displayHtml     :: String -> IO ()"
        , "displayMarkdown :: String -> IO ()"
        , "displaySvg      :: String -> IO ()"
        , "displayLatex    :: String -> IO ()"
        , "displayJson     :: String -> IO ()"
        , "displayImage    :: String -> String -> IO ()  -- mime, base64"
        , ""
        , "data Widget a  -- an interactive widget; Functor, Applicative, Display"
        , "mkWidget     :: Widget a -> IO a  -- render the widget, return its value"
        , "currentValue :: Widget a -> IO a  -- read without re-rendering"
        , "constWidget  :: a -> Widget a     -- a fixed value, no control"
        , "slider    :: (Show a, Read a, Integral a) => String -> a -> a -> a -> Widget a"
        , "dropdown  :: String -> [String] -> String -> Widget String"
        , "checkbox  :: String -> Bool -> Widget Bool"
        , "textInput :: String -> String -> Widget String"
        , "button    :: String -> String -> Widget (Maybe ())"
        , "labeled   :: String -> Widget a -> Widget a  -- hstack, vstack, grid, panel, collapsible, tab/tabs, form"
        , "heading   :: String -> Widget ()  -- caption, divider (display-only layout helpers)"
        , "dataEditor :: String -> DataFrame -> Widget DataFrame"
        , "anyWidget :: WidgetCodec a => String -> a -> Js -> Widget a"
        , ""
        , "For dataframe / granite signatures, call the api_reference tool."
        ]

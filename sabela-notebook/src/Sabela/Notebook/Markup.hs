{-# LANGUAGE FlexibleInstances #-}

module Sabela.Notebook.Markup (
    Svg (..),
    Html (..),
    Css (..),
    module Sabela.Notebook.Markup.JsVal,
    ToHtml (..),
    ToHtmlAttr (..),
    ToStyle (..),
    ToCssVal (..),
    scriptHtml,
    moduleScriptHtml,
    styleHtml,
    escapeHtml,
    escapeHtmlAttr,
    escapeStyleBody,
) where

import Data.Char (toLower)
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as T
import Sabela.Notebook.Markup.JsVal
import Sabela.Notebook.Picture.Svg (renderSvg)
import Sabela.Notebook.Picture.Types (Canvas (..), Picture, Svg (..))

newtype Html = Html {unHtml :: String}
    deriving (Eq, Show)

instance Semigroup Html where
    Html a <> Html b = Html (a ++ b)

instance Monoid Html where
    mempty = Html ""

newtype Css = Css {unCss :: String}
    deriving (Eq, Show)

instance Semigroup Css where
    Css a <> Css b = Css (a ++ "\n" ++ b)

instance Monoid Css where
    mempty = Css ""

class ToHtml a where
    toHtml :: a -> Html

instance ToHtml Html where
    toHtml = id

instance ToHtml Svg where
    toHtml = Html . unSvg

instance ToHtml Picture where
    toHtml = toHtml . renderSvg (Canvas 300 300)

instance {-# OVERLAPPING #-} ToHtml String where
    toHtml = Html . escapeHtml

instance ToHtml Text where
    toHtml = Html . escapeHtml . T.unpack

instance ToHtml Int where
    toHtml = Html . show

instance ToHtml Integer where
    toHtml = Html . show

instance ToHtml Double where
    toHtml = Html . show

instance ToHtml Float where
    toHtml = Html . show

instance ToHtml Bool where
    toHtml True = Html "true"
    toHtml False = Html "false"

instance (ToHtml a) => ToHtml (Maybe a) where
    toHtml = maybe mempty toHtml

instance (ToHtml a) => ToHtml [a] where
    toHtml = mconcat . map toHtml

class ToHtmlAttr a where
    toHtmlAttr :: a -> String

instance ToHtmlAttr String where
    toHtmlAttr = escapeHtmlAttr

instance ToHtmlAttr Text where
    toHtmlAttr = escapeHtmlAttr . T.unpack

instance ToHtmlAttr Int where
    toHtmlAttr = show

instance ToHtmlAttr Integer where
    toHtmlAttr = show

instance ToHtmlAttr Double where
    toHtmlAttr = show

instance ToHtmlAttr Float where
    toHtmlAttr = show

instance ToHtmlAttr Bool where
    toHtmlAttr True = "true"
    toHtmlAttr False = "false"

class ToStyle a where
    toStyle :: a -> String

instance ToStyle Css where
    toStyle = escapeStyleBody . unCss

class ToCssVal a where
    toCssVal :: a -> String

instance ToCssVal Css where
    toCssVal = escapeStyleBody . unCss

instance ToCssVal String where
    toCssVal = escapeStyleBody

instance ToCssVal Text where
    toCssVal = escapeStyleBody . T.unpack

instance ToCssVal Int where
    toCssVal = show

instance ToCssVal Integer where
    toCssVal = show

instance ToCssVal Double where
    toCssVal = show

scriptHtml :: Js -> Html
scriptHtml j = Html ("<script>" ++ toScript j ++ "</script>")

moduleScriptHtml :: Js -> Html
moduleScriptHtml j = Html ("<script type=\"module\">" ++ toScript j ++ "</script>")

styleHtml :: Css -> Html
styleHtml c = Html ("<style>" ++ toStyle c ++ "</style>")

escapeHtml :: String -> String
escapeHtml = concatMap esc
  where
    esc '&' = "&amp;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc c = [c]

escapeHtmlAttr :: String -> String
escapeHtmlAttr = concatMap esc
  where
    esc '&' = "&amp;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc '"' = "&quot;"
    esc '\'' = "&#39;"
    esc c = [c]

escapeStyleBody :: String -> String
escapeStyleBody = go
  where
    needle = "</style"
    nLen = length needle
    go [] = []
    go s@(c : cs)
        | needle `isPrefixOf` map toLower (take nLen s) =
            "<\\/" ++ drop 2 (take nLen s) ++ go (drop nLen s)
        | otherwise = c : go cs

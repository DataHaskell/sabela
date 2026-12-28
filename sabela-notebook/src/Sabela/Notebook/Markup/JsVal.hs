{-# LANGUAGE FlexibleInstances #-}

module Sabela.Notebook.Markup.JsVal (
    Js (..),
    JsVal (..),
    ToJsVal (..),
    ToScript (..),
    jsVal,
    jsRaw,
    jsObj,
    escapeScriptBody,
    encodeJsonString,
) where

import Data.Char (isControl, ord, toLower)
import Data.List (intercalate, isPrefixOf)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T

newtype Js = Js {unJs :: String}
    deriving (Eq, Show)

instance Semigroup Js where
    Js a <> Js b = Js (a ++ "\n" ++ b)

instance Monoid Js where
    mempty = Js ""

{- | A JavaScript / JSON expression fragment safe to splice into @[js| ... |]@
or @\<script type=\"application/json\"\>@.
-}
newtype JsVal = JsVal {unJsVal :: String}
    deriving (Eq, Show)

class ToScript a where
    toScript :: a -> String

instance ToScript Js where
    toScript = escapeScriptBody . unJs

class ToJsVal a where
    toJsVal :: a -> JsVal

instance ToJsVal JsVal where
    toJsVal = id

instance ToJsVal Js where
    toJsVal = JsVal . escapeScriptBody . unJs

instance ToJsVal () where
    toJsVal () = JsVal "[]"

instance ToJsVal Int where
    toJsVal = JsVal . show

instance ToJsVal Integer where
    toJsVal = JsVal . show

instance ToJsVal Double where
    toJsVal x
        | isNaN x || isInfinite x = JsVal "null"
        | otherwise = JsVal (show x)

instance ToJsVal Float where
    toJsVal x
        | isNaN x || isInfinite x = JsVal "null"
        | otherwise = JsVal (show x)

instance ToJsVal Bool where
    toJsVal True = JsVal "true"
    toJsVal False = JsVal "false"

instance {-# OVERLAPPING #-} ToJsVal String where
    toJsVal = JsVal . encodeJsonString

instance ToJsVal Text where
    toJsVal = JsVal . encodeJsonString . T.unpack

instance (ToJsVal a) => ToJsVal (Maybe a) where
    toJsVal = maybe (JsVal "null") toJsVal

instance (ToJsVal a) => ToJsVal [a] where
    toJsVal xs = JsVal ("[" ++ intercalate "," (map (unJsVal . toJsVal) xs) ++ "]")

instance (ToJsVal a, ToJsVal b) => ToJsVal (a, b) where
    toJsVal (a, b) = JsVal ("[" ++ unJsVal (toJsVal a) ++ "," ++ unJsVal (toJsVal b) ++ "]")

instance (ToJsVal a, ToJsVal b, ToJsVal c) => ToJsVal (a, b, c) where
    toJsVal (a, b, c) =
        JsVal
            ( "["
                ++ intercalate "," [unJsVal (toJsVal a), unJsVal (toJsVal b), unJsVal (toJsVal c)]
                ++ "]"
            )

instance (ToJsVal v) => ToJsVal (M.Map String v) where
    toJsVal m = jsObj [(k, toJsVal v) | (k, v) <- M.toAscList m]

jsVal :: (ToJsVal a) => a -> JsVal
jsVal = toJsVal

jsRaw :: Js -> JsVal
jsRaw = toJsVal

jsObj :: [(String, JsVal)] -> JsVal
jsObj kvs =
    JsVal
        ( "{"
            ++ intercalate "," [encodeJsonString k ++ ":" ++ unJsVal v | (k, v) <- kvs]
            ++ "}"
        )

escapeScriptBody :: String -> String
escapeScriptBody = replaceCloseTag "script"

replaceCloseTag :: String -> String -> String
replaceCloseTag tag = go
  where
    needle = "</" ++ tag
    nLen = length needle
    go [] = []
    go s@(c : cs)
        | needle `isPrefixOf` map toLower (take nLen s) =
            "<\\/" ++ drop 2 (take nLen s) ++ go (drop nLen s)
        | otherwise = c : go cs

encodeJsonString :: String -> String
encodeJsonString s = '"' : concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc '<' = "\\u003c"
    esc c
        | isControl c = unicodeEsc c
        | otherwise = [c]
    unicodeEsc c =
        let n = ord c
            hex :: Int -> Char
            hex d = "0123456789abcdef" !! ((n `div` (16 ^ d)) `mod` 16)
         in ['\\', 'u', hex 3, hex 2, hex 1, hex 0]

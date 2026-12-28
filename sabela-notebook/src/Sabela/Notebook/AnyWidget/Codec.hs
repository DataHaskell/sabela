{-# LANGUAGE CPP #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

{- | Bidirectional codec between Haskell values and AnyWidget JSON model
traits. Scalars wrap under @"value"@; single-constructor records with
@deriving (Generic, WidgetCodec)@ map field names 1-to-1 to model keys.
-}
module Sabela.Notebook.AnyWidget.Codec (
    WidgetCodec (..),
    FromJsonVal (..),
    encodeWidgetModel,
    decodeWidgetModel,
) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
#ifndef __MHS__
import GHC.Generics
#endif
import Sabela.Notebook.Markup.JsVal (JsVal (..), ToJsVal (..), jsObj)
import Sabela.Notebook.Markup.Json (JsonVal (..), encodeJson, parseJson)

-- | Decodes a single JSON trait value into a Haskell type.
class FromJsonVal a where
    fromJsonVal :: JsonVal -> Maybe a

instance FromJsonVal JsonVal where
    fromJsonVal = Just

instance FromJsonVal JsVal where
    fromJsonVal = Just . JsVal . encodeJson

instance FromJsonVal () where
    fromJsonVal (JArr []) = Just ()
    fromJsonVal (JBool True) = Just ()
    fromJsonVal _ = Nothing

instance FromJsonVal Int where
    fromJsonVal (JInt n) = Just (fromIntegral n)
    fromJsonVal (JNum d) | d == fromIntegral (round d :: Int) = Just (round d)
    fromJsonVal _ = Nothing

instance FromJsonVal Integer where
    fromJsonVal (JInt n) = Just n
    fromJsonVal _ = Nothing

instance FromJsonVal Double where
    fromJsonVal (JNum d) = Just d
    fromJsonVal (JInt n) = Just (fromIntegral n)
    fromJsonVal _ = Nothing

instance FromJsonVal Float where
    fromJsonVal (JNum d) = Just (realToFrac d)
    fromJsonVal (JInt n) = Just (fromIntegral n)
    fromJsonVal _ = Nothing

instance FromJsonVal Bool where
    fromJsonVal (JBool b) = Just b
    fromJsonVal _ = Nothing

instance {-# OVERLAPPING #-} FromJsonVal String where
    fromJsonVal (JStr s) = Just s
    fromJsonVal _ = Nothing

instance FromJsonVal Text where
    fromJsonVal (JStr s) = Just (T.pack s)
    fromJsonVal _ = Nothing

instance (FromJsonVal a) => FromJsonVal (Maybe a) where
    fromJsonVal JNull = Just Nothing
    fromJsonVal v = Just <$> fromJsonVal v

instance (FromJsonVal a) => FromJsonVal [a] where
    fromJsonVal (JArr xs) = traverse fromJsonVal xs
    fromJsonVal _ = Nothing

instance (FromJsonVal a, FromJsonVal b) => FromJsonVal (a, b) where
    fromJsonVal (JArr [a, b]) = (,) <$> fromJsonVal a <*> fromJsonVal b
    fromJsonVal _ = Nothing

instance (FromJsonVal v) => FromJsonVal (M.Map String v) where
    fromJsonVal (JObj kvs) = M.fromList <$> traverse (\(k, v) -> (\x -> (k, x)) <$> fromJsonVal v) kvs
    fromJsonVal _ = Nothing

{- | Maps a Haskell widget state type to and from an AnyWidget model trait
object. Derive @Generic@ and @WidgetCodec@ for flat record-to-model mapping.
-}
class WidgetCodec a where
    encodeWidgetTraits :: a -> [(String, JsVal)]
#ifndef __MHS__
    default encodeWidgetTraits ::
        (Generic a, GWidgetCodec (Rep a)) => a -> [(String, JsVal)]
    encodeWidgetTraits = gEncodeTraits . from
#endif

    decodeWidgetTraits :: [(String, JsonVal)] -> Maybe a
#ifndef __MHS__
    default decodeWidgetTraits ::
        (Generic a, GWidgetCodec (Rep a)) => [(String, JsonVal)] -> Maybe a
    decodeWidgetTraits kvs = to <$> gDecodeTraits kvs
#endif

-- | Encodes widget state into a JSON object 'JsVal'.
encodeWidgetModel :: (WidgetCodec a) => a -> JsVal
encodeWidgetModel = jsObj . encodeWidgetTraits

-- | Parses and decodes a JSON model string back into Haskell state.
decodeWidgetModel :: (WidgetCodec a) => String -> Maybe a
decodeWidgetModel raw = case parseJson raw of
    Just (JObj kvs) -> decodeWidgetTraits kvs
    _ -> Nothing

encodeScalar :: (ToJsVal a) => a -> [(String, JsVal)]
encodeScalar x = [("value", toJsVal x)]

decodeScalar :: (FromJsonVal a) => [(String, JsonVal)] -> Maybe a
decodeScalar kvs = lookup "value" kvs >>= fromJsonVal

instance WidgetCodec Int where
    encodeWidgetTraits = encodeScalar
    decodeWidgetTraits = decodeScalar

instance WidgetCodec Integer where
    encodeWidgetTraits = encodeScalar
    decodeWidgetTraits = decodeScalar

instance WidgetCodec Double where
    encodeWidgetTraits = encodeScalar
    decodeWidgetTraits = decodeScalar

instance WidgetCodec Float where
    encodeWidgetTraits = encodeScalar
    decodeWidgetTraits = decodeScalar

instance WidgetCodec Bool where
    encodeWidgetTraits = encodeScalar
    decodeWidgetTraits = decodeScalar

instance {-# OVERLAPPING #-} WidgetCodec String where
    encodeWidgetTraits = encodeScalar
    decodeWidgetTraits = decodeScalar

instance WidgetCodec Text where
    encodeWidgetTraits = encodeScalar
    decodeWidgetTraits = decodeScalar

instance (ToJsVal a, FromJsonVal a) => WidgetCodec (Maybe a) where
    encodeWidgetTraits = encodeScalar
    decodeWidgetTraits = decodeScalar

instance (ToJsVal a, FromJsonVal a) => WidgetCodec [a] where
    encodeWidgetTraits = encodeScalar
    decodeWidgetTraits = decodeScalar

instance (ToJsVal a, FromJsonVal a, ToJsVal b, FromJsonVal b) => WidgetCodec (a, b) where
    encodeWidgetTraits = encodeScalar
    decodeWidgetTraits = decodeScalar

instance (ToJsVal v, FromJsonVal v) => WidgetCodec (M.Map String v) where
    encodeWidgetTraits m = [(k, toJsVal v) | (k, v) <- M.toAscList m]
    decodeWidgetTraits kvs = M.fromList <$> traverse (\(k, v) -> (\x -> (k, x)) <$> fromJsonVal v) kvs

#ifndef __MHS__
class GWidgetCodec f where
    gEncodeTraits :: f p -> [(String, JsVal)]
    gDecodeTraits :: [(String, JsonVal)] -> Maybe (f p)

instance (GWidgetCodec f) => GWidgetCodec (D1 c f) where
    gEncodeTraits (M1 x) = gEncodeTraits x
    gDecodeTraits kvs = M1 <$> gDecodeTraits kvs

instance (GWidgetCodec f) => GWidgetCodec (C1 c f) where
    gEncodeTraits (M1 x) = gEncodeTraits x
    gDecodeTraits kvs = M1 <$> gDecodeTraits kvs

instance (GWidgetCodec f, GWidgetCodec g) => GWidgetCodec (f :*: g) where
    gEncodeTraits (a :*: b) = gEncodeTraits a ++ gEncodeTraits b
    gDecodeTraits kvs = (:*:) <$> gDecodeTraits kvs <*> gDecodeTraits kvs

instance (Selector c, ToJsVal a, FromJsonVal a) => GWidgetCodec (S1 c (K1 i a)) where
    gEncodeTraits s@(M1 (K1 a)) = [(selName s, toJsVal a)]
    gDecodeTraits kvs =
        let key = selName (undefined :: S1 c (K1 i a) p)
         in M1 . K1 <$> (lookup key kvs >>= fromJsonVal)

instance GWidgetCodec U1 where
    gEncodeTraits _ = []
    gDecodeTraits _ = Just U1
#endif

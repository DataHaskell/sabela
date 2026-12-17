{-# LANGUAGE OverloadedStrings #-}

module Sabela.Bridge (
    ioRefAlias,
    isValidBridgeName,
    bridgeIdentifier,
    bridgePreamble,
    widgetPreamble,
    pythonBridgePreamble,
    isTemplateHaskellOutput,
) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)

ioRefAlias :: Text
ioRefAlias = "SabelaIORef"

-- | Rejects bridge names that are not valid Haskell/Python identifiers.
isValidBridgeName :: Text -> Bool
isValidBridgeName t = case T.uncons t of
    Just (c, rest) -> isHead c && T.all isTail rest
    Nothing -> False
  where
    isHead c = isAsciiLower c || isAsciiUpper c || c == '_'
    isTail c = isHead c || isDigit c

{- | The identifier a bridge value is bound to. The one place the prefix is
written, so a consumer lookup cannot drift from what the preamble actually binds.
-}
bridgeIdentifier :: Text -> Text
bridgeIdentifier name = "_bridge_" <> name

bridgePreamble :: M.Map Text Text -> Text
bridgePreamble store
    | M.null store = ""
    | otherwise =
        T.unlines
            [ "let " <> bridgeIdentifier name <> " = " <> T.pack (show (T.unpack val))
            | (name, val) <- M.toList store
            , isValidBridgeName name
            ]

{- | Prepended to every cell the harness runs or replays, so it reaches the
prelude's own alias rather than an unqualified name a user's import could
have taken over — a clash here is reported against the user's cell.
-}
widgetPreamble :: Int -> M.Map Text Text -> Text
widgetPreamble cid vals =
    let pairs = show [(T.unpack k, T.unpack v) | (k, v) <- M.toList vals]
     in T.unlines
            [ writeRef <> " _sabelaWidgetRef " <> T.pack pairs
            , writeRef <> " _sabelaCellIdRef " <> T.pack (show (show cid))
            , "_sabelaFrameReset " <> T.pack (show (show cid))
            ]
  where
    writeRef = ioRefAlias <> ".writeIORef"

pythonBridgePreamble :: M.Map Text Text -> Text
pythonBridgePreamble store
    | M.null store = ""
    | otherwise =
        T.unlines
            [ pythonBinding name val
            | (name, val) <- M.toList store
            , isValidBridgeName name
            ]

pythonBinding :: Text -> Text -> Text
pythonBinding name val =
    "import base64; "
        <> bridgeIdentifier name
        <> " = base64.b64decode("
        <> T.pack (show (encodeBase64 val))
        <> ").decode('utf-8')"

encodeBase64 :: Text -> String
encodeBase64 t =
    let bytes = BS.unpack (TE.encodeUtf8 t)
     in map (toEnum . fromIntegral) (b64Encode bytes)

b64Encode :: [Word8] -> [Word8]
b64Encode [] = []
b64Encode bs =
    let (chunk, rest) = splitAt 3 bs
     in encodeChunk chunk ++ b64Encode rest

encodeChunk :: [Word8] -> [Word8]
encodeChunk chunk =
    let padded = chunk ++ replicate (3 - length chunk) 0
        (a, b, c) = case padded of
            [x, y, z] -> (x, y, z)
            _ -> (0, 0, 0)
        i0 = fromIntegral a `shiftR` 2
        i1 = ((fromIntegral a .&. 3) `shiftL` 4) .|. (fromIntegral b `shiftR` 4)
        i2 = ((fromIntegral b .&. 15) `shiftL` 2) .|. (fromIntegral c `shiftR` 6)
        i3 = fromIntegral c .&. 63
        enc = map (b64Table !!) $ case length chunk of
            1 -> [i0, i1]
            2 -> [i0, i1, i2]
            _ -> [i0, i1, i2, i3]
        pad =
            replicate
                (case length chunk of 1 -> 2; 2 -> 1; _ -> 0)
                (fromIntegral (fromEnum '='))
     in enc ++ pad

b64Table :: [Word8]
b64Table =
    map
        (fromIntegral . fromEnum)
        (['A' .. 'Z'] ++ ['a' .. 'z'] ++ ['0' .. '9'] ++ ['+', '/'])

isTemplateHaskellOutput :: Text -> Bool
isTemplateHaskellOutput err =
    not (T.null (T.strip err))
        && all isTHLine (filter (not . T.null . T.strip) (T.lines err))
  where
    isTHLine l = " :: " `T.isInfixOf` l

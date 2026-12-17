{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Hostname, IP, and DNS-resolution SSRF checks for remote dataset imports.
module Sabela.Server.Import.Host (
    isSafeRemoteUrl,
    isSafeHost,
    resolvedHostSafe,
) where

import Control.Exception (SomeException, try)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.Char (isDigit, isHexDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word16, Word32)
import qualified Network.Socket as NS
import Numeric (readHex)
import Text.Read (readMaybe)

isSafeRemoteUrl :: Text -> Bool
isSafeRemoteUrl url = case schemeHost url of
    Just (scheme, h) -> (scheme == "http" || scheme == "https") && isSafeHost h
    Nothing -> False

schemeHost :: Text -> Maybe (Text, Text)
schemeHost url =
    let (scheme, rest) = T.breakOn "://" url
     in if T.null rest
            then Nothing
            else do
                let afterScheme = T.drop 3 rest
                    authority = T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#') afterScheme
                    hostPort = case T.breakOnEnd "@" authority of
                        ("", h) -> h
                        (_, h) -> h
                h <- extractHost hostPort
                Just (T.toLower scheme, h)

extractHost :: Text -> Maybe Text
extractHost hostPort = case T.stripPrefix "[" hostPort of
    Just rest ->
        let (inner, afterBracket) = T.breakOn "]" rest
         in if T.null inner || not (afterBracket == "]" || "]:" `T.isPrefixOf` afterBracket)
                then Nothing
                else Just (T.toLower inner)
    Nothing ->
        let h = T.toLower (T.takeWhile (/= ':') hostPort)
         in if T.null h || T.any (\c -> c == '[' || c == ']') h
                then Nothing
                else Just h

isSafeHost :: Text -> Bool
isSafeHost rawHost
    | T.null h || h `elem` blockedNames = False
    | any (`T.isSuffixOf` h) [".localhost", ".local", ".internal"] = False
    | T.any (== ':') h = maybe False (not . isPrivateIPv6) (parseIPv6 h)
    | isNumericHost h = maybe False (not . isPrivateIPv4) (parseIPv4 h)
    | otherwise = True
  where
    h = T.dropWhileEnd (== '.') (T.toLower rawHost)
    blockedNames =
        T.words
            "localhost localhost.localdomain ip6-localhost ip6-loopback metadata metadata.google.internal"

-- | Resolve DNS and require every returned IP address to be publicly routable.
resolvedHostSafe :: BS.ByteString -> Int -> IO Bool
resolvedHostSafe rawHost port = do
    let hostStr = T.unpack (TE.decodeUtf8With lenientDecode rawHost)
        hints = NS.defaultHints{NS.addrSocketType = NS.Stream}
    eAddrs <-
        try (NS.getAddrInfo (Just hints) (Just hostStr) (Just (show port))) ::
            IO (Either SomeException [NS.AddrInfo])
    pure $ case eAddrs of
        Left _ -> False
        Right [] -> False
        Right addrs -> all (isSafeSockAddr . NS.addrAddress) addrs

isSafeSockAddr :: NS.SockAddr -> Bool
isSafeSockAddr (NS.SockAddrInet _ ha) =
    let (a, b, c, d) = NS.hostAddressToTuple ha
     in not (isPrivateIPv4 (fromIntegral a, fromIntegral b, fromIntegral c, fromIntegral d))
isSafeSockAddr (NS.SockAddrInet6 _ _ ha6 _) =
    not (isPrivateIPv6 (hostAddress6ToGroups ha6))
isSafeSockAddr _ = False

hostAddress6ToGroups :: NS.HostAddress6 -> [Word16]
hostAddress6ToGroups (w0, w1, w2, w3) =
    concatMap split32 [w0, w1, w2, w3]
  where
    split32 :: Word32 -> [Word16]
    split32 w = [fromIntegral (w `shiftR` 16), fromIntegral (w .&. 0xffff)]

isNumericHost :: Text -> Bool
isNumericHost h =
    T.all isDigit h
        || "0x" `T.isPrefixOf` h
        || all (maybe False (isDigit . fst) . T.uncons) (T.splitOn "." h)

parseIPv4 :: Text -> Maybe (Int, Int, Int, Int)
parseIPv4 t = case map parseOctet (T.splitOn "." t) of
    [Just a, Just b, Just c, Just d] -> Just (a, b, c, d)
    _ -> Nothing
  where
    parseOctet s
        | T.null s || not (T.all isDigit s) || (T.length s > 1 && "0" `T.isPrefixOf` s) =
            Nothing
        | otherwise = case readMaybe (T.unpack s) of
            Just n | n >= 0 && n <= 255 -> Just n
            _ -> Nothing

isPrivateIPv4 :: (Int, Int, Int, Int) -> Bool
isPrivateIPv4 (a, b, c, _) =
    a `elem` [0, 10, 127]
        || a >= 224
        || (a == 100 && b >= 64 && b <= 127)
        || (a == 169 && b == 254)
        || (a == 172 && b >= 16 && b <= 31)
        || (a == 192 && ((b == 0 && c == 0) || b == 168))
        || (a == 198 && (b == 18 || b == 19))

parseIPv6 :: Text -> Maybe [Word16]
parseIPv6 t
    | T.any (== '%') t = Nothing
    | otherwise = case T.splitOn "::" t of
        [single] -> parseGroups single >>= \gs -> if length gs == 8 then Just gs else Nothing
        [l, r] -> do
            lg <- if T.null l then Just [] else traverse parseHex (T.splitOn ":" l)
            rg <- if T.null r then Just [] else parseGroups r
            let pad = 8 - length lg - length rg
            if pad >= 1 then Just (lg ++ replicate pad 0 ++ rg) else Nothing
        _ -> Nothing
  where
    parseGroups s = case reverse (T.splitOn ":" s) of
        [] -> Nothing
        (lastPart : revInit)
            | T.any (== '.') lastPart -> do
                initGs <- traverse parseHex (reverse revInit)
                (a, b, c, d) <- parseIPv4 lastPart
                pure (initGs ++ [fromIntegral (a * 256 + b), fromIntegral (c * 256 + d)])
        parts -> traverse parseHex (reverse parts)
    parseHex w
        | T.null w || T.length w > 4 || not (T.all isHexDigit w) = Nothing
        | otherwise = case readHex (T.unpack w) of
            [(n, "")] -> Just n
            _ -> Nothing

isPrivateIPv6 :: [Word16] -> Bool
isPrivateIPv6 [g0, g1, g2, g3, g4, g5, g6, g7] =
    all (== 0) [g0, g1, g2, g3, g4, g5]
        || (all (== 0) [g0, g1, g2, g3, g4] && g5 == 0xffff && mappedPriv)
        || (g0 == 0x0064 && g1 == 0xff9b && all (== 0) [g2, g3, g4, g5] && mappedPriv)
        || any
            (\(m, v) -> (g0 .&. m) == v)
            [(0xfe00, 0xfc00), (0xffc0, 0xfe80), (0xffc0, 0xfec0), (0xff00, 0xff00)]
        || (g0 == 0x0100 && g1 == 0 && g2 == 0 && g3 == 0)
        || (g0 == 0x2001 && g1 == 0x0db8)
  where
    hi w = fromIntegral (w `shiftR` 8)
    lo w = fromIntegral (w .&. 0xff)
    mappedPriv = isPrivateIPv4 (hi g6, lo g6, hi g7, lo g7)
isPrivateIPv6 _ = True

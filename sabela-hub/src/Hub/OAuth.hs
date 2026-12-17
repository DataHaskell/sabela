{-# LANGUAGE OverloadedStrings #-}

module Hub.OAuth (
    googleAuthUrl,
    exchangeCodeForEmail,
    extractVerifiedEmailFromJwt,
    extractVerifiedEmailForClient,
    generateRandomToken,
) where

import Data.Aeson (Value (..), decode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Hub.Types
import qualified Network.HTTP.Client as HC
import Network.HTTP.Types (urlEncode)
import qualified System.IO

googleAuthUrl :: HubConfig -> Text -> Text
googleAuthUrl cfg state =
    "https://accounts.google.com/o/oauth2/v2/auth?"
        <> "client_id="
        <> hcGoogleClientId cfg
        <> "&redirect_uri="
        <> encodeParam (hcGoogleRedirectUri cfg)
        <> "&response_type=code"
        <> "&scope=email%20profile"
        <> "&state="
        <> state
        <> "&prompt=select_account"

exchangeCodeForEmail :: HC.Manager -> HubConfig -> Text -> IO (Either Text Text)
exchangeCodeForEmail mgr cfg code = do
    let enc = urlEncode True . TE.encodeUtf8
        body =
            B8.intercalate
                "&"
                [ "code=" <> enc code
                , "client_id=" <> enc (hcGoogleClientId cfg)
                , "client_secret=" <> enc (hcGoogleClientSecret cfg)
                , "redirect_uri=" <> enc (hcGoogleRedirectUri cfg)
                , "grant_type=authorization_code"
                ]
    initReq <- HC.parseRequest "https://oauth2.googleapis.com/token"
    let req =
            initReq
                { HC.method = "POST"
                , HC.requestHeaders = [("Content-Type", "application/x-www-form-urlencoded")]
                , HC.requestBody = HC.RequestBodyBS body
                }
    resp <- HC.httpLbs req mgr
    now <- getCurrentTime
    let respBody = HC.responseBody resp
    case decode respBody :: Maybe (Map Text Value) of
        Just m
            | Just (String idToken) <- Map.lookup "id_token" m ->
                pure $ extractVerifiedEmailForClient (hcGoogleClientId cfg) now idToken
        _ ->
            pure $
                Left
                    ( "Token exchange failed: "
                        <> TE.decodeUtf8With lenientDecode (BL.toStrict respBody)
                    )

extractVerifiedEmailForClient :: Text -> UTCTime -> Text -> Either Text Text
extractVerifiedEmailForClient expectedAud now jwt =
    decodeJwtClaims jwt >>= \m -> do
        let audOk = Map.lookup "aud" m == Just (String expectedAud)
            issOk = case Map.lookup "iss" m of
                Just (String "https://accounts.google.com") -> True
                Just (String "accounts.google.com") -> True
                _ -> False
            expOk = case Map.lookup "exp" m of
                Just (Number n) -> realToFrac n > (realToFrac (utcTimeToPOSIXSeconds now) :: Double)
                _ -> False
        if not audOk
            then Left "ID token audience mismatch"
            else
                if not issOk
                    then Left "ID token issuer mismatch"
                    else
                        if not expOk
                            then Left "ID token expired"
                            else verifiedEmailClaim m

extractVerifiedEmailFromJwt :: Text -> Either Text Text
extractVerifiedEmailFromJwt jwt = decodeJwtClaims jwt >>= verifiedEmailClaim

decodeJwtClaims :: Text -> Either Text (Map Text Value)
decodeJwtClaims jwt =
    case T.splitOn "." jwt of
        [_, payload, _] ->
            case decodeBase64Url (TE.encodeUtf8 payload) of
                Nothing -> Left "Base64 decode failed"
                Just decoded ->
                    case decode (BL.fromStrict decoded) :: Maybe (Map Text Value) of
                        Just m -> Right m
                        Nothing -> Left "Invalid JWT payload"
        _ -> Left "Invalid JWT format"

verifiedEmailClaim :: Map Text Value -> Either Text Text
verifiedEmailClaim m = case Map.lookup "email" m of
    Just (String email) ->
        if Map.lookup "email_verified" m == Just (Bool True)
            then Right email
            else Left "Email not verified by Google"
    _ -> Left "No email in ID token"

decodeBase64Url :: BS.ByteString -> Maybe BS.ByteString
decodeBase64Url input =
    let
        padLen = (4 - BS.length input `mod` 4) `mod` 4
        padded = input <> B8.replicate padLen '='
        standard =
            BS.map (\c -> if c == 0x2D then 0x2B else if c == 0x5F then 0x2F else c) padded
     in
        Just (b64decode standard)

b64decode :: BS.ByteString -> BS.ByteString
b64decode input =
    let alphabet = B8.pack "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
        indexOf c = fromMaybe 0 (B8.elemIndex c alphabet)
        clean = B8.filter (/= '=') input
        sextets = map (indexOf . toEnum . fromIntegral) (BS.unpack clean)
        bytes = go sextets
     in BS.pack (map fromIntegral bytes)
  where
    go (a : b : c : d : rest) =
        let n = a * 262144 + b * 4096 + c * 64 + d
         in (n `div` 65536) `mod` 256
                : (n `div` 256) `mod` 256
                : n `mod` 256
                : go rest
    go [a, b, c] =
        let n = a * 262144 + b * 4096 + c * 64
         in [(n `div` 65536) `mod` 256, (n `div` 256) `mod` 256]
    go [a, b] =
        let n = a * 262144 + b * 4096
         in [(n `div` 65536) `mod` 256]
    go _ = []

generateRandomToken :: IO Text
generateRandomToken = do
    h <- System.IO.openBinaryFile "/dev/urandom" System.IO.ReadMode
    bytes <- BS.hGet h 24
    System.IO.hClose h
    pure $ TE.decodeUtf8 $ B8.concatMap toHex bytes
  where
    toHex c =
        let n = fromEnum c
            hi = n `div` 16
            lo = n `mod` 16
         in B8.pack [hexChar hi, hexChar lo]
    hexChar n
        | n < 10 = toEnum (n + fromEnum '0')
        | otherwise = toEnum (n - 10 + fromEnum 'a')

encodeParam :: Text -> Text
encodeParam = TE.decodeUtf8 . urlEncode True . TE.encodeUtf8

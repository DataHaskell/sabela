{-# LANGUAGE OverloadedStrings #-}

{- | Pure parser and CSP-safe HTML renderer for @dataframe-verify@'s
structured @DATAFRAME_VERIFY_JSON:@ compiler diagnostics.

Lives in @sabela-core@ (ZERO IO) so both the runtime compile handler
('Sabela.Handlers.Compile') and unit tests can consume it directly.
-}
module Sabela.Errors.Verify (
    VerifyViolation (..),
    VerifyWarning (..),
    VerifyReport (..),
    emptyVerifyReport,
    hasVerifyInfo,
    parseVerifyDiagnostics,
    parseVerifySpan,
    verifyToCellErrors,
    renderVerifyViolationsHtml,
    renderVerifyBannerHtml,
) where

import Data.Aeson (FromJSON (..), Value (..), decodeStrict, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR

import Sabela.Model (CellError (..), bareCellError)
import ScriptHs.Compiled (parseLinePragmaTag)

------------------------------------------------------------------------
-- Pure DTOs

data VerifyViolation = VerifyViolation
    { vvFunction :: Text
    , vvSpan :: Maybe Text
    , vvSchema :: Text
    , vvColumn :: Text
    , vvRequired :: Text
    , vvDerived :: Maybe Text
    , vvNote :: Maybe Text
    , vvCounterexample :: [(Text, Text)]
    }
    deriving (Eq, Show)

data VerifyWarning = VerifyWarning
    { vwFunction :: Text
    , vwSpan :: Maybe Text
    , vwFilter :: Text
    , vwMessage :: Text
    }
    deriving (Eq, Show)

data VerifyReport = VerifyReport
    { vrViolations :: [VerifyViolation]
    , vrWarnings :: [VerifyWarning]
    , vrVerified :: [Text]
    }
    deriving (Eq, Show)

emptyVerifyReport :: VerifyReport
emptyVerifyReport = VerifyReport [] [] []

hasVerifyInfo :: VerifyReport -> Bool
hasVerifyInfo r =
    not (null (vrViolations r))
        || not (null (vrWarnings r))
        || not (null (vrVerified r))

------------------------------------------------------------------------
-- JSON decoding for DATAFRAME_VERIFY_JSON: lines

data RawEnvelope
    = EnvViolations [VerifyViolation]
    | EnvWarning VerifyWarning
    | EnvVerified [Text]

instance FromJSON VerifyViolation where
    parseJSON = withObject "VerifyViolation" $ \o -> do
        fn <- o .: "function"
        sp <- o .:? "span"
        sch <- o .: "schema"
        col <- o .: "column"
        req <- o .: "required"
        drv <- o .:? "derived"
        note <- o .:? "note"
        ceVal <- o .:? "counterexample"
        let ce = case ceVal of
                Just (Object km) ->
                    [ (Key.toText k, renderJsonScalar v)
                    | (k, v) <- KM.toList km
                    ]
                _ -> []
        pure (VerifyViolation fn sp sch col req drv note ce)

renderJsonScalar :: Value -> Text
renderJsonScalar (String t) = t
renderJsonScalar (Number n) = T.pack (show n)
renderJsonScalar (Bool True) = "true"
renderJsonScalar (Bool False) = "false"
renderJsonScalar Null = "null"
renderJsonScalar other = T.pack (show other)

instance FromJSON VerifyWarning where
    parseJSON = withObject "VerifyWarning" $ \o ->
        VerifyWarning
            <$> o .: "function"
            <*> o .:? "span"
            <*> o .: "filter"
            <*> o .: "message"

instance FromJSON RawEnvelope where
    parseJSON = withObject "VerifyEnvelope" $ \o -> do
        kind <- (o .: "kind" :: Parser Text)
        case kind of
            "violations" -> EnvViolations <$> o .: "violations"
            "warning" -> EnvWarning <$> parseJSON (Object o)
            "verified" -> EnvVerified <$> o .: "functions"
            other -> fail ("unknown dataframe-verify kind: " <> T.unpack other)

jsonPrefix :: Text
jsonPrefix = "DATAFRAME_VERIFY_JSON:"

-- | Extract and parse all @DATAFRAME_VERIFY_JSON:@ lines from raw GHC output.
parseVerifyDiagnostics :: Text -> VerifyReport
parseVerifyDiagnostics raw =
    foldl addEnv emptyVerifyReport (mapMaybe parseLine (T.lines raw))
  where
    parseLine line =
        case T.breakOn jsonPrefix line of
            (_, rest)
                | T.null rest -> Nothing
                | otherwise ->
                    let payload = T.strip (T.drop (T.length jsonPrefix) rest)
                     in decodeStrict (TE.encodeUtf8 payload)

    addEnv r (EnvViolations vs) = r{vrViolations = vrViolations r ++ vs}
    addEnv r (EnvWarning w) = r{vrWarnings = vrWarnings r ++ [w]}
    addEnv r (EnvVerified fns) = r{vrVerified = vrVerified r ++ fns}

------------------------------------------------------------------------
-- Mapping SrcSpans back to Sabela cells

-- | Parse @"<fileOrCellTag>:<line>:<col>"@ into @(Maybe cellId, Maybe line, Maybe col)@.
parseVerifySpan :: Text -> (Maybe Int, Maybe Int, Maybe Int)
parseVerifySpan sp =
    case reverse (T.splitOn ":" sp) of
        (colTxt : lineTxt : revFile)
            | not (null revFile) ->
                let filePart = T.intercalate ":" (reverse revFile)
                    mCid = parseLinePragmaTag filePart
                    mLine = parsePos lineTxt
                    mCol = parsePos colTxt
                 in (mCid, mLine, mCol)
        _ -> (Nothing, Nothing, Nothing)
  where
    parsePos t = case TR.decimal t of
        Right (n, rest) | T.null rest -> Just n
        _ -> Nothing

-- | Group violations by Sabela cell ID (plus loose violations with no cell tag).
verifyToCellErrors :: VerifyReport -> (M.Map Int [CellError], [CellError], M.Map Int [VerifyViolation], [VerifyViolation])
verifyToCellErrors rep =
    foldr step (M.empty, [], M.empty, []) (vrViolations rep)
  where
    step v (perErr, looseErr, perViol, looseViol) =
        let (mCid, mLine, mCol) = maybe (Nothing, Nothing, Nothing) parseVerifySpan (vvSpan v)
            ce = bareCellError mLine mCol (formatViolationText v)
         in case mCid of
                Just cid ->
                    ( M.insertWith (++) cid [ce] perErr
                    , looseErr
                    , M.insertWith (++) cid [v] perViol
                    , looseViol
                    )
                Nothing ->
                    ( perErr
                    , ce : looseErr
                    , perViol
                    , v : looseViol
                    )

formatViolationText :: VerifyViolation -> Text
formatViolationText v =
    T.intercalate
        "\n"
        ( [ "Refinement violation in " <> vvFunction v <> " (" <> vvSchema v <> "." <> vvColumn v <> ")"
          , "  Required: " <> vvRequired v
          ]
            ++ maybe [] (\d -> ["  Derived:  " <> vvColumn v <> " = " <> d]) (vvDerived v)
            ++ maybe [] (\n -> ["  Note:     " <> n]) (vvNote v)
        )

------------------------------------------------------------------------
-- CSP-safe inline HTML renderers (zero <script>, zero inline event handlers)

renderVerifyViolationsHtml :: [VerifyViolation] -> Text
renderVerifyViolationsHtml [] = ""
renderVerifyViolationsHtml vs =
    "<div class=\"df-verify-card df-verify-fail\" style=\"border:1px solid #d9534f;border-radius:6px;padding:10px 12px;margin:6px 0;background:#fff5f5;font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:12px;\">"
        <> "<div style=\"font-weight:600;color:#b52b27;margin-bottom:6px;\">&#10007; Refinement verification failed ("
        <> T.pack (show (length vs))
        <> " violation"
        <> (if length vs == 1 then "" else "s")
        <> ")</div>"
        <> T.concat (map renderOneViolation vs)
        <> "</div>"

renderOneViolation :: VerifyViolation -> Text
renderOneViolation v =
    "<div style=\"border-top:1px solid #f0c2c0;padding-top:6px;margin-top:6px;\">"
        <> "<div><strong>"
        <> escHtml (vvFunction v)
        <> "</strong> &mdash; <code>"
        <> escHtml (vvSchema v)
        <> "."
        <> escHtml (vvColumn v)
        <> "</code></div>"
        <> "<div style=\"margin-top:2px;\">Required: <code>"
        <> escHtml (vvRequired v)
        <> "</code></div>"
        <> maybe
            ""
            (\d -> "<div>Derived: <code>" <> escHtml (vvColumn v) <> " = " <> escHtml d <> "</code></div>")
            (vvDerived v)
        <> maybe
            ""
            (\n -> "<div style=\"color:#666;margin-top:2px;\">" <> escHtml n <> "</div>")
            (vvNote v)
        <> renderCounterexampleTable (vvCounterexample v)
        <> "</div>"

renderCounterexampleTable :: [(Text, Text)] -> Text
renderCounterexampleTable [] = ""
renderCounterexampleTable pairs =
    "<div style=\"margin-top:6px;\"><div style=\"font-size:11px;color:#8a1f1c;margin-bottom:3px;\">Adversarial counterexample row (Z3):</div>"
        <> "<table style=\"border-collapse:collapse;font-size:11px;background:#fff;\"><thead><tr>"
        <> T.concat
            [ "<th style=\"border:1px solid #e0b4b4;padding:3px 7px;text-align:left;background:#fdeaea;\">"
                <> escHtml k
                <> "</th>"
            | (k, _) <- pairs
            ]
        <> "</tr></thead><tbody><tr>"
        <> T.concat
            [ "<td style=\"border:1px solid #e0b4b4;padding:3px 7px;\">"
                <> escHtml val
                <> "</td>"
            | (_, val) <- pairs
            ]
        <> "</tr></tbody></table></div>"

renderVerifyBannerHtml :: [Text] -> [VerifyWarning] -> Maybe Text
renderVerifyBannerHtml [] [] = Nothing
renderVerifyBannerHtml fns warns =
    Just $
        "<div class=\"df-verify-banner\" style=\"font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:12px;margin:4px 0;\">"
            <> ( if null fns
                    then ""
                    else
                        "<div style=\"display:inline-block;padding:3px 8px;border-radius:4px;background:#edf7ed;border:1px solid #81c784;color:#1e4620;margin-right:6px;\">&#10003; Verified by Z3: <code>"
                            <> escHtml (T.intercalate ", " fns)
                            <> "</code></div>"
               )
            <> T.concat (map renderWarning warns)
            <> "</div>"
  where
    renderWarning w =
        "<div style=\"margin-top:4px;padding:6px 10px;border-radius:4px;background:#fff8e1;border:1px solid #f0ad4e;color:#7a4f01;\">&#9888; Dead filter in <strong>"
            <> escHtml (vwFunction w)
            <> "</strong>: <code>"
            <> escHtml (vwFilter w)
            <> "</code> &mdash; "
            <> escHtml (vwMessage w)
            <> "</div>"

escHtml :: Text -> Text
escHtml =
    T.concatMap $ \c -> case c of
        '&' -> "&amp;"
        '<' -> "&lt;"
        '>' -> "&gt;"
        '"' -> "&quot;"
        '\'' -> "&#39;"
        _ -> T.singleton c

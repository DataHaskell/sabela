{-# LANGUAGE OverloadedStrings #-}

{- | The columns of a frame binding, as the kernel reports them to a builder:
their names and types, and enough about what each holds (how many different
values, how many blanks, a few of the values) to choose among them.
-}
module Sabela.Api.Viz.Columns (VizColumns (..), VizValues (..), noColumns) where

import Data.Aeson
import Data.Maybe (fromMaybe)
import Data.Text (Text)

data VizColumns = VizColumns
    { vcBinding :: Text
    , vcCols :: [Text]
    , vcTypes :: [Text]
    , vcError :: Maybe Text
    , vcRows :: Int
    -- ^ Rows in the frame.
    , vcSampled :: Int
    -- ^ Rows the counts below were taken over; fewer than 'vcRows' on a big frame.
    , vcDistinct :: [Int]
    , vcBlanks :: [Int]
    , vcSamples :: [[Text]]
    , vcKeyDistinct :: Maybe Int
    -- ^ Different combinations of the key columns asked about, if any were.
    }
    deriving (Eq, Show)

-- | The reply for a binding that could not be read.
noColumns :: Text -> Text -> VizColumns
noColumns b why = VizColumns b [] [] (Just why) 0 0 [] [] [] Nothing

instance ToJSON VizColumns where
    toJSON c =
        object
            [ "vcBinding" .= vcBinding c
            , "vcCols" .= vcCols c
            , "vcTypes" .= vcTypes c
            , "vcError" .= vcError c
            , "vcRows" .= vcRows c
            , "vcSampled" .= vcSampled c
            , "vcDistinct" .= vcDistinct c
            , "vcBlanks" .= vcBlanks c
            , "vcSamples" .= vcSamples c
            , "vcKeyDistinct" .= vcKeyDistinct c
            ]

instance FromJSON VizColumns where
    parseJSON = withObject "VizColumns" $ \o ->
        VizColumns
            <$> o .: "vcBinding"
            <*> o .: "vcCols"
            <*> o .: "vcTypes"
            <*> o .:? "vcError"
            <*> (fromMaybe 0 <$> o .:? "vcRows")
            <*> (fromMaybe 0 <$> o .:? "vcSampled")
            <*> (fromMaybe [] <$> o .:? "vcDistinct")
            <*> (fromMaybe [] <$> o .:? "vcBlanks")
            <*> (fromMaybe [] <$> o .:? "vcSamples")
            <*> o .:? "vcKeyDistinct"

{- | The different values of one column, with how many rows each has and
their total of a chosen measure, largest total first: what a filter offers
to keep or leave out.
-}
data VizValues = VizValues
    { vvColumn :: Text
    , vvDistinct :: Int
    , vvValues :: [(Text, Int, Double)]
    , vvError :: Maybe Text
    }
    deriving (Eq, Show)

instance ToJSON VizValues where
    toJSON v =
        object
            [ "vvColumn" .= vvColumn v
            , "vvDistinct" .= vvDistinct v
            , "vvValues" .= vvValues v
            , "vvError" .= vvError v
            ]

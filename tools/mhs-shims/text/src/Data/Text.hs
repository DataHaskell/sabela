{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Data.Text (
    Text,
    pack,
    unpack,
    empty,
    singleton,
    null,
    length,
    head,
    tail,
    take,
    drop,
    takeWhile,
    dropWhile,
    dropWhileEnd,
    strip,
    all,
    any,
    filter,
    map,
    concat,
    intercalate,
    lines,
    unlines,
    words,
    unwords,
    isPrefixOf,
    isSuffixOf,
    isInfixOf,
    replace,
    replicate,
    append,
    cons,
    snoc,
    toLower,
    toUpper,
) where

import Data.Char (isSpace)
import qualified Data.Char as C
import qualified Data.List as L
import Data.String (IsString (..))
import Prelude hiding (
    all,
    any,
    concat,
    drop,
    dropWhile,
    filter,
    head,
    length,
    lines,
    map,
    null,
    replicate,
    tail,
    take,
    takeWhile,
    unlines,
    unwords,
    words,
 )
import qualified Prelude as P

newtype Text = Text String
    deriving (Eq, Ord, Show, Read, Semigroup, Monoid)

instance IsString Text where
    fromString = Text

pack :: String -> Text
pack = Text

unpack :: Text -> String
unpack (Text s) = s

empty :: Text
empty = Text ""

singleton :: Char -> Text
singleton c = Text [c]

null :: Text -> Bool
null (Text s) = P.null s

length :: Text -> Int
length (Text s) = P.length s

head :: Text -> Char
head (Text s) = P.head s

tail :: Text -> Text
tail (Text s) = Text (P.tail s)

take :: Int -> Text -> Text
take n (Text s) = Text (P.take n s)

drop :: Int -> Text -> Text
drop n (Text s) = Text (P.drop n s)

takeWhile :: (Char -> Bool) -> Text -> Text
takeWhile p (Text s) = Text (P.takeWhile p s)

dropWhile :: (Char -> Bool) -> Text -> Text
dropWhile p (Text s) = Text (P.dropWhile p s)

dropWhileEnd :: (Char -> Bool) -> Text -> Text
dropWhileEnd p (Text s) = Text (reverse (P.dropWhile p (reverse s)))

strip :: Text -> Text
strip = dropWhile isSpace . dropWhileEnd isSpace

all :: (Char -> Bool) -> Text -> Bool
all p (Text s) = P.all p s

any :: (Char -> Bool) -> Text -> Bool
any p (Text s) = P.any p s

filter :: (Char -> Bool) -> Text -> Text
filter p (Text s) = Text (P.filter p s)

map :: (Char -> Char) -> Text -> Text
map f (Text s) = Text (P.map f s)

concat :: [Text] -> Text
concat xs = Text (P.concat [s | Text s <- xs])

intercalate :: Text -> [Text] -> Text
intercalate (Text sep) xs = Text (L.intercalate sep [s | Text s <- xs])

lines :: Text -> [Text]
lines (Text s) = P.map Text (P.lines s)

unlines :: [Text] -> Text
unlines xs = Text (P.unlines [s | Text s <- xs])

words :: Text -> [Text]
words (Text s) = P.map Text (P.words s)

unwords :: [Text] -> Text
unwords xs = Text (P.unwords [s | Text s <- xs])

isPrefixOf :: Text -> Text -> Bool
isPrefixOf (Text a) (Text b) = L.isPrefixOf a b

isSuffixOf :: Text -> Text -> Bool
isSuffixOf (Text a) (Text b) = L.isSuffixOf a b

isInfixOf :: Text -> Text -> Bool
isInfixOf (Text a) (Text b) = L.isInfixOf a b

replace :: Text -> Text -> Text -> Text
replace (Text needle) (Text repl) (Text hay)
    | P.null needle = Text hay
    | otherwise = Text (go hay)
  where
    nLen = P.length needle
    go [] = []
    go s@(c : cs)
        | L.isPrefixOf needle s = repl ++ go (P.drop nLen s)
        | otherwise = c : go cs

replicate :: Int -> Text -> Text
replicate n (Text s) = Text (P.concat (P.replicate n s))

append :: Text -> Text -> Text
append (Text a) (Text b) = Text (a ++ b)

cons :: Char -> Text -> Text
cons c (Text s) = Text (c : s)

snoc :: Text -> Char -> Text
snoc (Text s) c = Text (s ++ [c])

toLower :: Text -> Text
toLower (Text s) = Text (P.map C.toLower s)

toUpper :: Text -> Text
toUpper (Text s) = Text (P.map C.toUpper s)

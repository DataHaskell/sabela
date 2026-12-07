{- | Splits quasiquote bodies into literal chunks and @#{expr}@ interpolations,
tracking source positions for compile-time diagnostics.
-}
module Sabela.Notebook.Quote.Interpolate (
    Pos (..),
    Segment (..),
    advancePos,
    advanceStr,
    fmtPos,
    takeSplice,
    splitInterpolations,
) where

data Pos = Pos
    { posLine :: !Int
    , posCol :: !Int
    }
    deriving (Eq, Show)

data Segment
    = LitSeg !Pos !String
    | SpliceSeg !Pos !String
    deriving (Eq, Show)

advancePos :: Pos -> Char -> Pos
advancePos (Pos l _) '\n' = Pos (l + 1) 1
advancePos (Pos l c) _ = Pos l (c + 1)

advanceStr :: Pos -> String -> Pos
advanceStr = foldl advancePos

fmtPos :: Pos -> String
fmtPos (Pos l c) = "line " ++ show l ++ ", col " ++ show c

takeSplice :: Pos -> String -> Either String (String, Pos, String)
takeSplice start = takeBalanced 0 start ""

{- | Split raw quasiquote text into literal and @#{expr}@ segments. Use @\\#{@
for a literal @#{@.
-}
splitInterpolations :: Pos -> String -> Either String [Segment]
splitInterpolations start = go start start ""
  where
    flush litPos acc = [LitSeg litPos (reverse acc) | not (null acc)]
    go litPos _ acc [] = Right (flush litPos acc)
    go litPos p acc ('\\' : '#' : '{' : rest) =
        let p' = advanceStr p "\\#{"
         in go litPos p' ('{' : '#' : acc) rest
    go litPos p acc ('#' : '{' : rest) =
        case takeBalanced 0 (advanceStr p "#{") "" rest of
            Left err -> Left err
            Right (expr, pAfter, rest') ->
                let segs = flush litPos acc ++ [SpliceSeg p expr]
                 in (segs ++) <$> go pAfter pAfter "" rest'
    go litPos p acc (c : rest) =
        go litPos (advancePos p c) (c : acc) rest

takeBalanced ::
    Int -> Pos -> String -> String -> Either String (String, Pos, String)
takeBalanced _ p _ [] =
    Left ("unclosed #{...} interpolation starting before line " ++ show (posLine p))
takeBalanced 0 p acc ('}' : rest) = Right (reverse acc, advancePos p '}', rest)
takeBalanced d p acc ('{' : rest) = takeBalanced (d + 1) (advancePos p '{') ('{' : acc) rest
takeBalanced d p acc ('}' : rest) = takeBalanced (d - 1) (advancePos p '}') ('}' : acc) rest
takeBalanced d p acc ('"' : rest) =
    case takeStrLit (advancePos p '"') "\"" rest of
        Left err -> Left err
        Right (lit, p', rest') -> takeBalanced d p' (reverse lit ++ acc) rest'
takeBalanced d p acc ('\'' : '\\' : c : '\'' : rest) =
    let chunk = ['\'', '\\', c, '\'']
     in takeBalanced d (advanceStr p chunk) (reverse chunk ++ acc) rest
takeBalanced d p acc ('\'' : c : '\'' : rest)
    | c /= '\'' =
        let chunk = ['\'', c, '\'']
         in takeBalanced d (advanceStr p chunk) (reverse chunk ++ acc) rest
takeBalanced d p acc (c : rest) = takeBalanced d (advancePos p c) (c : acc) rest

takeStrLit :: Pos -> String -> String -> Either String (String, Pos, String)
takeStrLit p _ [] = Left ("unclosed string literal inside #{...} at line " ++ show (posLine p))
takeStrLit p acc ('\\' : c : rest) = takeStrLit (advanceStr p ['\\', c]) (c : '\\' : acc) rest
takeStrLit p acc ('"' : rest) = Right (reverse ('"' : acc), advancePos p '"', rest)
takeStrLit p acc (c : rest) = takeStrLit (advancePos p c) (c : acc) rest

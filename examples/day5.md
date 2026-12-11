```haskell
instructions <- fmap words (readFile "../../aoc/05/input.txt")

print instructions
```

> <!-- scripths:mime text/plain -->
> ["[*7]","[*9]","[bksp]","[0->9]","[/3]","[1->9]","[oct]","[3]","[5]"]

```haskell
import Data.Char
import Numeric (showOct)

data Instruction = Append Int
                  | Multiply Int
                  | Divide Int
                  | Replace Int Int
                  | Octal
                  | Backspace
                  deriving (Eq, Show, Ord)
                    
interpret' :: Int -> Instruction -> Int
interpret' n i = case i of
  (Append k) -> n * 10 + k
  (Multiply k) -> n * k
  (Divide k) -> n `div` k
  (Replace j k) -> read @Int (map (\v -> if digitToInt v == j then intToDigit k else v) (show n))
  Octal -> read @Int (showOct n "")
  Backspace -> n `div` 10
  
interpret :: Int -> [Instruction] -> Int
interpret n = foldl' (\acc i -> interpret' acc i) 0
```

```haskell
example :: [Instruction]
example = [Append 9, Multiply 9, Divide 2, Replace 1 9, Octal, Backspace]

example
```

> <!-- scripths:mime text/plain -->
> [Append 9,Multiply 9,Divide 2,Replace 1 9,Octal,Backspace]

```haskell
-- cabal: build-depends: containers
import Data.Containers.ListUtils

solve' :: [Instruction] -> Integer
solve' xs = (sum . nubOrd) [fromIntegral (interpret 0 [x, y, z]) | x <- xs, y <- xs, z <- xs]
```

```haskell
solve' example
```

> <!-- scripths:mime text/plain -->
> 4268

```haskell
-- cabal: build-depends: split
import Data.Char
import Data.List
import Data.List.Split (splitOn)

toInstructions :: [String] -> [Instruction]
toInstructions [] = []
toInstructions (x:xs)
  | x == "[bksp]"           = Backspace : toInstructions xs
  | x == "[oct]"             = Octal : toInstructions xs
  | "->" `isInfixOf` x      = let
                                 x' = map digitToInt (filter isDigit x)
                              in Replace (x' !! 0) (x' !! 1) : toInstructions xs
  | '/' `elem` x            = Divide (read (filter isDigit x)) : toInstructions xs
  | '*' `elem` x            = Multiply (read (filter isDigit x)) : toInstructions xs
  | otherwise               = Append (read (filter isDigit x)) : toInstructions xs
```

```haskell
parsedInstructions = toInstructions instructions
```

```haskell
solve' parsedInstructions
```

> <!-- scripths:mime text/plain -->
> 22560

```haskell
clip :: Int -> Int -> Int
clip n x = if n >= 10000 then x else n
  
interpret'' :: Int -> [Instruction] -> Int
interpret'' n = foldl' (\acc i -> clip (interpret' acc i) acc) 0
```

```haskell
:t cycle
```

> <!-- scripths:mime text/plain -->
> cycle
>   :: ghc-internal:GHC.Internal.Stack.Types.HasCallStack => [a] -> [a]

```haskell
import qualified Data.Set as S

graphSearch :: [Instructions] -> Int
graphSearch xs = go [Backspace] S.empty
  where
    go [] acc = acc
    go frontier acc = let
                        res = zipWith (<>) (cycle frontier) xs
                      in if res ==
```

New text

<!-- sabela:cell -->

New text

<!-- sabela:cell -->

New textNew text

<!-- sabela:cell -->

New text

<!-- sabela:cell -->

New text

<!-- sabela:cell -->

New text

<!-- sabela:cell -->

# examples/day5

```haskell
putStrLn "Hello!"
```

> <!-- scripths:mime text/plain -->
> Hello!

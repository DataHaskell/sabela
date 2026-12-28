# Reactive basics

Change `n` below and run the cell. Any cell that depends on `n` will re-run automatically.

```haskell
n = 10 :: Int
```

```haskell
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)
take n fibs
```

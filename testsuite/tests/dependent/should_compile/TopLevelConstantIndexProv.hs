{-# LANGUAGE DependentTypes #-}

-- Provider for TopLevelConstantIndex: exports a top-level constant and
-- retained functions that take a Nat index.
module TopLevelConstantIndexProv where

data Nat = Z | S Nat

data Res (n :: Nat) where
    Res :: Res n

two :: Nat
two = S (S Z)

count :: foreach (n :: Nat) -> Int
count Z = 0
count (S n) = 1 + count n

index :: foreach (n :: Nat) -> Res n
index _ = Res

{-# NOINLINE indexNoInline #-}
indexNoInline :: foreach (n :: Nat) -> Res n
indexNoInline _ = Res

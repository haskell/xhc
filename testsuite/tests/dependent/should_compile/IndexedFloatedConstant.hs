{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- At -O1 the simplifier floats the constant `S Z` out of `size` to a
-- top-level binding without type lambdas. The table must still exist.
module IndexedFloatedConstant (Nat (..), T (..), size (..)) where

data Nat = Z | S Nat

data T (n :: Nat) where
  A :: Nat -> T n
  B :: T n -> T n

size :: forall {n :: Nat}. T n -> Nat
size (A _) = S Z
size (B t) = S (size t)

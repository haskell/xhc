{-# LANGUAGE DependentTypes #-}

-- Two functions with the same body. At -O1 CSE makes countR an alias of
-- sizeR, and countRU an alias of sizeRU. The rows of an alias come from
-- desugared Core.
module DesugaredRowsCseLib where

data Nat = Z | S Nat

data R (n :: Nat) where
  RLeaf :: R n
  RNode :: foreach (k :: Nat) -> R n -> R n

sizeR, countR :: forall {n :: Nat}. R n -> Nat
sizeR RLeaf = Z
sizeR (RNode _ t) = S (sizeR t)
countR RLeaf = Z
countR (RNode _ t) = S (countR t)

data RU where
  RULeaf :: RU
  RUNode :: foreach (k :: Nat) -> RU -> RU

sizeRU, countRU :: RU -> Nat
sizeRU RULeaf = Z
sizeRU (RUNode _ t) = S (sizeRU t)
countRU RULeaf = Z
countRU (RUNode _ t) = S (countRU t)

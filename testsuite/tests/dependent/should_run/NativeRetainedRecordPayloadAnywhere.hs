{-# LANGUAGE DependentTypes, ListTuplePuns #-}
-- A retained record whose payload mentions the first field inside a pair
-- and inside a list.
module Main where

import GHC.List (List)

data Nat = Z | S Nat

toInt :: Nat -> Int
toInt Z = 0
toInt (S n) = 1 + toInt n

data Vec a (n :: Nat) where
  VNil :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

vlen :: Vec a n -> Int
vlen VNil = 0
vlen (VCons _ xs) = 1 + vlen xs

data Table = Table
  { width :: Nat
  , header :: (Vec Char width, Bool)
  , rows :: List (Vec Int width)
  }

t0 :: Table
t0 = Table (S (S Z)) (VCons 'a' (VCons 'b' VNil), True)
           [VCons 1 (VCons 2 VNil), VCons 3 (VCons 4 VNil)]

headerWidth :: Table -> Int
headerWidth t = case header t of (v, _) -> vlen v

rowWidths :: Table -> List Int
rowWidths t = map vlen (rows t)

main = do
  print (toInt (width t0))
  print (headerWidth t0)
  print (snd (header t0))
  print (rowWidths t0)
  print (rowWidths (t0 { width = S Z, header = (VCons 'c' VNil, False), rows = [VCons 7 VNil] }))

{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Check that structural recursion over multiple retained foreach arguments
-- is recognized as total by the totality checker.
module TotalityForeachSubterm where

import Data.Kind (Type)
import GHC.List (List)

data N = Z | S N

data P :: N -> List N -> Type where
  PN :: P n []
  PZ :: P Z (x : xs)
  PS :: P n xs -> P (S n) (x : xs)

f1 :: foreach (p :: N) (xs :: List N) -> P p xs
f1 _     []       = PN
f1 Z     (_ : _)  = PZ
f1 (S p) (_ : xs) = PS (f1 p xs)

f2 :: foreach (p :: N) (xs :: List N) -> P p xs
f2 p xs = case xs of
  []      -> PN
  _ : xs' -> case p of
    Z    -> PZ
    S p' -> PS (f2 p' xs')

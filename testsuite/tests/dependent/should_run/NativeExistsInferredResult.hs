{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)
import GHC.Tuple (Unit)
import GHC.Types (List)

-- An unsigned binding whose result is an implicit existential package
-- generalises to a function type with that package as its result (draft
-- proposal #473, "Type inference" item 6 and Examples item 5).

data Nat = Z | S Nat

type Vec :: Nat -> Type -> Type
data Vec n a where
  VNil :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (VCons _ xs) = 1 + vlen xs

fromList :: List a -> exists n. Vec n a
fromList [] = VNil
fromList (x : xs) = VCons x (fromList xs)

f xs = fromList xs

lam = \xs -> fromList xs

alts xs = case xs of
  [] -> fromList []
  _  -> fromList xs

g :: List a -> exists m. Vec m a
g = f

main :: IO Unit
main = do
  print (vlen (f "abc"), vlen (f [True]))
  print (vlen (lam "ab"), vlen (alts "abcd"), vlen (alts ""))
  print (vlen (g [1, 2, 3 :: Int]))

{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)
import GHC.Tuple (Tuple2, Unit)

-- Draft proposal #523 reads `let Pr a = ty in body` in a type as a synonym
-- with parameters. The product pattern of a type-level let needs parentheses.

data Nat = Z | S Nat

type Vec :: Nat -> Type -> Type
data Vec n a where
  VNil :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Grid = Grid Nat Nat

f :: let Pr a = Tuple2 a a in Pr Int -> Int
f (x, y) = x + y

vhead :: let V (n :: Nat) b = Vec (S n) b in V Z Char -> Char
vhead (VCons c _) = c

g :: Pr Bool -> Bool where
  Pr a = Tuple2 a a
g (p, q) = p && q

type Swap a b = let P x y = Tuple2 y x in P a b

type Rows (grid :: Grid) = let (Grid rows _) = grid in rows

rows :: Vec (Rows ('Grid (S Z) Z)) Int -> Int
rows (VCons x VNil) = x

main :: IO Unit
main = do
  print (f (1, 2), vhead (VCons 'q' VNil), g (True, True))
  print (('x', True) :: Swap Bool Char, rows (VCons 7 VNil))

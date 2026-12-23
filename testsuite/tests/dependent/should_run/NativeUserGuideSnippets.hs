{-# LANGUAGE DependentTypes, OverloadedRecordDot #-}
module Main where

-- Snippets of the DependentTypes section of the User's Guide, as written there.

import GHC.Exists
import GHC.Sigma (Sigma (Pair), first, second)
import GHC.Tuple (Tuple2, Unit)

showPacked :: (exists a | Tuple2 a (a -> String)) -> String
showPacked (Pack @a (x, render)) = render (x :: a)

packedInt :: exists a | Tuple2 a (a -> String)
packedInt = Pack @Int (42, show)

type PairUp a = let b = Maybe a in Tuple2 b b

pairUp :: PairUp Int
pairUp = (Just 1, Just 2)

data Nat = Z | S Nat

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

len :: Vec a n -> Int
len VNil = 0
len (VCons _ xs) = 1 + len xs

natToInt :: Nat -> Int
natToInt Z = 0
natToInt (S n) = 1 + natToInt n

pkg :: Sigma Nat (\n -> Vec Char n)
pkg = Pair (S (S Z)) (VCons 'x' (VCons 'y' VNil))

headSum :: foreach (n :: Nat) -> Tuple2 Int Int -> Vec Int n -> Int
headSum n (u, v) tailVec =
  let type PairOf a = Tuple2 a a
      pair :: PairOf Int
      pair = (u, v)
      combined :: LocalVec Int
      combined = VCons (fst pair + snd pair) tailVec
  in case combined of
       VCons total _ -> total
  where
    type LocalVec b = Vec b (S n)

main :: IO Unit
main = do
  putStrLn (showPacked packedInt)
  print (fst pairUp)
  print (natToInt pkg.first, len pkg.second)
  print (headSum (S Z) (1, 2) (VCons 10 VNil))

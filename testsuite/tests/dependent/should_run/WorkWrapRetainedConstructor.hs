{-# LANGUAGE DependentTypes #-}

-- Exercise partial worker/wrapper on retained-field constructors (custom and
-- Sigma) and vacuous absent foreach arguments under -O2 -dcore-lint -dstg-lint.
module Main (main) where

import Data.Kind (Type)
import GHC.Sigma (Sigma (Pair))
import Prelude (IO, Int, print, (+), (-))

data Nat = Z | S Nat

type Vec :: Type -> Nat -> Type
data Vec a n where
  VNil  :: Vec a Z
  VCons :: !a -> !(Vec a n) -> Vec a (S n)

sumVec :: Vec Int n -> Int
sumVec VNil         = 0
sumVec (VCons x xs) = x + sumVec xs

data Box where
  MkBox :: foreach (n :: Nat) -> Vec Int n -> Int -> Box

{-# NOINLINE boxLoop #-}
boxLoop :: Int -> Box -> Int
boxLoop 0 (MkBox _ v acc) = sumVec v + acc
boxLoop k (MkBox n v acc) = boxLoop (k - 1) (MkBox n v (acc + 3))

{-# NOINLINE sigmaLoop #-}
sigmaLoop :: Int -> Sigma Nat (\n -> Vec Int n) -> Int -> Int
sigmaLoop 0 (Pair _ v) acc = sumVec v + acc
sigmaLoop k (Pair n v) acc = sigmaLoop (k - 1) (Pair n v) (acc + 2)

{-# NOINLINE vacuousLoop #-}
vacuousLoop :: Int -> foreach (n :: Nat) -> Int -> Int
vacuousLoop 0 _ acc = acc
vacuousLoop k n acc = vacuousLoop (k - 1) n (acc + 4)

main :: IO ()
main = do
  let v3 = VCons 10 (VCons 20 (VCons 30 VNil))
      n3 = S (S (S Z))
      r1 = boxLoop 4 (MkBox n3 v3 5)
      r2 = sigmaLoop 5 (Pair n3 v3) 10
      r3 = vacuousLoop 6 (S Z) 1
  print (r1, r2, r3)

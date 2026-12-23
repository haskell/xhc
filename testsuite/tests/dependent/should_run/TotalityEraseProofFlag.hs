{-# LANGUAGE DependentTypes, GADTs #-}

-- Check that -fno-erase-total-proofs disables proven-total proof erasure at
-- -O2, preserving partial-spine strictness matching -O0.
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     m = m
plus (S n) m = S (plus n m)

{-# TOTAL plusZeroR #-}
{-# NOINLINE plusZeroR #-}
plusZeroR :: foreach (n :: Nat) -> plus n Z :~: n
plusZeroR Z     = Refl
plusZeroR (S k) = case plusZeroR k of Refl -> Refl

{-# NOINLINE useProof #-}
useProof :: foreach (n :: Nat) -> Int
useProof n = case plusZeroR n of Refl -> 42

main :: IO ()
main = do
  r <- try @ErrorCall (evaluate (useProof (S (error "TailDemanded"))))
  putStrLn $ case r of
    Left _  -> "TailDemanded"
    Right n -> "Erased " ++ show n

{-# LANGUAGE DependentTypes, GADTs #-}

-- Check that warning flags such as -Wnon-total-bindings never attach in-memory
-- totality verdicts or alter runtime code generation (proof erasure) when
-- neither TOTAL pragmas nor -fwrite-totality are enabled.
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     m = m
plus (S n) m = S (plus n m)

{-# NOINLINE plusZeroR #-}
plusZeroR :: foreach (n :: Nat) -> plus n Z :~: n
plusZeroR Z     = Refl
plusZeroR (S k) = case plusZeroR k of Refl -> Refl

{-# NOINLINE useProof #-}
useProof :: foreach (n :: Nat) -> Int
useProof n = case plusZeroR n of Refl -> 42

{-# PARTIAL main #-}
main :: IO ()
main = do
  r <- try @ErrorCall (evaluate (useProof (S (error "TailDemanded"))))
  putStrLn $ case r of
    Left _  -> "TailDemanded"
    Right n -> "Erased " ++ show n

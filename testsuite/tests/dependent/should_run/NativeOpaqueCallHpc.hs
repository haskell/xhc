{-# LANGUAGE DependentTypes, GADTs, DataKinds #-}
-- Check opaque call refinement, source-call refinement, and optional let
-- bindings under -fhpc.
module Main where

import Control.Monad (unless)
import Trace.Hpc.Mix (Mix(..), readMix)
import Trace.Hpc.Reflect (examineTix)
import Trace.Hpc.Tix (Tix(..), TixModule(..))

data Nat = Z | S Nat deriving (Eq, Show)

data Vec a (n :: Nat) where
  VNil  :: Vec a Z
  VCons :: a -> Vec a n -> Vec a (S n)

add :: Nat -> Nat -> Nat
add Z m = m
add (S n) m = S (add n m)

replicateVec :: forall a. foreach (n :: Nat) -> a -> Vec a n
replicateVec Z _ = VNil
replicateVec (S n) x = VCons x (replicateVec n x)

vecSum :: forall (n :: Nat). Vec Int n -> Int
vecSum VNil = 0
vecSum (VCons x xs) = x + vecSum xs

refineCall :: foreach (f :: Nat -> Nat) -> foreach (n :: Nat) -> Vec Int (f n)
refineCall f n = case f n of
  Z   -> VNil
  S k -> VCons 10 (replicateVec k 10)
{-# NOINLINE refineCall #-}

refineCallNested :: foreach (f :: Nat -> Nat) -> foreach (n :: Nat) -> Vec Int (f (S n))
refineCallNested f n = case f (S n) of
  Z   -> VNil
  S k -> VCons 100 (replicateVec k 100)
{-# NOINLINE refineCallNested #-}

refineCurried :: foreach (g :: Nat -> Nat -> Nat) -> foreach (n :: Nat) -> foreach (m :: Nat) -> Vec Int (g (S n) m)
refineCurried g n m = case g (S n) m of
  Z   -> VNil
  S k -> VCons 5 (replicateVec k 5)
{-# NOINLINE refineCurried #-}

refineSource :: foreach (n :: Nat) -> foreach (m :: Nat) -> Vec Int (add n m)
refineSource n m = case add n m of
  Z   -> VNil
  S k -> VCons 7 (replicateVec k 7)
{-# NOINLINE refineSource #-}

optLetHpc :: foreach (n :: Nat) -> foreach (m :: Nat) -> Int
optLetHpc n m =
  let k = add n m
  in vecSum (replicateVec k 4)
{-# NOINLINE optLetHpc #-}

main :: IO ()
main = do
  let n1 = S Z
      n2 = S (S Z)
      inc :: Nat -> Nat
      inc x = S x
      idNat :: Nat -> Nat
      idNat x = x
      myAdd :: Nat -> Nat -> Nat
      myAdd a b = add a b
      res = ( vecSum (refineCall inc n1)
            , vecSum (refineCallNested idNat n1)
            , vecSum (refineCurried myAdd n1 n2)
            , vecSum (refineSource n1 n2)
            , optLetHpc n1 n2
            )
  print res
  Tix mods <- examineTix
  case [ tm | tm@(TixModule name _ _ _) <- mods, name == "Main" ] of
    [tm@(TixModule _ _ _ counts)] -> do
      Mix _ _ _ _ entries <- readMix [".hpc"] (Right tm)
      let hitCount = length (filter (> 0) counts)
      unless (length entries == length counts && hitCount > 10) $
        fail ("Unexpected HPC ticks: entries=" ++ show (length entries) ++ " hit=" ++ show hitCount)
      putStrLn "HPC_OK"
    _ -> fail "Missing Main TixModule"

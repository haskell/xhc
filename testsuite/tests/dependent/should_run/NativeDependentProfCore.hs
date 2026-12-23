{-# LANGUAGE DependentTypes, GADTs, DataKinds #-}
-- Native dependent Core definitions with manual SCCs in retained operands and
-- dependent case scrutinees.
module NativeDependentProfCore
  ( Nat(..)
  , Vec(..)
  , add
  , replicateVec
  , vecSum
  , sccRetainedArg
  , refineCall
  , refineCallNested
  , refineSource
  , packUnpack
  , runProfCore
  ) where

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

sccRetainedArg :: foreach (n :: Nat) -> foreach (m :: Nat) -> Int
sccRetainedArg n m =
  {-# SCC "outer_scc" #-}
  vecSum (replicateVec ({-# SCC "arg_add" #-} add ({-# SCC "arg_sn" #-} S n) m) 11)
{-# NOINLINE sccRetainedArg #-}

refineCall :: foreach (f :: Nat -> Nat) -> foreach (n :: Nat) -> Vec Int (f n)
refineCall f n = case {-# SCC "scrut_call" #-} f n of
  Z   -> VNil
  S k -> VCons 5 (replicateVec k 5)
{-# NOINLINE refineCall #-}

refineCallNested :: foreach (f :: Nat -> Nat) -> foreach (n :: Nat) -> Vec Int (f (S n))
refineCallNested f n = case f (S n) of
  Z   -> VNil
  S k -> VCons 7 (replicateVec k 7)
{-# NOINLINE refineCallNested #-}

refineSource :: foreach (n :: Nat) -> foreach (m :: Nat) -> Vec Int (add n m)
refineSource n m = case {-# SCC "scrut_src" #-} add n m of
  Z   -> VNil
  S k -> VCons 3 (replicateVec k 3)
{-# NOINLINE refineSource #-}

data Packed a where
  MkPacked :: foreach (n :: Nat) -> Vec a n -> Packed a

packUnpack :: foreach (n :: Nat) -> Int
packUnpack n =
  case {-# SCC "pack_scc" #-} MkPacked n (replicateVec n 4) of
    MkPacked _ v -> vecSum v
{-# NOINLINE packUnpack #-}

runProfCore :: (Int, Int, Int, Int, Int)
runProfCore =
  let n1 = S Z
      n2 = S (S Z)
      inc :: Nat -> Nat
      inc x = S x
  in ( sccRetainedArg n1 n2
     , vecSum (refineCall inc n1)
     , vecSum (refineCallNested inc n1)
     , vecSum (refineSource n1 n2)
     , packUnpack n2
     )

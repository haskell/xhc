{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, FlexibleContexts, GADTs, ImpredicativeTypes, LinearTypes, Modifiers, RankNTypes, ScopedTypeVariables, TypeApplications #-}
-- Regression test: TypeMapX tm_depfun must key on idMult so a linear (%1)
-- retained function dictionary cannot satisfy an unrestricted (%Many) Wanted.
module DepFunMultDictMapFail where

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

class C a where
  tag :: Int

use :: forall a. C a => Int
use = tag @a

bad :: (C (foreach (n %1 :: Nat) -> Vec n Int), C Int) => Int
bad = use @(foreach (n :: Nat) -> Vec n Int)

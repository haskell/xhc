{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
module NativeForEachQuantConstraintConFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

class NoInst a b where
  noInst :: a -> b -> Int

-- Implicit parameter inside a quantified constraint on a retained constructor stays rejected.
data BadIPBox where
  MkBadIPBox :: foreach (n :: Nat) -> (forall a. (?x :: Int) => NoInst a (Vec n a)) => Vec n Int -> BadIPBox

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
module NativeForEachQuantConstraintSigFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

class NoInst a b where
  noInst :: a -> b -> Int

-- Visible forall in a quantified constraint under foreach stays rejected.
badVisibleForall :: foreach (n :: Nat) -> (forall a -> NoInst a (Vec n a)) => Vec n Int -> Int
badVisibleForall _ _ = 0

{-# LANGUAGE DependentTypes #-}
module Data.Nat.Dependent.Properties
  ( eqNatRefl
  , plusZero
  ) where

import Data.Nat.Dependent (Nat (..), eqNat (..), plus (..))
import Data.Type.Equality ((:~:) (Refl))
import Prelude (Bool (True))

eqNatRefl :: foreach (n :: Nat) -> eqNat n n :~: True
eqNatRefl Zero     = Refl
eqNatRefl (Succ n) = eqNatRefl n

plusZero :: foreach (n :: Nat) -> plus n Zero :~: n
plusZero Zero     = Refl
plusZero (Succ n) = case plusZero n of Refl -> Refl

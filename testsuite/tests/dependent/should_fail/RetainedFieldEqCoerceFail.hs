{-# LANGUAGE DependentTypes #-}
-- The parameters of a constructor with an equality context after its fields
-- have nominal roles, so coerce cannot change them.
module RetainedFieldEqCoerceFail where

import Data.Coerce (coerce)

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

data CmpB (m :: Nat) (n :: Nat) where
  LTNatB :: foreach (z :: Nat) -> (n ~ plus m (S z)) => CmpB m n

bad :: CmpB Z (S Z) -> CmpB (S Z) Z
bad = coerce

{-# LANGUAGE DependentTypes #-}
-- An unmatchable function is rejected at a matchable arrow of a promoted
-- data constructor field.
-- See Note [Matchability forgetfulness in visible type applications]
-- in GHC.Tc.Gen.HsType.
module PromotedConFieldForgetBad where

import GHC.Matchability (M, U)

data Nat = Z | S Nat

succN :: Nat -> Nat
succN n = S n

data W where
  MkW :: forall (f :: Nat %M -> Nat) -> W

type BadFunction = MkW succN

type BadVar (g :: Nat %U -> Nat) = MkW g

-- | The first arrow can forget M, but the second arrow needs U to M.
data W2 where
  MkW2 :: forall (f :: Nat %U -> Nat %M -> Nat) -> W2

type BadLater (g :: Nat %M -> Nat %U -> Nat) = MkW2 g

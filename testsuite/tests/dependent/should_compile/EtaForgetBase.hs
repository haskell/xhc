{-# LANGUAGE DependentTypes #-}
-- Definitions for the EtaForget tests. A matchable function at an
-- unmatchable arrow becomes an eta family. See Note [Matchability
-- forgetfulness in visible type applications] in GHC.Tc.Gen.HsType.
module EtaForgetBase where

data Nat = Z | S Nat | T Nat | P Nat Nat

data F (n :: Nat) where
  FLeaf :: F n
  FNode :: foreach (g :: Nat -> Nat) -> F n -> F n

applyF :: forall {n :: Nat}. F n -> Nat
applyF FLeaf = Z
applyF (FNode g _) = g Z

k :: (Nat -> Nat) -> Bool -> Nat
k f True = f Z
k _ False = Z

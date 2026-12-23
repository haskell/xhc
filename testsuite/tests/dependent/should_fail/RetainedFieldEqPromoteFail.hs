{-# LANGUAGE DependentTypes #-}
-- A constructor with a class constraint after its fields cannot be promoted,
-- because a kind cannot contain class constraints (GHC Proposal #547).
module RetainedFieldEqPromoteFail where

data Nat = Z | S Nat

data C a where
  MkC :: foreach (n :: Nat) -> Show a => C a

type X = 'MkC 'Z

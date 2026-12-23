{-# LANGUAGE DependentTypes #-}
module PromotedConFieldNoDepLib where

data Nat = Z | S Nat

data F (n :: Nat) where
  FLeaf :: F n
  FNode :: foreach (g :: Nat -> Nat) -> F n -> F n

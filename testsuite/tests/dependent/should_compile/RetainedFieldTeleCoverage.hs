{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wincomplete-patterns #-}
-- The coverage checker instantiates constructors with telescope binders
-- between fields: an equality context and an existential type variable.
-- Each missing constructor is reported.
module RetainedFieldTeleCoverage where

import Data.Kind (Type)

data Nat = Z | S Nat

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) = MkQ

data V (m :: Nat) where
  Interior :: foreach (n :: Nat) -> (m ~ S n) => Int -> V m
  Late     :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> V m
  Plain    :: V m

onlyPlain :: V m -> Int
onlyPlain Plain = 0

-- On V Z the interior equality is impossible, so only Late is missing.
zeroCase :: V Z -> Int
zeroCase Plain = 0

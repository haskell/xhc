{-# LANGUAGE DependentTypes, ImplicitParams #-}
-- Post-field contexts accept class and equality constraints, not implicit
-- parameters or abstract constraint variables.
module RetainedFieldTelePredFail where

import Data.Kind (Constraint)

data Nat = Z | S Nat

data T where
  MkIP :: foreach (n :: Nat) -> (?x :: Int) => T

data U (c :: Constraint) where
  MkVar :: foreach (n :: Nat) -> c => U c

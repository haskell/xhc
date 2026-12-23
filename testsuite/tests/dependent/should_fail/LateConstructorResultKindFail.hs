{-# LANGUAGE DependentTypes, StandaloneKindSignatures #-}
module LateConstructorResultKindFail where

import Data.Kind (Type)

data Nat = Z | S Nat
data Fin (n :: Nat) where
  FZ :: forall n. Fin (S n)

-- Kind transport across a retained index requires a late type binder in the
-- transported argument; a ground constructor FZ with no late binder is rejected.
type AtFZ :: forall (n :: Nat) -> Fin n -> Type
data AtFZ n i where
  AtFZ :: foreach (m :: Nat) -> AtFZ (S m) FZ

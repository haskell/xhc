{-# LANGUAGE DependentTypes #-}
-- A pattern must bind a required type binder after a retained field.
module RetainedFieldReqArityFail where

import Data.Kind (Type)

data Nat = Z | S Nat

data W where
  MkW :: foreach (n :: Nat) -> forall (b :: Type) -> b -> W

size :: W -> Nat
size (MkW n _) = n

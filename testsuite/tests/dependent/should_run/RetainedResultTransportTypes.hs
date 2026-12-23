{-# LANGUAGE DependentTypes, StandaloneKindSignatures #-}
module RetainedResultTransportTypes where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))

data Nat = Z | S Nat

data Fin (n :: Nat) where
  FZ :: forall n. Fin (S n)
  FS :: forall n. Fin n -> Fin (S n)

type At :: forall (n :: Nat) -> Fin n -> Type
data At n i where
  At :: foreach (n :: Nat) -> forall (i :: Fin n) -> At n i

-- Check that the pattern supplies the equality of the indices as well
-- as the equality of their kinds.
readAt :: forall n (i :: Fin n). At n i -> (Int, Proxy i)
readAt (At n j) = (natValue n, Proxy @j)
{-# INLINE readAt #-}

natValue :: Nat -> Int
natValue Z = 0
natValue (S n) = 1 + natValue n

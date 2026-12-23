{-# LANGUAGE DependentTypes, RoleAnnotations #-}
module LateConstructorResultTypes where

import Data.Kind (Type)
import Data.Proxy (Proxy)

data Nat = Z | S Nat

natValue :: Nat -> Int
natValue Z = 0
natValue (S n) = 1 + natValue n

data Vec (n :: Nat) a where
  Empty :: Vec Z a
  Extend :: a -> Vec n a -> Vec (S n) a

-- The late invisible binder occurs in both a field and the result.
type role VectorBox nominal
data VectorBox a where
  VectorBox :: foreach (n :: Nat) -> forall element. Vec n element -> VectorBox element

-- The context can use the earlier existential before the required binder.
-- The retained Int is independent of the result index.
data TaggedPayload (a :: Type) where
  TaggedPayload :: forall tag. foreach (n :: Int) -> Show tag
                => forall (payload :: Type) -> tag -> payload -> TaggedPayload payload

-- The kind of the late index is fixed by the leading type argument.
data KindBox (k :: Type) (index :: k) where
  KindBox :: forall k. foreach (n :: Nat) -> forall (index :: k)
          -> Proxy index -> KindBox k index

-- Both the retained and erased fields refine the result at unchanged kinds.
data IndexedPayload (n :: Nat) a where
  IndexedPayload :: foreach (n :: Nat) -> forall a. a -> IndexedPayload n a

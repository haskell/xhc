{-# LANGUAGE DependentTypes, LogicalTypes #-}
module GenericContext (transport) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import Indexed (IdN, Nat, PlusZ)

transport
  :: forall (c :: (Nat %L -> Nat) -> Type).
     PlusZ :~: IdN -> c PlusZ -> c IdN
transport Refl value = value

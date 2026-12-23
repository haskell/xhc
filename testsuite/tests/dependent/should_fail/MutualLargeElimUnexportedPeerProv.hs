{-# LANGUAGE DataKinds, DependentTypes #-}
module MutualLargeElimUnexportedPeerProv (Nat(..), evenPub(..)) where

import Data.Kind (Type)

data Nat = Z | S Nat

evenPub :: Nat -> Type
evenPub Z     = Int
evenPub (S n) = Maybe (oddPriv n)

oddPriv :: Nat -> Type
oddPriv Z     = Bool
oddPriv (S n) = Either Int (evenPub n)

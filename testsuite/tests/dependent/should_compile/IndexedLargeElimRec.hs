{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- A recursive large elimination whose recursive call is at another index
-- than the row.
module IndexedLargeElimRec where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data V (n :: Nat) where
  VN :: V Z
  VC :: Bool -> V n -> V (S n)

bigV :: forall (n :: Nat). V n -> Type
bigV VN = Int
bigV (VC _ v) = Maybe (bigV v)

pRec :: bigV (VC True (VC False VN)) :~: Maybe (Maybe Int)
pRec = Refl

pOpen :: forall (n :: Nat) (v :: V n). bigV (VC True v) :~: Maybe (bigV v)
pOpen = Refl

-- Polymorphic recursion over a nested datatype.
data Nest a = NNil | NCons a (Nest (Maybe a))

depth :: forall a. Nest a -> Type
depth NNil = Int
depth (NCons _ t) = Maybe (depth t)

pDepth :: depth (NCons True (NCons (Just False) NNil)) :~: Maybe (Maybe Int)
pDepth = Refl

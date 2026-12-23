{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- mkStrict has no table, so its application does not reduce.
module GadtFixedIndexStrictFail where

import Data.Type.Equality ((:~:) (Refl))
import GadtFixedIndexStrictLib

mkStrictRefl :: forall (y :: Nat). mkStrict y :~: SVar y
mkStrictRefl = Refl

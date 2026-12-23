{-# LANGUAGE DependentTypes, LinearTypes #-}
module Client where

import Data.Type.Equality ((:~:)(Refl))
import Provider

type FieldOf (r :: Plain Bool) = field r

project :: forall (b :: Bool). FieldOf ('Plain b False) :~: b
project = Refl

apply :: Plain Bool -> Bool
apply = field

applyLinear :: Plain Bool %1 -> Bool
applyLinear r = field r

wrapped :: Plain a -> Maybe a
wrapped r = Just (field r)

-- The term needs the multiplicity argument. The index omits it.
same :: foreach (b :: Bool) -> b :~: b
same _ = Refl

retained :: foreach (r :: Plain Bool) -> FieldOf r :~: FieldOf r
retained r = same (field r)

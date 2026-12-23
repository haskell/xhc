{-# LANGUAGE DependentTypes, Logical #-}

module LogicalGivenEqualityProvider (reuse) where

import Data.Type.Equality ((:~:) (Refl))

reuse :: %L foreach (a %L :: Bool) -> (a :~: True) %L -> a :~: True
reuse a proof = proof

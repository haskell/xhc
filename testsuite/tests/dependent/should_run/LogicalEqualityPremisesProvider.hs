{-# LANGUAGE DependentTypes, EmptyCase, Logical, NoListTuplePuns #-}

module LogicalEqualityPremisesProvider (andBoolSound, lampSound, reuse) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.Tuple (Tuple2)
import LogicalEqualityPremisesBasis (Lamp(..), andBool (..), bothOn (..))

andBoolSound :: %L foreach (a %L :: Bool) (b %L :: Bool)
                -> (andBool a b :~: True) %L -> Tuple2 (a :~: True) (b :~: True)
andBoolSound True True _ = (Refl, Refl)
andBoolSound True False eq = case eq of {}
andBoolSound False _ eq = case eq of {}

-- This proof starts with the negative constructor. The same telescope
-- rule checks both constructor orders and both result fields.
lampSound :: %L foreach (a %L :: Lamp) (b %L :: Lamp)
              -> (bothOn a b :~: On) %L -> Tuple2 (a :~: On) (b :~: On)
lampSound Off _ eq = case eq of {}
lampSound On Off eq = case eq of {}
lampSound On On _ = (Refl, Refl)

reuse :: %L foreach (a %L :: Bool) -> (a :~: True) %L -> a :~: True
reuse a eq = eq

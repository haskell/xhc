{-# LANGUAGE DependentTypes, Logical, NoListTuplePuns #-}

module LogicalEqualityPremisesClient (compose, composeLamp, matched) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.Tuple (Tuple2)
import LogicalEqualityPremisesBasis (Lamp(..), andBool (..), bothOn (..))
import LogicalEqualityPremisesProvider (andBoolSound, lampSound, reuse)

compose :: %L foreach (a %L :: Bool) (b %L :: Bool)
           -> (andBool a b :~: True) %L -> Tuple2 (a :~: True) (b :~: True)
compose a b eq = case andBoolSound a b eq of
    (left, right) -> case left of
        Refl -> case right of
            Refl -> (Refl, Refl)

composeLamp :: %L foreach (a %L :: Lamp) (b %L :: Lamp)
                -> (bothOn a b :~: On) %L -> Tuple2 (a :~: On) (b :~: On)
composeLamp a b eq = case lampSound a b eq of
    (left, right) -> case right of
        Refl -> case left of
            Refl -> (Refl, Refl)

matched :: %L foreach (a %L :: Bool) -> (a :~: True) %L -> a :~: True
matched a eq = case reuse a eq of
    Refl -> reuse a Refl

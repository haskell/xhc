{-# LANGUAGE DependentTypes, EmptyCase, Logical, NoListTuplePuns #-}

module LogicalConjunctionProof (andBoolSound, boolReflexive, trueReflexive) where

import BooleanConjunction (andBool (..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.Tuple (Tuple2)

-- | Prove reflexivity at a retained logical Boolean.
boolReflexive :: %L foreach (b %L :: Bool) -> b :~: b
boolReflexive _ = Refl

-- | Reuse the checked proof at 'True'.
trueReflexive :: %L True :~: True
trueReflexive = boolReflexive True

-- | Prove that both retained inputs are 'True' when their conjunction is 'True'.
andBoolSound :: %L foreach (a %L :: Bool) (b %L :: Bool)
                -> (andBool a b :~: True) %L -> Tuple2 (a :~: True) (b :~: True)
andBoolSound True True _ = (Refl, Refl)
andBoolSound True False eq = case eq of {}
andBoolSound False _ eq = case eq of {}

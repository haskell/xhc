{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}

module NativePatSynSourceViewRuleFail where

import Data.Type.Equality ((:~:)(..))
import NativePatSynSourceLib

gEven :: Nat -> Nat
gEven IsEven = Z
gEven n      = S n

{-# RULES "badEven" forall x. isEvenView x = False #-}

badRuleView :: gEven Z :~: Z
badRuleView = Refl

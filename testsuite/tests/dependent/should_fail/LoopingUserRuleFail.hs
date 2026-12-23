{-# LANGUAGE DataKinds, DependentTypes #-}
module LoopingUserRuleFail where

import Data.Type.Equality ((:~:)(Refl))

{-# NOINLINE idB #-}
idB :: Bool -> Bool
idB x = x

-- Trivially self-looping rule must be rejected by equational rule verification.
{-# RULES "idB/self" forall x. idB x = idB x #-}

bad :: idB True :~: True
bad = Refl

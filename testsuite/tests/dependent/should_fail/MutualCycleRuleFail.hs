{-# LANGUAGE DataKinds, DependentTypes #-}
module MutualCycleRuleFail where

import Data.Type.Equality ((:~:)(Refl))

{-# NOINLINE f #-}
f :: Bool -> Bool
f x = x

{-# NOINLINE g #-}
g :: Bool -> Bool
g x = x

-- Mutually cycling non-decreasing rules must be rejected.
{-# RULES "f/g" forall x. f x = g x #-}
{-# RULES "g/f" forall x. g x = f x #-}

bad :: f True :~: True
bad = Refl

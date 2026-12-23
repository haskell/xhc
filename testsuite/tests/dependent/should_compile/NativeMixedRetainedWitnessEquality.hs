{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}

module NativeMixedRetainedWitnessEquality where

import Data.Type.Equality ((:~:)(Refl))
import NativeMixedRetainedWitnessTier

binderOkToUsage ::
    foreach (n :: Nat) ->
    BinderOk tier n ->
    binderUsageAllowed tier (countUsage n) :~: True
binderOkToUsage _ BO_BCI = Refl
binderOkToUsage _ BO_BCK0 = Refl
binderOkToUsage _ BO_BCK1 = Refl
binderOkToUsage (Succ Zero) BO_BCIW = Refl
binderOkToUsage (Succ (Succ _)) BO_BCIW = Refl
binderOkToUsage Zero BO_SK = Refl
binderOkToUsage (Succ Zero) BO_SK = Refl
binderOkToUsage (Succ (Succ _)) BO_SK = Refl

{-# LANGUAGE BangPatterns, DependentTypes, LinearTypes #-}
module NativeRetainedLinearBangEarly where

import Data.Type.Equality ((:~:)(Refl))
import NativeRetainedLinearBangProvider

leading :: foreach (flag %1 :: Bool) (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) -> (Bool, e :~: e, flag :~: flag)
leading !flag _ (Wrap A) = (flag, Refl, Refl)
leading flag _ (Wrap _) = (flag, Refl, Refl)
leading flag _ Other = (flag, Refl, Refl)

middle :: foreach (d :: Nat) (flag %1 :: Bool) (e :: Wrapped (Bounds (Succ d) Zero)) -> (Bool, e :~: e, flag :~: flag)
middle _ flag (Wrap A) = (flag, Refl, Refl)
middle _ !flag (Wrap _) = (flag, Refl, Refl)
middle _ flag Other = (flag, Refl, Refl)

fallback :: foreach (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) (flag %1 :: Bool) -> (Bool, e :~: e, flag :~: flag)
fallback _ (Wrap A) flag = (flag, Refl, Refl)
fallback _ _ !flag = (flag, Refl, Refl)

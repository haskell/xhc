{-# LANGUAGE DependentTypes, GADTs #-}
-- Uses Defs.f in a type (synthesizing U:f) and exports unfoldings that pass
-- (f n) to foreach arguments both via an inlined lambda and a NOINLINE callee.
module UninterpTableIfaceApplyMid (G(..), mk, mkNoInline, mkDirect) where

import Data.Type.Equality ((:~:)(Refl))
import UninterpTableIfaceApplyDefs (Nat(..), f(..))

data G (n :: Nat) where
  MkG :: f n :~: True -> G n

isTrue :: foreach (b :: Bool) -> b :~: ok -> Maybe (ok :~: True)
isTrue True Refl = Just Refl
isTrue False _   = Nothing

{-# NOINLINE isTrueNoInline #-}
isTrueNoInline :: foreach (b :: Bool) -> b :~: ok -> Maybe (ok :~: True)
isTrueNoInline True Refl = Just Refl
isTrueNoInline False _   = Nothing

bindM :: Maybe a -> (a -> Maybe b) -> Maybe b
bindM Nothing _  = Nothing
bindM (Just a) k = k a

check :: foreach (b :: Bool) -> Maybe (b :~: True)
check True  = Just Refl
check False = Nothing

mk :: foreach (n :: Nat) -> Maybe (G n)
mk n = bindM (isTrue (f n) Refl) (\v -> Just (MkG v))

mkNoInline :: foreach (n :: Nat) -> Maybe (G n)
mkNoInline n = bindM (isTrueNoInline (f n) Refl) (\v -> Just (MkG v))

mkDirect :: foreach (n :: Nat) -> Maybe (f n :~: True)
mkDirect n = check (f n)

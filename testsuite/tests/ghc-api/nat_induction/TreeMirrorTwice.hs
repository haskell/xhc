{-# LANGUAGE DependentTypes, LogicalTypes #-}
{-# OPTIONS_GHC -fchecked-native-nat-transport #-}
module TreeMirrorTwice (mirrorTwice) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import InductionTree

retained :: foreach (t %L :: Tree Bool) -> mirror (mirror t) :~: t
retained (Leaf _) = Refl
retained (Fork l r) = case retained l of
  Refl -> case retained r of Refl -> Refl

mirrorTwice :: forall (t %L :: Tree Bool). mirror (mirror t) :~: t
mirrorTwice = reflectEq (retained t) Refl

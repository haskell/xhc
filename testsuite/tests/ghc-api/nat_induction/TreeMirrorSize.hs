{-# LANGUAGE DependentTypes, LogicalTypes #-}
{-# OPTIONS_GHC -fchecked-native-nat-transport #-}
module TreeMirrorSize (mirrorSize) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import InductionTree

plusZero :: foreach (n :: Nat) -> plus n Z :~: n
plusZero Z = Refl
plusZero (S n) = case plusZero n of Refl -> Refl

plusSucc :: foreach (x :: Nat) -> foreach (y :: Nat) ->
            plus x (S y) :~: S (plus x y)
plusSucc Z _ = Refl
plusSucc (S x) y = case plusSucc x y of Refl -> Refl

plusComm :: foreach (x :: Nat) -> foreach (y :: Nat) ->
            plus x y :~: plus y x
plusComm Z y = case plusZero y of Refl -> Refl
plusComm (S x) y = case plusComm x y of
  Refl -> case plusSucc y x of Refl -> Refl

retained :: foreach (t %L :: Tree Bool) -> size (mirror t) :~: size t
retained (Leaf _) = Refl
retained (Fork l r) = case retained l of
  Refl -> case retained r of
    Refl -> case plusComm (size r) (size l) of Refl -> Refl

mirrorSize :: forall (t %L :: Tree Bool). size (mirror t) :~: size t
mirrorSize = reflectEq (retained t) Refl

{-# LANGUAGE DependentTypes #-}
-- An importer reduces recursive functions that change a callback argument.
module NativeIndexedCallbackAccum where

import Data.Type.Equality ((:~:) (Refl))
import NativeIndexedCallbackAccumProv

okMapClosed :: forall (f :: Fin (S Z) -> Fin (S Z)). mapVars f (ULam (UVar FZ)) :~: ULam (UVar FZ)
okMapClosed = Refl

okMapOpen :: forall (f :: Fin (S Z) -> Fin (S Z)) (x :: Fin (S Z)).
             mapVars f (ULam (UVar (FS x))) :~: ULam (UVar (FS (f x)))
okMapOpen = Refl

okDepth :: forall (f :: Fin Z -> Fin Z) (a :: Nat). depthU f a (ULam (ULam (UVar FZ))) :~: S (S a)
okDepth = Refl

{-# LANGUAGE DependentTypes #-}
-- An importer reduces functions that match on a later argument.
module NativeUncalledColumn where

import Data.Type.Equality ((:~:) (Refl))
import NativeUncalledColumnProv

okPick :: forall (a :: Nat) (b :: Nat). pick a b (S Z) :~: a
okPick = Refl

okSecond :: forall (a :: Nat) (b :: Nat). pickSecond a (S Z) b :~: a
okSecond = Refl

okLast :: forall (a :: Nat) (b :: Nat) (c :: Nat). pickLast a b c (S (S Z)) :~: a
okLast = Refl

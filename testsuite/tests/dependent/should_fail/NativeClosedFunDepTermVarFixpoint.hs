{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE DependentTypes #-}
module NativeClosedFunDepTermVarFixpoint where

import Data.Type.Equality ((:~:) (..))

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

sumF :: forall n. Fin n -> Fin n -> Nat
sumF FZ _ = Zero
sumF (FS _) _ = Succ Zero

holeSumSame :: forall n. foreach (x :: Fin n) -> sumF x x :~: Zero
holeSumSame _ = Refl

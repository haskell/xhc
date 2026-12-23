{-# LANGUAGE DependentTypes #-}
-- A recursive call over a nested datatype changes the index of the
-- matched argument and also changes an accumulator.
module NativeIndexedAccumulator where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

-- The body of 'All' has one more variable.
data Ty (n :: Nat) where
  Var :: Ty n
  Arr :: Ty n -> Ty n -> Ty n
  All :: Ty (S n) -> Ty n

depthAccTy :: Nat -> Ty n -> Nat
depthAccTy acc Var = acc
depthAccTy acc (Arr _ b) = depthAccTy acc b
depthAccTy acc (All b) = depthAccTy (S acc) b

keepAcc :: Nat -> Ty n -> Nat
keepAcc acc Var = acc
keepAcc acc (Arr _ b) = keepAcc acc b
keepAcc acc (All b) = keepAcc acc b

-- The accumulator is the second argument.
depthAccSnd :: Ty n -> Nat -> Nat
depthAccSnd Var acc = acc
depthAccSnd (Arr a _) acc = depthAccSnd a acc
depthAccSnd (All b) acc = depthAccSnd b (S acc)

okChanged :: forall (a :: Nat). depthAccTy a (All Var :: Ty Z) :~: S a
okChanged = Refl

okNested :: forall (a :: Nat). depthAccTy a (All (Arr Var (All Var)) :: Ty Z) :~: S (S a)
okNested = Refl

okUnchanged :: forall (a :: Nat). keepAcc a (All Var :: Ty Z) :~: a
okUnchanged = Refl

okSnd :: forall (a :: Nat). depthAccSnd (All (All Var) :: Ty Z) a :~: S (S a)
okSnd = Refl

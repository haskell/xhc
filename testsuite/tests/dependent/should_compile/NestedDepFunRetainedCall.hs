{-# LANGUAGE DataKinds, DependentTypes, GADTs #-}
module NestedDepFunRetainedCall where

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

{-# NOINLINE depHelper #-}
depHelper :: forall a. foreach (k :: Nat) -> Vec k a -> Vec k a
depHelper _ v = v

{-# NOINLINE takeVec #-}
takeVec :: forall a. foreach (n :: Nat) -> foreach (v :: Vec n a) -> Nat
takeVec n _ = n

useNested :: forall a. foreach (n :: Nat) -> Vec n a -> Nat
useNested n v = takeVec n (depHelper n v)

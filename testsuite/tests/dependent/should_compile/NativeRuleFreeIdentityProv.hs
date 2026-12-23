{-# LANGUAGE DependentTypes #-}
module NativeRuleFreeIdentityProv (Nat (..), Fin (..), One, polyId (..)) where

data Nat = Zero | Succ Nat

type One = Succ Zero

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)

polyId :: forall a. a -> a
polyId x = x

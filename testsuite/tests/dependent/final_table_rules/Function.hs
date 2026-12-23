{-# LANGUAGE DependentTypes #-}
module Function (Nat(..), f (..)) where

data Nat = Z | S Nat

f :: Nat -> Nat
f n = S n
{-# NOINLINE f #-}

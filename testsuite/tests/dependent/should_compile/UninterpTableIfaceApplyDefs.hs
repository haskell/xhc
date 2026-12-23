{-# LANGUAGE DependentTypes #-}
-- Defines a non-structural function that gets no T:f source table and no U:f
-- family in its own interface, so it is serialized as a VanillaId.
module UninterpTableIfaceApplyDefs (Nat(..), f(..)) where

data Nat = Z | S Nat

predN :: Nat -> Nat
predN Z     = Z
predN (S n) = n

f :: Nat -> Bool
f Z = True
f n = f (predN (predN n))

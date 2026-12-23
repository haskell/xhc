{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

-- Check that a non-recursive wrapper around a certified recursive function is
-- usable in a retained argument within the same module.
module SameModuleWrapperCert (N (..), g (..), f (..), useG, useF) where

data N = Z | S N

data P (n :: N) where
    MkP :: P n

g :: N -> N -> N
g Z _ = Z
g (S x) y = g x y

f :: N -> N -> N
f x y = g x y

idP :: foreach (n :: N) -> P n -> P n
idP _ p = p

useG :: foreach (x :: N) (y :: N) -> P (g x y) -> P (g x y)
useG x y p = idP (g x y) p

useF :: foreach (x :: N) (y :: N) -> P (f x y) -> P (f x y)
useF x y p = idP (f x y) p

{-# LANGUAGE DependentTypes #-}

module NativeTotalityFail where

import Data.Void (Void)

data Bad = MkBad (Bad -> Void)

data Nat = Z | S Nat

add :: Nat -> Nat -> Nat
add Z     n = n
add (S m) n = S (add m n)

loop :: Nat -> Nat
loop n = loop n

{-# LANGUAGE DependentTypes #-}

-- The totality verdicts that the interface records.
module NativeTotalityIface where

data Nat = Zero | Succ Nat

add :: Nat -> Nat -> Nat
add Zero     n = n
add (Succ m) n = Succ (add m n)

loop :: Nat -> Nat
loop n = loop n

predN :: Nat -> Nat
predN (Succ n) = n

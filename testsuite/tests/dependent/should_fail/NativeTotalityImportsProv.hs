{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fwrite-totality #-}

-- A provider that records verdicts.
module NativeTotalityImportsProv where

data Nat = Zero | Succ Nat

add :: Nat -> Nat -> Nat
add Zero     n = n
add (Succ m) n = Succ (add m n)

predN :: Nat -> Nat
predN (Succ n) = n

loopP :: Nat -> Nat
loopP n = loopP n

double :: Nat -> Nat
double n = add n n

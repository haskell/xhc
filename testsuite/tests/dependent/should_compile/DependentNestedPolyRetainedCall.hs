{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- Regression test: nested polymorphic retained calls where the inner or both
-- functions are uncertified (U:f) must infer outer erased type arguments.
module DependentNestedPolyRetainedCall where

import GHC.Types (List)

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

-- Certified polymorphic function.
myLen :: forall a. List a -> Nat
myLen []       = Z
myLen (_ : xs) = S (myLen xs)

-- Uncertified Int-recursive helper (cannot be certified as structural).
fromInt :: Int -> Nat
fromInt k = if k <= 0 then Z else S (fromInt (k - 1))

-- Uncertified polymorphic function (depends on uncertified Int recursion).
uncertRev :: forall a. List a -> List a
uncertRev xs = case fromInt 1 of
  Z   -> xs
  S _ -> reverse xs

-- Uncertified polymorphic length.
uncertLen :: forall a. List a -> Nat
uncertLen xs = fromInt (length xs)

vreplicate :: foreach (n :: Nat) -> a -> Vec n a
vreplicate Z _     = VNil
vreplicate (S k) x = VCons x (vreplicate k x)

vlen :: Vec n a -> Int
vlen VNil         = 0
vlen (VCons _ xs) = 1 + vlen xs

mkFromLen :: foreach (n :: Nat) -> Vec n Char
mkFromLen n = vreplicate n 'x'

-- Certified polymorphic outer wrapping uncertified polymorphic inner.
ok1 :: forall a. foreach (xs :: List a) -> Int
ok1 xs = vlen (mkFromLen (myLen (uncertRev xs)))

-- Uncertified polymorphic outer wrapping uncertified polymorphic inner.
ok2 :: forall a. foreach (xs :: List a) -> Vec (uncertLen (uncertRev xs)) Char
ok2 xs = vreplicate (uncertLen (uncertRev xs)) 'x'

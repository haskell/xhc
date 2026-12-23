{-# LANGUAGE DependentTypes #-}
-- Issue #6: the comparison evidence of Hasochism (Lindley and McBride,
-- 2013), with the equalities in a context after the retained field.
module RetainedFieldEqCmp where

import Data.Kind (Type)

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

maxN :: Nat -> Nat -> Nat
maxN Z     n     = n
maxN (S m) Z     = S m
maxN (S m) (S n) = S (maxN m n)

minus :: Nat -> Nat -> Nat
minus Z     _     = Z
minus (S m) Z     = S m
minus (S m) (S n) = minus m n

infixr 4 :>
data Vec (n :: Nat) (x :: Type) where
  V0   :: Vec Z x
  (:>) :: x -> Vec n x -> Vec (S n) x

vappend :: Vec m x -> Vec n x -> Vec (plus m n) x
vappend V0        ys = ys
vappend (x :> xs) ys = x :> vappend xs ys

vcopies :: foreach (n :: Nat) -> x -> Vec n x
vcopies Z     _ = V0
vcopies (S n) x = x :> vcopies n x

vtake :: foreach (m :: Nat) -> forall (n :: Nat) -> Vec (plus m n) x -> Vec m x
vtake Z     _ _         = V0
vtake (S m) n (x :> xs) = x :> vtake m n xs

data Cmp (m :: Nat) (n :: Nat) where
  LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z), maxN m n ~ n, minus m n ~ Z) => Cmp m n
  EQNat :: (n ~ m, maxN m n ~ m, minus m n ~ Z) => Cmp m n
  GTNat :: foreach (z :: Nat) -> (m ~ plus n (S z), maxN m n ~ m, minus m n ~ S z) => Cmp m n

cmp :: foreach (m :: Nat) -> foreach (n :: Nat) -> Cmp m n
cmp Z     Z     = EQNat
cmp Z     (S n) = LTNat n
cmp (S m) Z     = GTNat m
cmp (S m) (S n) = case cmp m n of
  LTNat z -> LTNat z
  EQNat   -> EQNat
  GTNat z -> GTNat z

procrustes :: a -> foreach (m :: Nat) -> foreach (n :: Nat) -> Vec m a -> Vec n a
procrustes p m n xs = case cmp m n of
  LTNat z -> vappend xs (vcopies (S z) p)
  EQNat   -> xs
  GTNat z -> vtake n (S z) xs

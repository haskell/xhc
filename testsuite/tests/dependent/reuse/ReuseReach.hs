{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- | Which functions does each function reach? After an edit of a function, GHC must
-- check each function again that reaches it.
module ReuseReach where

import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

-- 'alone' reaches only what all functions reach: what the other declarations mention.
alone :: Nat -> Nat
alone n = S n

-- 'viaMethod' does not name 'step', but the instance does.
class Step a where
  next :: a -> a

instance Step Nat where
  next n = step n

step :: Nat -> Nat
step n = S n

viaMethod :: Nat -> Nat
viaMethod n = next (next n)

-- 'viaSynonym' does not name 'two', but the synonym in its signature does.
two :: Nat
two = S (S Z)

type Two = two

viaSynonym :: Two :~: S (S Z)
viaSynonym = Refl

-- The two functions reach each other.
even' :: Nat -> Bool
even' Z     = True
even' (S n) = odd' n

odd' :: Nat -> Bool
odd' Z     = False
odd' (S n) = even' n

-- A direct use, and a use in the type only.
caller :: Nat -> Nat
caller n = alone (alone n)

inType :: alone Z :~: S Z
inType = Refl

-- A proof about a method of the instance above. GHC does not store it.
self :: foreach (n :: Nat) -> n :~: n
self n = Refl

proofOfMethod :: S Z :~: S Z
proofOfMethod = self (next Z)

-- Not candidates: no signature, and a SPECIALISE pragma. All functions reach what
-- these two mention.
noSignature n = alone n

special :: Step a => a -> a
special x = next x
{-# SPECIALISE special :: Nat -> Nat #-}

usesSpecial :: Nat -> Nat
usesSpecial n = special n

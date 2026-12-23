{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, ScopedTypeVariables, TypeOperators #-}
module LocalRecClosureFail where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

-- Non-decreasing recursive local closure must not certify.
nonDecCapture :: foreach (k %L :: Nat) -> Proxy k
nonDecCapture k = case (Refl :: go (S Z) :~: k) of
  Refl -> Proxy
  where
    go :: Nat -> Nat
    go Z     = k
    go (S m) = go (S m)

-- Swapped same-type logical index captures must not unify.
swappedRec :: foreach (z %L :: Nat) (a %L :: Nat) -> Proxy '(z, S a)
swappedRec z a = case (Refl :: go (S Z) :~: S a) of
  Refl -> Proxy
  where
    go :: Nat -> Nat
    go Z     = z
    go (S m) = S (go m)

-- Programmatic capture must stay rejected.
progCapture :: foreach (k %P :: Nat) -> Proxy (S k)
progCapture k = case (Refl :: go (S Z) :~: S k) of
  Refl -> Proxy
  where
    go :: Nat -> Nat
    go Z     = k
    go (S m) = S (go m)

-- Rigid argument cannot leave the local table unreduced in the result.
rigidArg :: foreach (k %L :: Nat) (n %L :: Nat) -> Proxy '(k, n)
rigidArg k _ = case (Refl :: go (S n) :~: S (go n)) of
  Refl -> Proxy
  where
    go :: Nat -> Nat
    go Z     = k
    go (S m) = S (go m)

-- Enclosing Given prevents local closure certification.
withGiven :: (a ~ Bool) => foreach (k %L :: Nat) -> Proxy a -> Proxy (S k)
withGiven k _ = case (Refl :: go (S Z) :~: S k) of
  Refl -> Proxy
  where
    go :: Nat -> Nat
    go Z     = k
    go (S m) = S (go m)

-- Non-decreasing local large elimination under a type constructor must not certify.
nonDecWrap :: Int
nonDecWrap = case (Refl :: go (S Z) :~: Maybe Int) of
  Refl -> 0
  where
    go :: Nat -> Type
    go Z     = Int
    go (S n) = Maybe (go (S n))

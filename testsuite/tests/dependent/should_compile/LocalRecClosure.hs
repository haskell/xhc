{-# LANGUAGE DataKinds, DependentTypes, ExplicitNamespaces, GADTs, ListTuplePuns, LogicalTypes, ScopedTypeVariables, TypeOperators #-}
module LocalRecClosure where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     y = y
plus (S x) y = S (plus x y)

-- Recursive local where closure capturing a logical index.
capWhere :: foreach (k %L :: Nat) -> Proxy (S (S k))
capWhere k = case proof of Refl -> Proxy
  where
    go :: Nat -> Nat
    go Z     = k
    go (S m) = S (go m)

    proof :: go (S (S Z)) :~: S (S k)
    proof = Refl

-- Recursive local let closure capturing a logical index.
capLet :: foreach (k %L :: Nat) -> Proxy (S (S k))
capLet k =
  let go :: Nat -> Nat
      go Z     = k
      go (S m) = S (go m)
  in case (Refl :: go (S (S Z)) :~: S (S k)) of
       Refl -> Proxy

-- Two same-type logical index captures: each recursive helper keeps its own capture order.
capTwo :: foreach (z %L :: Nat) (a %L :: Nat) -> Proxy '(S (S z), S a)
capTwo z a = case proof of Refl -> Proxy
  where
    fromZ :: Nat -> Nat
    fromZ Z     = z
    fromZ (S m) = S (fromZ m)

    fromA :: Nat -> Nat
    fromA Z     = a
    fromA (S m) = S (fromA m)

    proof :: '(fromZ (S (S Z)), fromA (S Z)) :~: '(S (S z), S a)
    proof = Refl

-- Branching recursive local closure calling a top-level certified helper.
capBranch :: foreach (k %L :: Nat) -> Proxy (plus (plus k k) (plus k k))
capBranch k = case proof of Refl -> Proxy
  where
    dbl :: Nat -> Nat
    dbl Z     = k
    dbl (S m) = plus (dbl m) (dbl m)

    proof :: dbl (S (S Z)) :~: plus (plus k k) (plus k k)
    proof = Refl

-- Nested call of a recursive local closure.
capNested :: foreach (k %L :: Nat) -> Proxy (S (S k))
capNested k = case proof of Refl -> Proxy
  where
    step :: Nat -> Nat
    step Z     = S Z
    step (S m) = S (step m)

    addK :: Nat -> Nat
    addK Z     = k
    addK (S m) = S (addK m)

    proof :: addK (step (S Z)) :~: S (S k)
    proof = Refl

    selfNested :: step (step Z) :~: S (S Z)
    selfNested = Refl

-- Recursive local large elimination under ordinary type constructors, pairs, and arrows.
localWrapMaybe :: Maybe (Maybe Int) :~: Maybe (Maybe Int)
localWrapMaybe = proof
  where
    go :: Nat -> Type
    go Z     = Int
    go (S n) = Maybe (go n)

    proof :: go (S (S Z)) :~: Maybe (Maybe Int)
    proof = Refl

localWrapPair :: ((Bool, Bool), (Bool, Bool)) :~: ((Bool, Bool), (Bool, Bool))
localWrapPair = proof
  where
    go :: Nat -> Type
    go Z     = Bool
    go (S n) = type (go n, go n)

    proof :: go (S (S Z)) :~: ((Bool, Bool), (Bool, Bool))
    proof = Refl

localWrapArrow :: (Bool -> Bool -> Int) :~: (Bool -> Bool -> Int)
localWrapArrow = proof
  where
    go :: Nat -> Type
    go Z     = Int
    go (S n) = type (Bool -> go n)

    proof :: go (S (S Z)) :~: (Bool -> Bool -> Int)
    proof = Refl

{-# LANGUAGE DataKinds, DependentTypes, GADTs #-}
module LargeElimLocalsRec where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

whereRecursive :: Int :~: Int
whereRecursive = proof
  where
    go :: Nat -> Type
    go Z = Int
    go (S n) = go n

    proof :: go (S (S Z)) :~: Int
    proof = Refl

letRecursive :: Bool :~: Bool
letRecursive =
  let go :: Nat -> Type
      go Z = Bool
      go (S n) = go n
  in case (Refl :: go (S Z) :~: Bool) of
       Refl -> Refl

termRecursive :: S Z :~: S Z
termRecursive = proof
  where
    go :: Nat -> Nat
    go Z = S Z
    go (S n) = go n

    proof :: go (S (S Z)) :~: S Z
    proof = Refl


data Chain = End | Next Bool Chain

constructorRecursive :: Next True (Next True End) :~: Next True (Next True End)
constructorRecursive =
  let go :: Nat -> Chain
      go Z = End
      go (S n) = Next True (go n)
  in case (Refl :: go (S (S Z)) :~: Next True (Next True End)) of
       Refl -> Refl

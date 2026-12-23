{-# LANGUAGE DependentTypes, DataKinds #-}
module LogicalIndexedProofData where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Lt (k :: Nat) (n :: Nat) where
  LtZero :: forall (m :: Nat). Lt Zero (Succ m)
  LtSucc :: forall (k :: Nat) (m :: Nat). Lt k m -> Lt (Succ k) (Succ m)

-- The datatypes that the premise accepts.
data Strict (k :: Nat) (n :: Nat) where
  SZero :: forall (m :: Nat). Strict Zero (Succ m)
  SSucc :: forall (k :: Nat) (m :: Nat). !(Strict k m) -> Strict (Succ k) (Succ m)
data Both (n :: Nat) = Both (Lt Zero n) (Lt n (Succ n))
data Even (n :: Nat) where
  EvenZero :: Even Zero
  EvenSucc :: forall (n :: Nat). Odd n -> Even (Succ n)
data Odd (n :: Nat) where
  OddSucc :: forall (n :: Nat). Even n -> Odd (Succ n)
data Never (n :: Nat)

-- The datatypes that it refuses.
data Context (n :: Nat) where
  Context :: forall (n :: Nat). (Zero ~ n) => Context n
data Transitive (a :: Nat) (c :: Nat) where
  Transitive :: forall (a :: Nat) (b :: Nat) (c :: Nat). Lt a b -> Lt b c -> Transitive a c
data Parameter (a :: Type) (n :: Nat) = Parameter (Lt n n)
data Hidden (n :: Nat) where
  Hidden :: forall a (n :: Nat). a -> Hidden n
data Function (n :: Nat) = Function (Lt n n -> Lt n n)
data Negative (n :: Nat) = Negative (Negative n -> Nat)
data Runtime (n :: Nat) = Runtime Nat
data Nested (n :: Nat) = Nested (Function n)
newtype Wrapped (n :: Nat) = Wrapped (Lt n n)
data Plain = Plain
class Evidence (n :: Nat) where evidence :: Lt n n

bottom :: forall k n. Lt (Succ k) (Succ n)
bottom = bottom

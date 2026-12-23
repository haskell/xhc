{-# LANGUAGE GHC2024, AllowAmbiguousTypes, DependentTypes, BangPatterns #-}
module DependentBangPatternConCert where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

plusB :: Nat -> Nat -> Nat
plusB !Z     m = m
plusB !(S n) m = S (plusB n m)

p1 :: plusB Z n :~: n
p1 = Refl

p2 :: plusB (S n) m :~: S (plusB n m)
p2 = Refl

plusAs :: Nat -> Nat -> Nat
plusAs !Z         m = m
plusAs !(x@(S n)) m = S (plusAs n m)

p3 :: plusAs (S n) m :~: S (plusAs n m)
p3 = Refl

elB :: Nat -> Type
elB !Z     = Int
elB !(S _) = Bool

e1 :: elB Z :~: Int
e1 = Refl

e2 :: elB (S n) :~: Bool
e2 = Refl

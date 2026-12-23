-- Roadmap card type-level-let-bindings: the card example `type F a = let b = G a in H b b`, and a let in an expression signature.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeFamilies #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (_ :> xs) = 1 + vlen xs

type family G a where
  G a = Maybe a

type H a b = Either a b

type F a = let b = G a in H b b

p :: F Int :~: Either (Maybe Int) (Maybe Int)
p = Refl

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)

main :: IO Unit
main = print (vlen ('a' :> 'b' :> VNil :: let k = S Z in Vec (plus k k) Char))

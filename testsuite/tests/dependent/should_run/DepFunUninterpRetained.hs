{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

data Array :: Nat -> Type -> Type where
  MkArray :: Int -> Array n a

-- Uncertified DepFunTy function (uses an Int accumulator / non-structural body).
{-# NOINLINE fromVecArray #-}
fromVecArray :: foreach (n :: Nat) -> Vec n a -> Array n a
fromVecArray Z VNil = MkArray 0
fromVecArray (S m) (_ :> xs) = case fromVecArray m xs of
  MkArray k -> MkArray (k + 1)

-- Retained consumer whose index type mentions the DepFunTy uncertified call.
consumeArr :: foreach (n :: Nat) -> foreach (v :: Vec n a) -> foreach (arr :: Array n a) -> arr :~: fromVecArray n v -> Int
consumeArr _ _ (MkArray k) Refl = k

useIt :: foreach (n :: Nat) -> foreach (v :: Vec n Char) -> Int
useIt n v = consumeArr n v (fromVecArray n v) Refl

main :: IO ()
main = print (useIt (S (S Z)) ('a' :> 'b' :> VNil))

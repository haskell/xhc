-- Roadmap card dependent-sums: a dependent field projection through a let-bound inner record without a signature.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns, OverloadedRecordDot #-}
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

data Inner = MkInner { size :: Nat, letters :: Vec size Char }
data Outer = MkOuter { tag :: Int, inner :: Inner }

count :: Outer -> Int
count b = let i = b.inner in vlen i.letters

main :: IO Unit
main = print (count (MkOuter 0 (MkInner (S (S Z)) ('a' :> 'b' :> VNil))))

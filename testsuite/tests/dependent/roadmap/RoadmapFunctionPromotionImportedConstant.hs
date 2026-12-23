-- Roadmap card function-promotion: an imported top-level constant as a retained argument whose result type mentions it.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import RoadmapFunctionPromotionImportedConstantLib

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (_ :> xs) = 1 + vlen xs

vreplicate :: foreach (n :: Nat) -> a -> Vec n a
vreplicate Z _ = VNil
vreplicate (S m) x = x :> vreplicate m x

main :: IO Unit
main = print (vlen (vreplicate two 'x'))

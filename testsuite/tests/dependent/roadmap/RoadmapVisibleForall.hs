-- Roadmap card visible-forall: visible forall in a kind, in a function type and in a data constructor.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

type TypeRepV :: forall k -> k -> Type
data TypeRepV k a = MkTR

data T a where
  MkT :: forall a -> a -> T a

the :: forall a -> a -> a
the _ y = y

get :: T a -> a
get (MkT _ y) = y

r :: TypeRepV Type Int
r = MkTR

main :: IO Unit
main = print (the Int (get (MkT Int 5)))

-- Roadmap card visibility-coercions: visible and invisible foralls in kinds, functions and constructors pass Core Lint at -O1.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data T a where
  MkT :: forall a -> a -> T a

f :: T a -> a
f (MkT _ y) = y

g :: forall a -> a -> a
g _ y = y

type W :: forall k -> k -> Type
data W k a = MkW

h :: forall k -> forall (a :: k). W k a -> Int
h _ MkW = 1

main :: IO Unit
main = print (g Int (f (MkT Int 5)) + h Type (MkW :: W Type Int) - 1)

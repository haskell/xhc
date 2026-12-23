-- Roadmap card visible-forall-in-gadts: a data constructor with a visible forall: MkT :: forall a -> a -> T a.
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

f :: T Int -> Int
f (MkT _ y) = y

main :: IO Unit
main = print (f (MkT Int 5))

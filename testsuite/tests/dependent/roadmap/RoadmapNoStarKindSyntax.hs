-- Roadmap card no-star-kind-syntax: with NoStarIsType, * is the multiplication of type-level naturals, and Type is the kind of types.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, NoStarIsType #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.TypeLits (natVal, type (*))

data T :: Type -> Type where
  MkT :: T Int

p :: Proxy (2 * 3)
p = Proxy

main :: IO Unit
main = print (natVal p)

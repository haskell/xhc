-- Roadmap card embed-types: the type herald embeds a type in an expression: f (type Int).
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import qualified Foreign.Storable as St

f :: forall a -> St.Storable a => Int
f a = St.sizeOf (undefined :: a)

main :: IO Unit
main = print (f (type Int))

-- Roadmap card required-type-arguments: a required type argument: sizeOf :: forall a -> Storable a => Int, called as sizeOf Int.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import qualified Foreign.Storable as St

sizeOf :: forall a -> St.Storable a => Int
sizeOf a = St.sizeOf (undefined :: a)

main :: IO Unit
main = print (sizeOf Int)

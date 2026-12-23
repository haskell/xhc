-- Roadmap card modifiers-syntax: a linear arrow %1 and a multiplicity-polymorphic arrow with an explicit Multiplicity kind.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, LinearTypes #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Exts (Multiplicity)

f :: a %1 -> a
f y = y

g :: forall (m :: Multiplicity) a b. (a %m -> b) -> a %m -> b
g h y = h y

main :: IO Unit
main = print (g not (f True))

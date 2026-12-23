-- Roadmap card the-tilde-operator: a ~ Int as an ordinary type operator, without GADTs or TypeFamilies.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, NoGADTs, NoTypeFamilies #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

f :: a ~ Int => a -> Int
f y = y + 1

main :: IO Unit
main = print (f 3)

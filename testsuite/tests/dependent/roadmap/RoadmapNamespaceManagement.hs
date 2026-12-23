-- Roadmap card namespace-management: namespaced fixity declarations for a punned operator, and the data herald in a type.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, ExplicitNamespaces #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data a :+ b = a :+ b
infixl 6 type :+
infixr 7 data :+

data D = D

p :: Proxy (data D)
p = Proxy

f :: Int :+ Int -> Int
f (a :+ b) = a + b

main :: IO Unit
main = print (f (3 :+ 4))

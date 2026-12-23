-- Roadmap card the-dot-type-operator: a type operator named (.).
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeOperators #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

type (.) f g x = f (g x)

v :: (Maybe . List) Int
v = Just [1]

main :: IO Unit
main = print v

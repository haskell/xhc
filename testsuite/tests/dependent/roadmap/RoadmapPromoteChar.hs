-- Roadmap card promote-char: a character literal as a type of kind Char, read back with charVal.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.TypeLits (charVal)

type C = 'x'

p :: Proxy C
p = Proxy @'x'

main :: IO Unit
main = print (charVal p)

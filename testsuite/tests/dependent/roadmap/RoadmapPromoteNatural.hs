-- Roadmap card promote-natural: Natural and Nat are the same kind.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.TypeLits (Nat, natVal)
import Numeric.Natural (Natural)

p :: Proxy (3 :: Natural)
p = Proxy @(3 :: Natural)

q :: Proxy (3 :: Nat)
q = p

main :: IO Unit
main = print (natVal q)

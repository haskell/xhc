-- Roadmap card data-family-promotion: a dependent match on a retained value of a data-family type refines the types.
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns, TypeFamilies #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data family DF a
data instance DF Bool = DFT | DFF

type family G (x :: DF Bool) :: Type where
  G DFT = Int
  G DFF = Bool

pick :: foreach (x :: DF Bool) -> G x -> String
pick DFT n = show (n + 0)
pick DFF b = show (not b)

main :: IO Unit
main = putStrLn (pick DFT 5)

-- Roadmap card invisible-binders-in-constructors: an @a binder in a constructor pattern.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data T where
  MkT :: forall a. Show a => a -> T

f :: T -> String
f (MkT @a y) = show (y :: a)

main :: IO Unit
main = putStrLn (f (MkT True))

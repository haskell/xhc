-- Roadmap card visible-forall-in-pattern-synonyms: the card example: a pattern synonym with a visible forall (GHC #23704).
-- This works now; the test guards it.
{-# LANGUAGE DependentTypes, NoListTuplePuns, PatternSynonyms #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data T a where
  MkT :: forall a -> a -> T a

pattern P :: forall a -> a -> T a
pattern P a y = MkT a y

get :: T Int -> Int
get (P _ y) = y

main :: IO Unit
main = print (get (P Int 5))

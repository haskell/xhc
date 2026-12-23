-- Roadmap card visible-class-variables: a class method header binds the class variable visibly (proposal #267, GHC #25352).
-- This works now; the test guards it.
{-# LANGUAGE ClassMethodHeaders, DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

class Bits b where
  bitSize b :: Int

instance Bits Bool where
  bitSize _ = 1

main :: IO Unit
main = print (bitSize Bool)

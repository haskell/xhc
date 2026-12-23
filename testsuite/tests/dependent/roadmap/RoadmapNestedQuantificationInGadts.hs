-- Roadmap card nested-quantification-in-gadts: the card example Y :: forall a. Int -> forall b -> G a b, a parenthesised forall, curried contexts, and a context before a nested forall.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

data G a b where
  X :: forall a. forall b -> Int -> G a b
  Y :: forall a. Int -> forall b -> G a b

getY :: G a b -> Int
getY (X _ n) = n
getY (Y n _) = n

data S a where
  P :: (forall a. S a)
  C :: Eq a => Show a => S a

data H a where
  MkH :: forall a. Show a => a -> forall b. Eq b => b -> b -> H a

test :: H a -> Bool
test (MkH _ y z) = y == z

main :: IO Unit
main = do
  print (getY (Y 3 Bool :: G Char Bool))
  print (test (MkH 'c' (1 :: Int) 1))

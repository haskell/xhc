-- Roadmap card invisible-type-arguments: a visible type application f @Int and a type abstraction \ @b -> in a lambda.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, RankNTypes #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

f :: forall a. Num a => a
f = 3

app :: (forall a. a -> a) -> Int
app k = k (f @Int)

main :: IO Unit
main = print (app (\ @b y -> (y :: b)))

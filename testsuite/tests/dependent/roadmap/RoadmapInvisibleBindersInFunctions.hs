-- Roadmap card invisible-binders-in-functions: an @a binder in a function equation.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)

id' :: forall a. a -> a
id' @a y = (y :: a)

main :: IO Unit
main = print (id' 'x')

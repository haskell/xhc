-- Roadmap card promote-classes: a class method at a known instance in an index, also for a retained receiver and a let-bound receiver; (==) at Bool.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (_ :> xs) = 1 + vlen xs

class Size a where
  size :: a -> Nat

instance Size Bool where
  size True = S Z
  size False = Z

v :: Vec (size True) Char
v = 'x' :> VNil

h :: foreach (x :: Bool) -> Vec (size x) Char -> Int
h _ w = vlen w

eqBool :: (True == False) :~: False
eqBool = Refl

main :: IO Unit
main = do
  print (vlen v)
  print (h True ('c' :> VNil))
  let t = True
  print (h t ('c' :> VNil))

-- Roadmap card promote-classes: a class method in a type that gets its dictionary from a constraint (LIMITATIONS L5).
-- This works now; the test guards it.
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

g :: forall a. Size a => foreach (x :: a) -> Vec (size x) Char -> Int
g _ v = vlen v

main :: IO Unit
main = do
  print (g True ('c' :> VNil))
  let t = True
  print (g t ('c' :> VNil))

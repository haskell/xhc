-- Roadmap card syntactic-unification: type syntax in term syntax: an arrow, a list type, foreach and the product sign as arguments, and exists and some with the type herald.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, UnicodeSyntax #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Exists
import GHC.Sigma
import Type.Reflection (Typeable, typeRep)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a

tyName :: forall a -> Typeable a => String
tyName a = show (typeRep @a)

tag :: forall (a :: Type) -> Int
tag _ = 0

main :: IO Unit
main = do
  putStrLn (tyName (Int -> Bool))
  putStrLn (tyName (List Int))
  print (tag (foreach (n :: Nat) -> Vec n Int) + tag (∏ (n :: Nat) -> Vec n Int))
  print (tag (type (exists b. Show b /\ b)) + tag (type (some (n :: Nat) | Vec n Int)))

-- Roadmap card dependent-sums: some (a :: Bool) | F a with refinement on a match, and a single dependent field projection.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, OverloadedRecordDot, TypeFamilies #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.Sigma (Sigma (Pair))

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (_ :> xs) = 1 + vlen xs

type family F (b :: Bool) :: Type where
  F True = Int
  F False = String

render :: (some (b :: Bool) | F b) -> String
render (Pair True n) = show (n + 0)
render (Pair False s) = s

data Inner = MkInner { size :: Nat, letters :: Vec size Char }

count :: Inner -> Int
count r = vlen r.letters

main :: IO Unit
main = do
  putStrLn (render (Pair True 5))
  putStrLn (render (Pair False "no"))
  print (count (MkInner (S (S Z)) ('a' :> 'b' :> VNil)))

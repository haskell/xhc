{-# LANGUAGE DependentTypes #-}
module GhciScopeDefs where

import Data.Kind (Type)
import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

-- A main function in scope must not change the prompt module's exports.
main :: IO Unit
main = pure ()

data Vec a (n :: Nat) where
  VNil :: Vec a Zero
  VCons :: a -> Vec a n -> Vec a (Succ n)

vreplicate :: foreach (n :: Nat) -> a -> Vec a n
vreplicate Zero _ = VNil
vreplicate (Succ n) x = VCons x (vreplicate n x)

toListVec :: Vec a n -> [a]
toListVec VNil = []
toListVec (VCons x xs) = x : toListVec xs

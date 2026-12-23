{-# LANGUAGE DependentTypes, DataKinds, GADTs, ListTuplePuns, TypeFamilies #-}
module DependentSumSites where

import Data.Kind

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

-- A dependent sum in a function signature.
inSignature :: foreach (n :: Nat) -> (some (m :: Nat) | Vec n Char) -> Int
inSignature _ _ = 0

-- A dependent sum in a constructor field.
data H where
  MkH :: foreach (n :: Nat) -> (some (m :: Nat) | Vec n Char) -> H

-- A dependent sum in the signature of a local binding.
inLet :: foreach (n :: Nat) -> Int
inLet n =
  let x :: (some (m :: Nat) | Vec n Char)
      x = undefined
  in 0

-- A dependent sum in the right-hand side of a closed type family equation.
type family G (n :: Nat) :: Type where
  G n = (some (m :: Nat) | Vec m Char)

-- A dependent sum in a class method signature.
class K a where
  method :: foreach (n :: Nat) -> (some (m :: Nat) | Vec n Char) -> a

-- A dependent sum in an expression annotation.
inAnnotation :: foreach (n :: Nat) -> Int
inAnnotation n = (undefined :: (some (m :: Nat) | Vec n Char)) `seq` 0

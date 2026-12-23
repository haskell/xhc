{-# LANGUAGE DependentTypes #-}
module NativeStrictImportedIndexedProvider where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

type Wrapped :: Nat -> Type
data Wrapped n where
  Wrap :: Bool -> Wrapped n
  Other :: Wrapped n

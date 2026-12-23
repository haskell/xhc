{-# LANGUAGE DependentTypes #-}

-- Definitions for KindPolyRetained: a retained constructor field whose domain
-- is a lifted universal kind variable can appear directly as a result index.
module KindPolyRetainedDefs (
    Nat (..),
    Lookup (..),
    LookupDec (..),
    IsBool (..),
    Is (..),
) where

import Data.Kind (Type)
import GHC.List (List)

data Nat = Z | S Nat

type Lookup :: forall a. List a -> Nat -> a -> Type
data Lookup xs i x where
    Here :: Lookup (x : xs) Z x

type LookupDec :: forall a. List a -> Nat -> Type
data LookupDec xs i where
    Found :: foreach (x :: a) -> Lookup xs i x -> LookupDec xs i

type IsBool :: Bool -> Type
data IsBool b where
    IsBool :: foreach (c :: Bool) -> IsBool c

type Is :: forall a. a -> Type
data Is x where
    Is :: foreach (y :: a) -> Is y

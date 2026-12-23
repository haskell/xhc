{-# LANGUAGE DependentTypes #-}

-- Check that non-recursive GADTs wrapping strictly positive GADTs with
-- poly-kinded existential indices pass strict positivity checking.
module TotalityExistentialPositive where

import Data.Kind (Type)
import GHC.List (List)

data N = Z | S N

data Star (r :: a -> a -> Type) (x :: a) (y :: a) where
  StarRefl :: Star r x x
  StarStep :: r x y -> Star r y z -> Star r x z

data Join (r :: a -> a -> Type) (x :: a) (y :: a) where
  MkJoin :: Star r x z -> Star r y z -> Join r x y

data Lookup (xs :: List a) (i :: N) (x :: a) where
  Here  :: Lookup (x : xs) Z x
  There :: Lookup xs i x -> Lookup (y : xs) (S i) x

data LookupAt (xs :: List a) (i :: N) where
  MkLookupAt :: Lookup xs i x -> LookupAt xs i

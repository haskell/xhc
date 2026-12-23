{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ListTuplePuns #-}

-- | Dependent case on a callback call refines branch Givens for GADT
-- constructors even when the call does not occur syntactically in the result.
module RetainedNestedCallCaseGadt where

import Data.Void (Void)
import GHC.Matchability (U)
import Prelude (Bool (..), Ordering (..))

data NotGT (o :: Ordering) where
  IsLT :: NotGT LT
  IsEQ :: NotGT EQ

data Sorted (cmp :: a %U -> a %U -> Ordering) (xs :: [a]) where
  SNil :: Sorted cmp '[]
  SOne :: forall {a} {cmp :: a %U -> a %U -> Ordering} {x :: a}. Sorted cmp '[x]
  SCons ::
    forall {a} {cmp :: a %U -> a %U -> Ordering} {x :: a} {y :: a} {ys :: [a]}.
    NotGT (cmp x y) -> Sorted cmp (y : ys) -> Sorted cmp (x : y : ys)

data Dec p = Yes p | No (p -> Void)

notGtAbsurd :: NotGT GT -> Void
notGtAbsurd x = case x of {}

decSorted :: forall a. foreach (cmp :: a -> a -> Ordering) -> foreach (xs :: [a]) -> Dec (Sorted cmp xs)
decSorted cmp xs = case xs of
  [] -> Yes SNil
  _ : [] -> Yes SOne
  x : y : ys -> case cmp x y of
    GT -> No (\case SCons notGt _ -> notGtAbsurd notGt)
    LT -> case decSorted cmp (y : ys) of
      Yes rest -> Yes (SCons IsLT rest)
      No notRest -> No (\case SCons _ rest -> notRest rest)
    EQ -> case decSorted cmp (y : ys) of
      Yes rest -> Yes (SCons IsEQ rest)
      No notRest -> No (\case SCons _ rest -> notRest rest)

sortedNotGtHead ::
  forall a.
  foreach (cmp :: a -> a -> Ordering) ->
  foreach (x :: a) ->
  foreach (y :: a) ->
  foreach (ys :: [a]) ->
  Sorted cmp (x : y : ys) ->
  Bool
sortedNotGtHead cmp x y _ s = case cmp x y of
  GT -> case s of SCons notGt _ -> case notGtAbsurd notGt of {}
  LT -> True
  EQ -> True

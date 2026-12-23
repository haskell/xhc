{-# LANGUAGE DependentTypes #-}

-- A GADT constructor that fixes its result index and has a strict field.
-- The constructor evaluates its field, so mkStrict gets no table.
module GadtFixedIndexStrictLib (Nat (..), Sort (..), STm (..), mkStrict (..)) where

data Nat = Z | S Nat

data Sort = STy | SE

data STm (s :: Sort) where
  SVar :: !Nat -> STm STy
  SEVar :: Nat -> STm SE

mkStrict :: Nat -> STm STy
mkStrict y = SVar y

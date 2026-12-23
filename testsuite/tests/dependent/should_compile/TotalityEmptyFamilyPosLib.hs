{-# LANGUAGE DependentTypes #-}
module TotalityEmptyFamilyPosLib
  ( N (..)
  , F (..)
  , constImported (..)
  ) where

data N = Z | S N

data F (n :: N) where
  FZ :: F ('S n)
  FS :: F n -> F ('S n)

constImported :: forall {n :: N} {a}. a -> F n -> a
constImported x _ = x

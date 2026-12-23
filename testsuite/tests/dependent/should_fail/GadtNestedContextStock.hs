{-# LANGUAGE GADTs, DataKinds, TypeFamilies, RankNTypes #-}
-- Without DependentTypes, a forall after a context, or a context or a forall
-- after a field of a constructor (GHC Proposal #402), gives the error of GHC
-- without DependentTypes support.
-- See Note [Nested contexts in constructor signatures without
-- DependentTypes] in GHC.Rename.Module.
module GadtNestedContextStock where

import Data.Kind (Type)

data N = Z | S N

type family Plus (m :: N) (n :: N) :: N where
  Plus Z n = n
  Plus (S m) n = S (Plus m n)

data SNat (n :: N) where
  SZ :: SNat Z
  SS :: SNat n -> SNat (S n)

data Cmp (m :: N) (n :: N) :: Type where
  Same :: Cmp m m
  Bigger :: SNat z -> (n ~ Plus m (S z)) => Cmp m n

data T a where
  Between :: Int -> Show a => a -> T a
  AfterField :: Int -> forall b. b -> T a
  AfterContext :: forall a. Show a => forall b. b -> T a
  ParenthesizedRest :: Show a => (Eq a => T a)

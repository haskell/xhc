{-# LANGUAGE DependentTypes, GADTs, TypeFamilies, DataKinds #-}

-- A synonym applies a datatype whose kind has a specified matchability.
-- The synonym keeps the default Unmatchable, so a use of the synonym
-- accepts an argument with an unmatchable arrow.
module SynonymSpecifiedMatchability where

import Data.Kind (Type)
import GHC.Matchability (Matchability (..))

type S :: forall (m :: Matchability). (Bool %m -> Bool) -> Type
data S op where
  MkS :: forall (m :: Matchability) (op :: Bool %m -> Bool). S @m op

type SynT op = S op

type family Not (b :: Bool) :: Bool where
  Not 'True = 'False
  Not 'False = 'True

g :: SynT op -> Int
g MkS = 1

k :: Int
k = g (MkS :: S Not)

type family G (x :: Type) :: Type where
  G (SynT op) = Int
  G a = Bool

class Cls a where
  cl :: a -> Int

instance Cls (SynT op) where
  cl _ = 3

data W = W (SynT Not)

h :: G (S @Unmatchable op) -> Int
h x = x

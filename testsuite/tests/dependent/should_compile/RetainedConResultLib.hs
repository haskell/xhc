{-# LANGUAGE DependentTypes #-}
-- Functions whose result type has a constructor with a retained field get
-- one table each. The indexed builder builds the tables that the ordinary
-- builder cannot build. See Note [Retained constructor fields in indexed
-- tables] in GHC.Tc.Gen.SourceClosure.
module RetainedConResultLib
  ( Nat (..), Vec (..), R (..), D (..), RU (..)
  , mkR (..), mkD (..), leafRU (..), mkRU (..)
  ) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

-- Flat field types.
data R where
  MkR :: foreach (n :: Nat) -> Bool -> R

-- A field type mentions the retained field.
data D where
  MkD :: foreach (n :: Nat) -> Vec n Bool -> D

-- Ordinary and retained constructors.
data RU where
  RULeaf :: RU
  RUNode :: foreach (k :: Nat) -> RU -> RU

mkR :: Bool -> R
mkR True = MkR Z True
mkR False = MkR (S Z) False

mkD :: Bool -> D
mkD True = MkD Z VNil
mkD False = MkD (S Z) (VCons True VNil)

-- The ordinary builder can build this right-hand side. The function still
-- gets one table.
leafRU :: Bool -> RU
leafRU _ = RULeaf

mkRU :: Bool -> RU
mkRU True = RULeaf
mkRU False = RUNode Z RULeaf

inMkR :: mkR False :~: MkR (S Z) False
inMkR = Refl

inMkD :: mkD False :~: MkD (S Z) (VCons True VNil)
inMkD = Refl

inLeafRU :: leafRU True :~: RULeaf
inLeafRU = Refl

inMkRU :: mkRU False :~: RUNode Z RULeaf
inMkRU = Refl

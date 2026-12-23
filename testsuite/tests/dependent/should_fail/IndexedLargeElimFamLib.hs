{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns, TypeFamilies #-}

-- The givens of a row mention a type family, and the rows cover every
-- constructor. The certifier cannot decide such a row, so the whole table
-- declines. IndexedLargeElimFam checks that no row reduces.
module IndexedLargeElimFamLib (Nat (..), KA (..), KG (..), W (..), w (..)) where

import Data.Kind (Type)

data Nat = Z | S Nat

data KA (n :: Nat) where
  KZ :: KA Z
  KS :: KA (S Z)

type family F (n :: Nat) :: Nat where
  F Z = Z

data KG (n :: Nat) where
  KGF :: KG (F Z)
  KGV :: KG n

data W (n :: Nat) where
  WP :: KA n -> KG n -> W n

w :: forall (n :: Nat). W n -> Type
w (WP KZ KGF) = Int
w (WP KZ KGV) = Bool
w (WP KS _) = Char

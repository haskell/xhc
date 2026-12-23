{-# LANGUAGE DependentTypes #-}
-- Result indices computed from retained fields. Each becomes a fresh
-- parameter with an equality after the fields, as for an ordinary GADT.
module RetainedResultComputed where

import Data.Kind (Type)
import Data.List (List)

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

data P (n :: Nat) = P

data CmpA (m :: Nat) (n :: Nat) where
  LTNatA :: foreach (z :: Nat) -> CmpA m (plus m (S z))

-- The match gives n ~ plus m (S z).
gapA :: CmpA m n -> (foreach (j :: Nat) -> P (plus m (S j)) -> r) -> P n -> r
gapA (LTNatA z) k p = k z p

oneThree :: CmpA (S Z) (S (S (S Z)))
oneThree = LTNatA (S Z)

-- Boxes of the Hasochism paper (Lindley and McBride, 2013), with the sizes
-- as retained fields.
data Box (w :: Nat) (h :: Nat) (p :: Nat -> Nat -> Type) where
  Stuff :: p w h -> Box w h p
  Clear :: Box w h p
  Hor   :: foreach (w1 :: Nat) -> foreach (w2 :: Nat)
        -> Box w1 h p -> Box w2 h p -> Box (plus w1 w2) h p
  Ver   :: foreach (h1 :: Nat) -> foreach (h2 :: Nat)
        -> Box w h1 p -> Box w h2 p -> Box w (plus h1 h2) p

-- The match gives w ~ plus w1 w2, and the construction needs it.
mirror :: Box w h p -> Box w h p
mirror (Hor w1 w2 l r) = Hor w1 w2 l r
mirror b = b

boxWidth :: foreach (w :: Nat) -> Box w h p -> Nat
boxWidth w _ = w

data Bit = O | I

-- A promoted constructor with a closed argument.
data Tagged (xs :: List Bit) where
  Tagged :: foreach (ys :: List Bit) -> Tagged (I : ys)

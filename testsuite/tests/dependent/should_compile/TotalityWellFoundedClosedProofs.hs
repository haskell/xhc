{-# LANGUAGE DependentTypes, GADTs #-}
module TotalityWellFoundedClosedProofs where

data Nat = Zero | Succ Nat

data LE (m :: Nat) (n :: Nat) where
  LEZero :: LE Zero n
  LESucc :: LE m n -> LE (Succ m) (Succ n)

type LT m n = LE (Succ m) n

leRefl :: foreach (n :: Nat) -> LE n n
leRefl Zero = LEZero
leRefl (Succ n) = LESucc (leRefl n)

leSuccR :: LE m n -> LE m (Succ n)
leSuccR LEZero = LEZero
leSuccR (LESucc p) = LESucc (leSuccR p)

leTrans :: LE a b -> LE b c -> LE a c
leTrans LEZero _ = LEZero
leTrans (LESucc p) (LESucc q) = LESucc (leTrans p q)

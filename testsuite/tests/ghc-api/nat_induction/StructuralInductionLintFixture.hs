{-# LANGUAGE DataKinds, TypeFamilies, UndecidableInstances #-}
module StructuralInductionLintFixture where

data Tree a = Leaf a | Fork (Tree a) (Tree a)
data Nat = Z | S Nat
data CountMode = Total | Partial | Cyclic
data NoBase = Next NoBase

type family Mirror (t :: Tree Bool) :: Tree Bool where
  Mirror ('Leaf x) = 'Leaf x
  Mirror ('Fork l r) = 'Fork (Mirror r) (Mirror l)

type family Plus (x :: Nat) (y :: Nat) :: Nat where
  Plus 'Z y = y
  Plus ('S x) y = 'S (Plus x y)

type family Count (t :: Tree Bool) :: Nat where
  Count ('Leaf _) = 'Z
  Count ('Fork l r) = 'S (Plus (Count l) (Count r))

type family PartialCount (t :: Tree Bool) :: Nat where
  PartialCount ('Leaf _) = 'Z

type family Cycle (t :: Tree Bool) :: Nat where
  Cycle ('Leaf _) = 'Z
  Cycle ('Fork l r) = CycleAgain ('Fork l r)

type family CycleAgain (t :: Tree Bool) :: Nat where
  CycleAgain ('Leaf _) = 'Z
  CycleAgain ('Fork l r) = Cycle ('Fork l r)

type family Observe (mode :: CountMode) (t :: Tree Bool) :: Nat where
  Observe _ ('Leaf _) = 'Z
  Observe 'Total ('Fork l _) = Count l
  Observe 'Partial ('Fork l _) = PartialCount l
  Observe 'Cyclic ('Fork l _) = Cycle l

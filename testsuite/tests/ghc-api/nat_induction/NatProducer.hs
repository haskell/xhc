{-# LANGUAGE DataKinds, TypeFamilies #-}
module NatProducer (Nat(..), Plus, Copy) where

data Nat = Zero | Succ Nat

type family Plus (n :: Nat) (m :: Nat) :: Nat where
  Plus 'Zero m = m
  Plus ('Succ n) m = 'Succ (Plus n m)

type family Copy (n :: Nat) :: Nat where
  Copy 'Zero = 'Zero
  Copy ('Succ n) = 'Succ (Copy n)

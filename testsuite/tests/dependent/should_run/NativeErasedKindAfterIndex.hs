{-# LANGUAGE DependentTypes #-}
-- A constructed retained argument before an erased type argument whose kind
-- mentions it. CorePrep names the index and casts the type argument by the
-- lifted kind coercion. See Note [Naming later retained domains] in
-- GHC.CoreToStg.Prep.
module Main where

import Data.Kind (Type)

data Nat = Z | S Nat
  deriving Show

data Fin :: Nat -> Type where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

data P (n :: Nat) (i :: Fin n) = MkP Int

data Box = MkBox Nat Int
  deriving Show

box :: foreach (n :: Nat) -> forall (i :: Fin n). P n i -> Box
box n (MkP k) = MkBox n k
{-# NOINLINE box #-}

-- The result type mentions the type argument.
same :: foreach (n :: Nat) -> forall (i :: Fin n). P n i -> P n i
same _ p = p
{-# NOINLINE same #-}

unP :: P n i -> Int
unP (MkP k) = k

-- A constructed index around a retained variable.
shifted :: foreach (m :: Nat) -> Box
shifted m = box (S m) @FZ (MkP 2)
{-# NOINLINE shifted #-}

-- A variable index needs no naming.
passOn :: foreach (m :: Nat) -> forall (j :: Fin m). Int -> Box
passOn m @j k = box m @j (MkP k)
{-# NOINLINE passOn #-}

main :: IO ()
main = do
  print (box (S Z) @FZ (MkP 1))
  print (shifted (S Z))
  print (unP (same (S (S Z)) @(FS FZ) (MkP 3)))
  print (passOn (S (S Z)) @(FS FZ) 4)

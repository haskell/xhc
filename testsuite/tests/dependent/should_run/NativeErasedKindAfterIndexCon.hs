{-# LANGUAGE DependentTypes #-}
-- A constructor with an erased type binder after a retained field whose kind
-- mentions that field, applied to a constructed index. This uses the CorePrep
-- cast for constructed indices.
module Main where

import Data.Kind (Type)

data Nat = Z | S Nat
  deriving Show

data Fin :: Nat -> Type where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

data P (n :: Nat) (i :: Fin n) = MkP Int

data Ix where
  MkIx :: foreach (n :: Nat) -> forall (i :: Fin n). P n i -> Ix

describe :: Ix -> (Nat, Int)
describe (MkIx n (MkP k)) = (n, k)

closed :: Ix
closed = MkIx (S Z) @FZ (MkP 1)
{-# NOINLINE closed #-}

open :: foreach (m :: Nat) -> Ix
open m = MkIx (S m) @FZ (MkP 2)
{-# NOINLINE open #-}

main :: IO ()
main = do
  print (describe closed)
  print (describe (open (S Z)))

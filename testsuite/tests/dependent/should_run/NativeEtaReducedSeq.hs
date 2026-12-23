{-# LANGUAGE DependentTypes #-}

-- An eta-reduced Type-valued definition keeps its runtime value. Here the
-- partial application diverges under seq, so GHC must not eta-expand it.
module Main where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Kind (Type)
import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)

finSucc :: Nat -> Type
finSucc x = Fin (Succ x)

h2 :: Nat -> Nat -> Type
h2 Zero = finSucc
h2 (Succ _) = finSucc

g :: Nat -> Type
g = h2 (error "boom")

hN :: Nat -> Nat -> Nat
hN Zero = Succ
hN (Succ _) = Succ

gN :: Nat -> Nat
gN = hN (error "boom")

observe :: a -> IO Unit
observe x = do
  r <- try (evaluate (x `seq` ()))
  putStrLn (either (\(ErrorCall msg) -> "bottom: " ++ msg) (const "whnf") r)

main :: IO Unit
main = do
  observe g
  observe gN

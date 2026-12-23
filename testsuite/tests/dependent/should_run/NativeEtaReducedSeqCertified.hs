{-# LANGUAGE DependentTypes #-}

-- Eta-reduced Type-valued definitions keep their runtime values when the
-- head has a source table. h2c and finSucc are certified: 'certified' uses
-- h2c in a type. k matches on one argument and returns a function, so
-- k (error "boom") diverges under seq. A partial application of the
-- two-argument h2c does not.
module Main where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Kind (Type)
import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)

finSucc :: Nat -> Type
finSucc x = Fin (Succ x)

h2c :: Nat -> Nat -> Type
h2c Zero y = Fin (Succ y)
h2c (Succ _) y = Fin (Succ y)

certified :: h2c Zero Zero
certified = FZ

k :: Nat -> Nat -> Type
k Zero = finSucc
k (Succ _) = finSucc

g1 :: Nat -> Type
g1 = finSucc

gP :: Nat -> Type
gP = h2c (error "boom")

gK :: Nat -> Type
gK = k (error "boom")

hC :: Nat -> Type
hC = k (error "boom")

gC :: Nat -> Type
gC = hC

observe :: a -> IO Unit
observe x = do
  r <- try (evaluate (x `seq` ()))
  putStrLn (either (\(ErrorCall msg) -> "bottom: " ++ msg) (const "whnf") r)

main :: IO Unit
main = do
  observe g1
  observe gP
  observe gK
  observe gC
  case certified of FZ -> putStrLn "certified"

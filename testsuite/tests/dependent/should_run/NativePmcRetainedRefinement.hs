{-# LANGUAGE DependentTypes, DataKinds, GADTs #-}
module Main (main) where

import Data.Kind (Type)

data Scope = Bounds Bool Bool
data Input :: Scope -> Type where
  A :: Input (Bounds a b)
  B :: Input (Bounds a b)
  C :: Input (Bounds a b)

data Expr = Nat | Retained | Ordinary

erase :: Input s -> Expr
erase A = Nat
erase B = Retained
erase C = Ordinary

data Proof (expr :: Expr) where
  NatRule :: Proof Nat
  RetRule :: Proof Retained
  DataRule :: Proof Ordinary

{-# NOINLINE classify #-}
classify :: foreach (t :: Input s) -> Maybe (Proof (erase t)) -> String
classify _ proof = case proof of
  Just NatRule{} -> "nat"
  Just RetRule{} -> "nat-retained"
  Just DataRule{} -> "data-fix"
  Nothing -> "none"

main :: IO ()
main = mapM_ putStrLn
  [ classify (A :: Input (Bounds False False)) (Just NatRule)
  , classify (B :: Input (Bounds True False)) (Just RetRule)
  , classify (C :: Input (Bounds True True)) (Just DataRule)
  ]

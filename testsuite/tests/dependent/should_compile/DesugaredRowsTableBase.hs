{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- The datatypes and helpers of DesugaredRowsTableLib. At -O1 the
-- Simplifier inlines substVar and thick into the functions of that
-- module.
module DesugaredRowsTableBase where

import GHC.List (List)

data Nat = Z | S Nat

data Sort = STy | SE

data Field = FOne Sort | FUnder Field

data Tm (s :: Sort) where
  Var :: Nat -> Tm s
  Con :: Args fs -> Tm s

data Args (fs :: List Field) where
  ANil :: Args []
  ACons :: Arg f -> Args fs -> Args (f : fs)

data Arg (f :: Field) where
  Here :: Tm s -> Arg (FOne s)
  Under :: Arg f -> Arg (FUnder f)

data Repl = Repl Nat

shiftVar :: Nat -> Nat -> Nat
shiftVar Z x = S x
shiftVar (S c) Z = Z
shiftVar (S c) (S x) = S (shiftVar c x)

thick :: Nat -> Nat -> Maybe Nat
thick Z Z = Nothing
thick Z (S x) = Just x
thick (S c) Z = Just Z
thick (S c) (S x) = succMaybe (thick c x)

succMaybe :: Maybe Nat -> Maybe Nat
succMaybe Nothing = Nothing
succMaybe (Just n) = Just (S n)

shiftRepl :: Nat -> Repl -> Repl
shiftRepl c (Repl n) = Repl (shiftVar c n)

substVar :: Repl -> Maybe Nat -> Nat
substVar (Repl n) Nothing = n
substVar r (Just y) = y

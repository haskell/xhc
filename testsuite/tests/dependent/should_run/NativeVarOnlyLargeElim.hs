{-# LANGUAGE DependentTypes #-}

module Main where

import Data.Kind (Type)
import GHC.Tuple (Unit)
import GHC.Matchability (U)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

idAt :: forall (b :: Nat %U -> Type). b Zero -> b Zero
idAt x = x

-- Lambda-bound Type-returning function used unsaturated before its definition.
u1 :: Fin (Succ Zero)
u1 = idAt @finSuccLam FZ

finSuccLam :: Nat -> Type
finSuccLam = \x -> Fin (Succ x)

-- Single-clause variable-only equation used unsaturated before its definition.
u2 :: Fin (Succ Zero)
u2 = idAt @finSuccEq FZ

finSuccEq :: Nat -> Type
finSuccEq x = Fin (Succ x)

-- Lambda-case large elimination used unsaturated before its definition.
u3 :: Fin (Succ Zero)
u3 = idAt @finSuccCase FZ

finSuccCase :: Nat -> Type
finSuccCase = \case
  Zero   -> Fin (Succ Zero)
  Succ n -> Fin (Succ (Succ n))

-- Higher-kinded Type -> Type lambda used unsaturated.
idType :: forall (f :: Type %U -> Type). f Int -> f Int
idType x = x

myIdTy :: Type -> Type
myIdTy = \a -> a

u4 :: Int
u4 = idType @myIdTy 42

-- Multi-argument lambda-bound Type-returning function.
eitherTy :: Type -> Type -> Type
eitherTy = \a b -> Either a b

u5 :: eitherTy Int Bool
u5 = Right True

main :: IO Unit
main = case (u1, u2, u3, u4, u5) of
  (FZ, FZ, FZ, 42, Right True) -> putStrLn "var-only-large-elim-ok"
  _ -> error "unexpected"

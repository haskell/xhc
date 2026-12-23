{-# LANGUAGE DependentTypes #-}

-- A where clause or a let in the RHS of a Type-valued function must not
-- change how GHC reads the RHS. Fin resolves to the type constructor.
module NativeTypeRhsLocalBinds where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

signedWhere :: Nat -> Type
signedWhere x = Fin x
  where
    z :: Nat
    z = Zero

unsignedWhere :: Nat -> Type
unsignedWhere x = Fin (Succ x)
  where
    z = Zero

rhsLet :: Nat -> Type
rhsLet x = let z = Zero in Fin x

nestedLet :: Nat -> Type
nestedLet x = let y = x in let z = Zero in Fin (Succ x)

{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- A constructor with a retained field 'k' can appear in a type when a later
-- field mentions 'k' below another type constructor (here 'List'), as it can
-- when 'k' is the final argument of the field type ('Ty k').
module NativePromotedRetainedField where

import Data.Kind (Type)
import GHC.List (List)

data Nat = Z | S Nat

data Ty (n :: Nat) where
  Var :: Ty (S n)
  Arr :: Ty n -> Ty n -> Ty n

-- A datatype declaration: an arity, and field types over that many
-- parameters.
data Decl where
  MkDecl :: foreach (k :: Nat) -> List (Ty k) -> Decl

data DeclOne where
  MkDeclOne :: foreach (k :: Nat) -> Ty k -> DeclOne

type P :: Decl -> Type
data P d = P

type POne :: DeclOne -> Type
data POne d = POne

declOne :: POne (MkDeclOne (S Z) Var)
declOne = POne

decl :: P (MkDecl (S Z) [Var])
decl = P

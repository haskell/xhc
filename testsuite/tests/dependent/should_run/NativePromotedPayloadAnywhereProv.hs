{-# LANGUAGE DependentTypes #-}
-- Retained constructors whose later fields mention the retained binder in
-- a position other than the final argument.
module NativePromotedPayloadAnywhereProv where

import Data.Kind (Type)
import GHC.List (List)

data Nat = Z | S Nat

toInt :: Nat -> Int
toInt Z = 0
toInt (S n) = 1 + toInt n

data Ty (n :: Nat) where
  Var :: Ty (S n)
  Arr :: Ty n -> Ty n -> Ty n

data Two a b = Two a b

-- The binder below a list.
data Decl where
  MkDecl :: foreach (k :: Nat) -> List (Ty k) -> Decl

-- The binder in the first argument of a pair.
data Pinned where
  MkPinned :: foreach (k :: Nat) -> Two (Ty k) Nat -> Pinned

arity :: Decl -> Nat
arity (MkDecl k _) = k

fieldCount :: Decl -> Int
fieldCount (MkDecl _ tys) = length tys

pinned :: Pinned -> Nat
pinned (MkPinned k (Two _ n)) = n

pinnedIndex :: Pinned -> Nat
pinnedIndex (MkPinned k _) = k

-- A function with a retained argument of the promoted type.
type P :: Decl -> Type
data P d = P

usesDecl :: foreach (d :: Decl) -> P d -> Nat
usesDecl (MkDecl k _) _ = k

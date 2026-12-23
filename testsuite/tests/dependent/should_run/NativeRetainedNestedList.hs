{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- A retained field is the result index of its constructor, and its domain
-- reaches one datatype at two instantiations: List E reaches List T through
-- E and T, and List Ty reaches List Expr through the mutually recursive Ty
-- and Expr.
module Main where

import Data.Kind (Type)
import GHC.List (List)
import GHC.Tuple (Unit)

data T = Leaf | Node (List T)

data E = MkE T

type IsT :: List T -> Type
data IsT ts where
  IsT :: foreach (h :: List T) -> IsT h

type IsEs :: List E -> Type
data IsEs es where
  IsEs :: foreach (h :: List E) -> IsEs h

type IsTss :: List (List T) -> Type
data IsTss tss where
  IsTss :: foreach (h :: List (List T)) -> IsTss h

data Ty = TBase | TApp (List Expr)

data Expr = EVar | ETys (List Ty)

type IsTys :: List Ty -> Type
data IsTys us where
  IsTys :: foreach (us :: List Ty) -> IsTys us

sizeT :: T -> Int
sizeT Leaf = 1
sizeT (Node ts) = 1 + sum (map sizeT ts)

sizeEs :: IsEs h -> Int
sizeEs (IsEs h) = sum [sizeT t | MkE t <- h]

sizeTss :: IsTss h -> Int
sizeTss (IsTss h) = sum (map (sum . map sizeT) h)

sizeTy :: Ty -> Int
sizeTy TBase = 1
sizeTy (TApp es) = 1 + sum (map sizeExpr es)

sizeExpr :: Expr -> Int
sizeExpr EVar = 1
sizeExpr (ETys us) = 1 + sum (map sizeTy us)

sizeTys :: IsTys us -> Int
sizeTys (IsTys us) = sum (map sizeTy us)

knownTys :: IsTys (TApp (ETys (TBase : []) : []) : [])
knownTys = IsTys [TApp [ETys [TBase]]]

known :: IsEs (MkE Leaf : MkE (Node (Leaf : [])) : [])
known = IsEs [MkE Leaf, MkE (Node [Leaf])]

main :: IO Unit
main = do
  print (sizeEs (IsEs [MkE Leaf, MkE (Node [Leaf, Node []])]))
  print (sizeEs known)
  print (sizeTss (IsTss [[Leaf], [Node [Leaf]]]))
  print (sizeTys (IsTys [TBase, TApp [EVar, ETys [TBase]]]))
  print (sizeTys knownTys)

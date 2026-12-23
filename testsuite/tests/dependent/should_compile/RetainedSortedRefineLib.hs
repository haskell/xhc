{-# LANGUAGE DependentTypes, NoListTuplePuns, StandaloneKindSignatures, TypeFamilies, UndecidableInstances #-}
{-# OPTIONS_GHC -O1 #-}
-- Provider module for dependent branch refinement on sorted datatypes with
-- post-field nominal equalities and homogeneous retained result equalities.
module RetainedSortedRefineLib where

data Nat = Z | S Nat

data Sort = Expr | Ty

data Sorts = SNil | SCons Sort Sorts

data Op = Add | Lam | Arr

sortOf :: Op -> Sort
sortOf Add = Expr
sortOf Lam = Expr
sortOf Arr = Ty

arity :: Op -> Sorts
arity Add = SCons Expr (SCons Expr SNil)
arity Lam = SCons Ty (SCons Expr SNil)
arity Arr = SCons Ty (SCons Ty SNil)

data HasVar (s :: Sort) where
  HasExpr :: HasVar Expr

data Tree = Leaf | Branch Tree Tree

revTree :: Tree -> Tree
revTree Leaf         = Leaf
revTree (Branch l r) = Branch (revTree r) (revTree l)

-- 1. Ordinary Var with post-field nominal equality Con.
data TmEq (s :: Sort) where
  VarEq :: HasVar s -> Nat -> TmEq s
  ConEq :: foreach (o :: Op) -> (s ~ sortOf o) => ArgsEq (arity o) -> TmEq s

data ArgsEq (ss :: Sorts) where
  ANilEq  :: ArgsEq SNil
  AConsEq :: TmEq s -> ArgsEq ss -> ArgsEq (SCons s ss)

type IsVarEq :: forall (s :: Sort). TmEq s -> Bool
type family IsVarEq t where
  IsVarEq ('VarEq _ _) = True
  IsVarEq ('ConEq _ _) = False

type ShapeTmEq :: forall (s :: Sort). TmEq s -> Tree
type family ShapeTmEq t where
  ShapeTmEq ('VarEq _ _)  = 'Leaf
  ShapeTmEq ('ConEq _ as) = ShapeArgsEq as

type ShapeArgsEq :: forall (ss :: Sorts). ArgsEq ss -> Tree
type family ShapeArgsEq as where
  ShapeArgsEq 'ANilEq         = 'Leaf
  ShapeArgsEq ('AConsEq t as) = 'Branch (ShapeTmEq t) (ShapeArgsEq as)

type RevShapeTmEq :: forall (s :: Sort). TmEq s -> Tree
type family RevShapeTmEq t where
  RevShapeTmEq ('VarEq _ _)  = 'Leaf
  RevShapeTmEq ('ConEq _ as) = RevShapeArgsEq as

type RevShapeArgsEq :: forall (ss :: Sorts). ArgsEq ss -> Tree
type family RevShapeArgsEq as where
  RevShapeArgsEq 'ANilEq         = 'Leaf
  RevShapeArgsEq ('AConsEq t as) = 'Branch (RevShapeArgsEq as) (RevShapeTmEq t)

-- 2. Retained-result Var with post-field nominal equality Con.
data TmMix (s :: Sort) where
  VarMix :: foreach (s :: Sort) -> Nat -> TmMix s
  ConMix :: foreach (o :: Op) -> (s ~ sortOf o) => ArgsMix (arity o) -> TmMix s

data ArgsMix (ss :: Sorts) where
  ANilMix  :: ArgsMix SNil
  AConsMix :: TmMix s -> ArgsMix ss -> ArgsMix (SCons s ss)

type ShapeTmMix :: forall (s :: Sort). TmMix s -> Tree
type family ShapeTmMix t where
  ShapeTmMix ('VarMix _ _)  = 'Leaf
  ShapeTmMix ('ConMix _ as) = ShapeArgsMix as

type ShapeArgsMix :: forall (ss :: Sorts). ArgsMix ss -> Tree
type family ShapeArgsMix as where
  ShapeArgsMix 'ANilMix         = 'Leaf
  ShapeArgsMix ('AConsMix t as) = 'Branch (ShapeTmMix t) (ShapeArgsMix as)

type RevShapeTmMix :: forall (s :: Sort). TmMix s -> Tree
type family RevShapeTmMix t where
  RevShapeTmMix ('VarMix _ _)  = 'Leaf
  RevShapeTmMix ('ConMix _ as) = RevShapeArgsMix as

type RevShapeArgsMix :: forall (ss :: Sorts). ArgsMix ss -> Tree
type family RevShapeArgsMix as where
  RevShapeArgsMix 'ANilMix         = 'Leaf
  RevShapeArgsMix ('AConsMix t as) = 'Branch (RevShapeArgsMix as) (RevShapeTmMix t)

-- 3. Retained-result Var and computed-result Con.
data TmRes (s :: Sort) where
  VarRes :: foreach (s :: Sort) -> Nat -> TmRes s
  ConRes :: foreach (o :: Op) -> ArgsRes (arity o) -> TmRes (sortOf o)

data ArgsRes (ss :: Sorts) where
  ANilRes  :: ArgsRes SNil
  AConsRes :: TmRes s -> ArgsRes ss -> ArgsRes (SCons s ss)

-- 4. Trailing post-field nominal equality after the last field.
data TmTrail (s :: Sort) where
  VarTrail :: HasVar s -> Nat -> TmTrail s
  ConTrail :: foreach (o :: Op) -> ArgsEq (arity o) -> (s ~ sortOf o) => TmTrail s

type ShapeTmTrail :: forall (s :: Sort). TmTrail s -> Tree
type family ShapeTmTrail t where
  ShapeTmTrail ('VarTrail _ _)  = 'Leaf
  ShapeTmTrail ('ConTrail _ as) = ShapeArgsEq as

type RevShapeTmTrail :: forall (s :: Sort). TmTrail s -> Tree
type family RevShapeTmTrail t where
  RevShapeTmTrail ('VarTrail _ _)  = 'Leaf
  RevShapeTmTrail ('ConTrail _ as) = RevShapeArgsEq as

-- 5. Combined post-field equality with retained result equality, and multiple
-- post-field equalities at distinct positions.
data BothTm (m :: Nat) (s :: Sort) where
  BothBase :: foreach (s :: Sort) -> Nat -> BothTm m s
  BothCon  :: foreach (o :: Op) -> (m ~ S Z) => Nat -> BothTm m (sortOf o)
  BothTwo  :: foreach (o :: Op) -> (s ~ sortOf o) => foreach (n :: Nat) -> (m ~ S n) => BothTm m s

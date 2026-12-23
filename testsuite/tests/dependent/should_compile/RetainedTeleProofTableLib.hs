{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- A retained constructor with an equality binder between its fields gets
-- indexed source tables. The equation quantifies a pattern coercion variable
-- for the equality binder.
module RetainedTeleProofTableLib
  ( Nat (..), Sort (..), Field (..), Op (..), sortOf (..), arity (..)
  , Tm (..), Args (..), Arg (..), Box (..), TmDef (..)
  , plus (..), sizeTm (..), sizeArgs (..), sizeArg (..), isVar (..), isLeafDef (..)
  , mkBoxCon (..), unBoxCon (..)
  ) where

import GHC.List (List)

data Nat = Z | S Nat

data Sort = STy | SE

data Field = FOne Sort | FUnder Field

data Op = OAll | OArr | OApp

sortOf :: Op -> Sort
sortOf OAll = STy
sortOf OArr = STy
sortOf OApp = SE

arity :: Op -> List Field
arity OAll = [FUnder (FOne STy)]
arity OArr = [FOne STy, FOne STy]
arity OApp = [FOne SE, FOne SE]

data Tm (s :: Sort) where
  Var :: foreach (s :: Sort) -> Nat -> Tm s
  Con :: foreach (o :: Op) -> (s ~ sortOf o) => Args (arity o) -> Tm s

data Args (fs :: List Field) where
  ANil  :: Args []
  ACons :: Arg f -> Args fs -> Args (f : fs)

data Arg (f :: Field) where
  Here  :: Tm s -> Arg (FOne s)
  Under :: Arg f -> Arg (FUnder f)

data Box (s :: Sort) where
  BoxCon :: foreach (o :: Op) -> (s ~ sortOf o) => Nat -> Box s

data TmDef (s :: Sort) where
  LeafDef :: TmDef STy
  ConDef  :: foreach (o :: Op) -> (s ~ sortOf o) => Nat -> TmDef s

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

sizeTm :: forall {s :: Sort}. Tm s -> Nat
sizeTm (Var _ _) = S Z
sizeTm (Con _ as) = S (sizeArgs as)

sizeArgs :: forall {fs :: List Field}. Args fs -> Nat
sizeArgs ANil = Z
sizeArgs (ACons a as) = plus (sizeArg a) (sizeArgs as)

sizeArg :: forall {f :: Field}. Arg f -> Nat
sizeArg (Here t) = sizeTm t
sizeArg (Under a) = sizeArg a

isVar :: forall {s :: Sort}. Tm s -> Bool
isVar (Var _ _) = True
isVar (Con _ _) = False

-- A DEFAULT branch expands ConDef through freshAltBinders.
isLeafDef :: forall {s :: Sort}. TmDef s -> Bool
isLeafDef LeafDef = True
isLeafDef _ = False

mkBoxCon :: foreach (o :: Op) -> Nat -> Box (sortOf o)
mkBoxCon o n = BoxCon o n

unBoxCon :: forall {s :: Sort}. Box s -> Nat
unBoxCon (BoxCon _ n) = n

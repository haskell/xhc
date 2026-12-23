{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Rebuilding a constructor with a telescope equality proof produces a zapped
-- nominal UnivCo in Core. The certifier accepts the zapped proof when its
-- dependencies are in the row's proof binders and its endpoints match a
-- pattern CoVar, emitting CoVarCo rather than UnivCo.
module RetainedTeleZappedTableLib
  ( Nat (..), Sort (..), Field (..), Op (..)
  , sortOf (..), arity (..), Tm (..), Args (..), Arg (..)
  , shiftVar (..), shiftTm (..), shiftArgs (..), shiftArg (..)
  ) where

import GHC.List (List)

data Nat = Z | S Nat

data Sort = STy | SE

data Field = FOne Sort | FUnder Field

data Op = OAll | OArr | OLam | OApp

sortOf :: Op -> Sort
sortOf OAll = STy
sortOf OArr = STy
sortOf OLam = SE
sortOf OApp = SE

arity :: Op -> List Field
arity OAll = [FUnder (FOne STy)]
arity OArr = [FOne STy, FOne STy]
arity OLam = [FOne STy, FUnder (FOne SE)]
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

shiftVar :: Nat -> Nat -> Nat
shiftVar Z x         = S x
shiftVar (S _) Z     = Z
shiftVar (S c) (S x) = S (shiftVar c x)

shiftTm :: forall {s :: Sort}. Nat -> Tm s -> Tm s
shiftTm c (Var s x)  = Var s (shiftVar c x)
shiftTm c (Con o as) = Con o (shiftArgs c as)

shiftArgs :: forall {fs :: List Field}. Nat -> Args fs -> Args fs
shiftArgs _ ANil         = ANil
shiftArgs c (ACons a as) = ACons (shiftArg c a) (shiftArgs c as)

shiftArg :: forall {f :: Field}. Nat -> Arg f -> Arg f
shiftArg c (Here t)  = Here (shiftTm c t)
shiftArg c (Under a) = Under (shiftArg (S c) a)

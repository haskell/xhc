{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Intrinsically sorted generic syntax with a computed constructor result index.
-- Shifting and substitution are mutually recursive over Tm, Args, and Arg.
-- Substitution calls the ordinary caller shiftRepl under a binder without an
-- in-module type-level demand.
module RetainedSortedResultDescLib
  ( Nat (..)
  , Sort (..)
  , Field (..)
  , Op (..)
  , sortOf (..)
  , arity (..)
  , Tm (..)
  , Args (..)
  , Arg (..)
  , Repl (..)
  , shiftVar (..)
  , thick (..)
  , succMaybe (..)
  , shiftTm (..)
  , shiftArgs (..)
  , shiftArg (..)
  , shiftRepl (..)
  , pick (..)
  , substVar (..)
  , substTm (..)
  , substArgs (..)
  , substArg (..)
  ) where

import GHC.List (List)

data Nat = Z | S Nat

data Sort = STy | SE

data Field = FOne Sort | FUnder Field

data Op = OAll | OArr | OLam | OApp | OTy

sortOf :: Op -> Sort
sortOf OAll = STy
sortOf OArr = STy
sortOf OLam = SE
sortOf OApp = SE
sortOf OTy  = SE

arity :: Op -> List Field
arity OAll = [FUnder (FOne STy)]
arity OArr = [FOne STy, FOne STy]
arity OLam = [FOne STy, FUnder (FOne SE)]
arity OApp = [FOne SE, FOne SE]
arity OTy  = [FOne STy]

data Tm (s :: Sort) where
  Var :: foreach (s :: Sort) -> Nat -> Tm s
  Con :: foreach (o :: Op) -> Args (arity o) -> Tm (sortOf o)

data Args (fs :: List Field) where
  ANil  :: Args []
  ACons :: Arg f -> Args fs -> Args (f : fs)

data Arg (f :: Field) where
  Here  :: Tm s -> Arg (FOne s)
  Under :: Arg f -> Arg (FUnder f)

data Repl = Repl (Tm STy) (Tm SE)

shiftVar :: Nat -> Nat -> Nat
shiftVar Z x         = S x
shiftVar (S _) Z     = Z
shiftVar (S c) (S x) = S (shiftVar c x)

thick :: Nat -> Nat -> Maybe Nat
thick Z Z         = Nothing
thick Z (S x)     = Just x
thick (S _) Z     = Just Z
thick (S c) (S x) = succMaybe (thick c x)

succMaybe :: Maybe Nat -> Maybe Nat
succMaybe Nothing  = Nothing
succMaybe (Just y) = Just (S y)

shiftTm :: forall {s :: Sort}. Nat -> Tm s -> Tm s
shiftTm c (Var s x)  = Var s (shiftVar c x)
shiftTm c (Con o as) = Con o (shiftArgs c as)

shiftArgs :: forall {fs :: List Field}. Nat -> Args fs -> Args fs
shiftArgs _ ANil         = ANil
shiftArgs c (ACons a as) = ACons (shiftArg c a) (shiftArgs c as)

shiftArg :: forall {f :: Field}. Nat -> Arg f -> Arg f
shiftArg c (Here t)  = Here (shiftTm c t)
shiftArg c (Under a) = Under (shiftArg (S c) a)

shiftRepl :: Nat -> Repl -> Repl
shiftRepl c (Repl a e) = Repl (shiftTm c a) (shiftTm c e)

pick :: foreach (s :: Sort) -> Repl -> Tm s
pick STy (Repl a _) = a
pick SE  (Repl _ e) = e

substVar :: foreach (s :: Sort) -> Repl -> Maybe Nat -> Tm s
substVar s _ (Just y) = Var s y
substVar s r Nothing  = pick s r

substTm :: forall {s :: Sort}. Nat -> Repl -> Tm s -> Tm s
substTm c r (Var s x)  = substVar s r (thick c x)
substTm c r (Con o as) = Con o (substArgs c r as)

substArgs :: forall {fs :: List Field}. Nat -> Repl -> Args fs -> Args fs
substArgs _ _ ANil         = ANil
substArgs c r (ACons a as) = ACons (substArg c r a) (substArgs c r as)

substArg :: forall {f :: Field}. Nat -> Repl -> Arg f -> Arg f
substArg c r (Here t)  = Here (substTm c r t)
substArg c r (Under a) = Under (substArg (S c) (shiftRepl Z r) a)

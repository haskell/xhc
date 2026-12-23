{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}

-- Exhaustive dependent matches lowered to generated case trees must be
-- verified as total by GHC's pattern-match checker.
module TotalityDependentMatch where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))

data Nat = Zero | Succ Nat

plus :: Nat -> Nat -> Nat
plus Zero     m = m
plus (Succ n) m = Succ (plus n m)

data Vec a (n :: Nat) where
  VNil  :: Vec a Zero
  VCons :: a -> Vec a n -> Vec a (Succ n)

-- Refined single-constructor split (split_second_col).
splitHead :: forall a m. foreach (n :: Nat) -> foreach (xs :: Vec a (plus n m)) -> Proxy xs
splitHead Zero     _            = Proxy
splitHead (Succ n) (VCons _ xs) = case splitHead @a @m n xs of
  Proxy -> Proxy

data Thin (m :: Nat) (n :: Nat) where
  TNil  :: Thin Zero Zero
  TDrop :: Thin m n -> Thin m (Succ n)
  TKeep :: Thin m n -> Thin (Succ m) (Succ n)

compThin :: Thin m n -> Thin k m -> Thin k n
compThin TNil        TNil        = TNil
compThin (TDrop th1) th2         = TDrop (compThin th1 th2)
compThin (TKeep th1) (TDrop th2) = TDrop (compThin th1 th2)
compThin (TKeep th1) (TKeep th2) = TKeep (compThin th1 th2)

congTDrop :: x :~: y -> TDrop x :~: TDrop y
congTDrop Refl = Refl

congTKeep :: x :~: y -> TKeep x :~: TKeep y
congTKeep Refl = Refl

-- 3-argument dependent clause tree (compileDepClauseCols).
compThinAssoc ::
  foreach (th1 :: Thin m n) ->
  foreach (th2 :: Thin k m) ->
  foreach (th3 :: Thin j k) ->
  compThin (compThin th1 th2) th3 :~: compThin th1 (compThin th2 th3)
compThinAssoc TNil TNil TNil = Refl
compThinAssoc (TDrop th1) th2 th3 = congTDrop (compThinAssoc th1 th2 th3)
compThinAssoc (TKeep th1) (TDrop th2) th3 = congTDrop (compThinAssoc th1 th2 th3)
compThinAssoc (TKeep th1) (TKeep th2) (TDrop th3) = congTDrop (compThinAssoc th1 th2 th3)
compThinAssoc (TKeep th1) (TKeep th2) (TKeep th3) = congTKeep (compThinAssoc th1 th2 th3)

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

data Sub (f :: Nat -> Type) (m :: Nat) (n :: Nat) where
  SNil  :: Sub f Zero n
  SCons :: f n -> Sub f m n -> Sub f (Succ m) n

lookupSub :: Fin m -> Sub f m n -> f n
lookupSub FZ     (SCons v _)    = v
lookupSub (FS i) (SCons _ rest) = lookupSub i rest

shiftFinSub :: Sub Fin m n -> Sub Fin m (Succ n)
shiftFinSub SNil           = SNil
shiftFinSub (SCons v rest) = SCons (FS v) (shiftFinSub rest)

-- 2-argument dependent clause tree where SNil is ruled out by Fin m.
lookupShiftFinSub ::
  foreach (i :: Fin m) ->
  foreach (sub :: Sub Fin m n) ->
  lookupSub i (shiftFinSub sub) :~: FS (lookupSub i sub)
lookupShiftFinSub FZ     (SCons _ _)    = Refl
lookupShiftFinSub (FS i) (SCons _ rest) = lookupShiftFinSub i rest

compFinSub :: Sub Fin m n -> Sub Fin k m -> Sub Fin k n
compFinSub _    SNil           = SNil
compFinSub sub1 (SCons v rest) = SCons (lookupSub v sub1) (compFinSub sub1 rest)

-- 3-argument dependent clause tree with wildcard first column.
lookupCompFinSub ::
  foreach (sub1 :: Sub Fin m n) ->
  foreach (sub2 :: Sub Fin k m) ->
  foreach (i :: Fin k) ->
  lookupSub i (compFinSub sub1 sub2) :~: lookupSub (lookupSub i sub2) sub1
lookupCompFinSub _    SNil           i      = case i of {}
lookupCompFinSub _    (SCons _ _)    FZ     = Refl
lookupCompFinSub sub1 (SCons _ rest) (FS i) = lookupCompFinSub sub1 rest i

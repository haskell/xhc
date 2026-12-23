{-# LANGUAGE DependentTypes, EmptyCase, NoListTuplePuns #-}
-- | Regression test: tcEmptyRetainedScrutinee must not leak temporary Given
-- decomposition CoVars created by runTcS/tcCheckGivens into Core.
module NativeEmptyScrutineeGivenEvBinds where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))
import GHC.Types (List)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

data Bounds = MkBounds Nat Nat

data RTy = RTVar Nat | RTArr RTy RTy | RTAll RTy

data STy (b :: Bounds) where
  STVar :: Fin n -> STy (MkBounds d n)
  STArr :: STy (MkBounds d n) -> STy (MkBounds d n) -> STy (MkBounds d n)
  STAll :: STy (MkBounds d (Succ n)) -> STy (MkBounds d n)

finToNat :: Fin n -> Nat
finToNat FZ     = Zero
finToNat (FS k) = Succ (finToNat k)

forgetTy :: STy b -> RTy
forgetTy (STVar i)   = RTVar (finToNat i)
forgetTy (STArr a b) = RTArr (forgetTy a) (forgetTy b)
forgetTy (STAll a)   = RTAll (forgetTy a)

lenCtx :: List Nat -> Nat
lenCtx []       = Zero
lenCtx (_ : xs) = Succ (lenCtx xs)

flagTy :: Nat -> RTy -> Bool
flagTy _ (RTVar _)   = True
flagTy x (RTArr a b) = if flagTy x a then flagTy x b else False
flagTy x (RTAll a)   = flagTy (Succ x) a

data Is (a :: Type) (x :: a) where
  Is :: foreach (x :: a) -> Is a x

data ImageTy (b :: Bounds) (r :: RTy) where
  ImageTy :: Is (STy b) sc -> forgetTy sc :~: r -> ImageTy b r

data PF (f :: RTy) where
  PFArr :: PF a -> PF b -> PF (RTArr a b)

data WF (f :: RTy) where
  WFArr :: WF a -> WF b -> WF (RTArr a b)

data Res (f :: RTy) where
  MkRes :: Res f

pushSound
  :: foreach (ps :: List Nat) (x :: Nat) (f :: RTy)
  -> ImageTy (MkBounds (lenCtx ps) (lenCtx ps)) f
  -> WF f
  -> PF f
  -> Res f
pushSound ps x f scF wfF pf = case pf of
  PFArr pa pb -> case wfF of
    WFArr wfA wfB -> case f of
      RTArr a0 b0 -> case flagTy x (RTArr a0 b0) of
        True -> MkRes
        False -> case scF of
          ImageTy (Is sc) eq -> case sc of
            STArr scA scB -> case eq of
              Refl -> case pushSound ps x a0 (ImageTy (Is scA) Refl) wfA pa of
                MkRes -> MkRes
            STVar _ -> case eq of {}
            STAll _ -> case eq of {}

{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneKindSignatures #-}
module NativeMillerExistentialGivenFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (Matchability (..))

data Inspect (lhs :: b) where
  Reveal :: foreach (y :: b) -> (lhs :~: y) -> Inspect lhs

data RelWithWitness (a :: Type) (x :: Type) (y :: Type) (relH :: x -> y -> a -> Type) (v :: x) (w :: y) where
  MkRelWithWitness ::
    forall (a :: Type) (x :: Type) (y :: Type) (relH :: x -> y -> a -> Type) (v :: x) (w :: y).
    foreach (r :: a) -> relH v w r -> RelWithWitness a x y relH v w

type PolyGr :: forall (x :: Type) -> forall (y :: Type) -> forall {m :: Matchability}. (x %m -> y %m -> Type) -> Type
data PolyGr x y gr where
  MkPolyGr ::
    forall (x :: Type) (y :: Type) {m :: Matchability} (gr :: x %m -> y %m -> Type).
    (foreach (v :: x) (w :: y) -> gr v w -> Int) -> PolyGr x y gr

usePolyGr :: forall (x :: Type) (y :: Type) {m :: Matchability} (gr :: x %m -> y %m -> Type). PolyGr x y gr -> Int
usePolyGr _ = 0

-- Negative control: Reveal introduces a Given equality (r ~ r'), so outer
-- index metavariables from MkRelWithWitness remain untouchable under OutsideIn(X).
badGivenEq ::
  forall (a :: Type) (x :: Type) (y :: Type) (relH :: x -> y -> a -> Type).
  (foreach (r :: a) -> Inspect r) ->
  (foreach (v :: x) (w :: y) (r :: a) -> relH v w r -> Int) ->
  Int
badGivenEq insp h =
  usePolyGr (MkPolyGr (\v w (MkRelWithWitness r rh) ->
    case insp r of
      Reveal r' Refl -> h v w r' rh))

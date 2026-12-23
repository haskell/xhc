{-# LANGUAGE DependentTypes, GADTs, TypeFamilies, ExistentialQuantification, RankNTypes, ExplicitNamespaces #-}

-- Regression tests for strict-positivity soundness holes:
-- 1. Container constructors with theta constraints referencing active parameters.
-- 2. First-class existential types (ExistsTy) hiding a negative occurrence.
-- 3. Higher-kinded risky variable inside AppTy.
-- 4. Risky variable passed into a non-positive recursive TyConApp parameter.
-- 5. Existential variable equated to the recursive datatype and passed to AppTy.
module TotalityPositivityHolesFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:))
import GHC.Tuple (Unit)

-- 1. Container theta constraint hides negative occurrence of a.
data FunBox a where
  MkFunBox :: (b ~ (a -> Int)) => b -> FunBox a

data Loop = MkLoop (FunBox Loop)

-- 2. ExistsTy binds an existential b with negative occurrence b -> Int.
data ExistsLoop = MkExistsLoop (exists (b :: Type). (b :~: ExistsLoop, b -> Int))

-- 3. Higher-kinded existential c applied inside AppTy f (...).
data R (f :: Type -> Type) (a :: Type) where
  MkR :: f (c (c Unit)) -> R f (c Unit)

-- 4. Existential b passed into non-positive parameter of recursive Bad.
data Bad a where
  MkBad :: (a -> Int) -> Bad a
  MkRec :: (b :~: Bad a) -> Bad b -> Bad a

-- 5. Existential x equated to Evil p and passed into AppTy p x.
data Evil (p :: Type -> Type) where
  MkEvil :: (x :~: Evil p) -> p x -> Evil p

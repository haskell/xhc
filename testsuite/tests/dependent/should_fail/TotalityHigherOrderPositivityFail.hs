{-# LANGUAGE DependentTypes, GADTs, ExistentialQuantification, RankNTypes, NoListTuplePuns #-}

-- Negative strict-positivity regressions for higher-order containers and
-- container risky-variable propagation:
-- 1. Partially applied recursive TyCon in a contravariant container.
-- 2. Partially applied non-positive-parameter TyCon in a self-applying container.
-- 3. Partially applied recursive TyCon in a container with an internal equality field.
-- 4. Compound higher-kinded existential argument wrapped in a container.
-- 5. Existential variable in a constructor theta constraint passed to a container.
-- 6. Higher-kinded element inside a polymorphic List existential.
module TotalityHigherOrderPositivityFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:))
import Data.Typeable (Typeable)
import Data.Void (Void)
import GHC.List (List)
import GHC.Tuple (Unit)

-- 1. Contravariant higher-order container.
data NegCont (f :: Type -> Type) = MkNegCont (f Int -> Void)

data BadNegCont a = MkBadNegCont (NegCont BadNegCont)

-- 2. Self-applying higher-order container with contravariant recursive parameter.
data SelfApp (f :: Type -> Type) = MkSelfApp (f (f Int))

data BadSelfApp a
  = MkSelfNeg (a -> Void)
  | MkSelfRec (SelfApp BadSelfApp)

-- 3. Higher-order container equating an existential to a recursive application.
data ApplyEq (f :: Type -> Type) where
  MkApplyEq :: (x :~: f Int) -> f x -> ApplyEq f

data BadApplyEq a
  = MkApplyNeg (a -> Void)
  | MkApplyRec (ApplyEq BadApplyEq)

-- 4. Compound higher-kinded existential wrapped in a container.
data ApplyBox (f :: Type -> Type) (x :: Type) = MkApplyBox (f x)

data BadWrappedCompound (f :: Type -> Type) (a :: Type) where
  MkBadWrappedCompound :: ApplyBox f (c (c Unit)) -> BadWrappedCompound f (c Unit)

-- 5. Existential constrained by Typeable in theta passed into a container.
data ApplyRel (red :: a -> a -> Type) (xs :: List a) where
  MkApplyRel :: red x x -> ApplyRel red (x : xs)

data BadRiskyTheta (red :: a -> a -> Type) where
  MkBadRiskyTheta :: Typeable xs => ApplyRel red xs -> BadRiskyTheta red

-- 6. Existential List holding higher-kinded elements.
data ApplyHK (f :: (Type -> Type) -> Type) (xs :: List (Type -> Type)) where
  MkApplyHK :: f c -> ApplyHK f (c : cs)

data BadHigherKindList (f :: (Type -> Type) -> Type) where
  MkBadHigherKindList :: forall f (xs :: List (Type -> Type)). ApplyHK f xs -> BadHigherKindList f

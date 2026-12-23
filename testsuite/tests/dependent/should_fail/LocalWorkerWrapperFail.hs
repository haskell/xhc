{-# LANGUAGE DataKinds, DependentTypes, GADTs, ScopedTypeVariables, TypeOperators #-}
module LocalWorkerWrapperFail where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import LocalWorkerWrapperProv

-- bugWhere (S Z) evaluates to S Z at runtime, not Z.
badWhereClosed :: bugWhere (S Z) :~: Z
badWhereClosed = Refl

badWhereOpen :: forall (n :: Nat). Proxy n -> bugWhere (S n) :~: bugWhere n
badWhereOpen _ = Refl

badLetClosed :: bugLet (S Z) :~: Z
badLetClosed = Refl

badLetOpen :: forall (n :: Nat). Proxy n -> bugLet (S n) :~: bugLet n
badLetOpen _ = Refl

badDup :: forall (n :: Nat). Proxy n -> dupArg (S n) :~: dupArg n
badDup _ = Refl

badNonDec :: forall (n :: Nat). Proxy n -> nonDec (S n) :~: Z
badNonDec _ = Refl

badWithheld :: forall (n :: Nat). Proxy n -> szWithheld (S n) :~: S (szWithheld n)
badWithheld _ = Refl

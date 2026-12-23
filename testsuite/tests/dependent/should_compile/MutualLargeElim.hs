{-# LANGUAGE DataKinds, DependentTypes, GADTs, ListTuplePuns, ScopedTypeVariables, TypeOperators #-}
module MutualLargeElim where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import MutualLargeElimProv

cEvenTy :: forall (n :: Nat). Proxy n -> evenTy (S (S n)) :~: evenTy n
cEvenTy _ = Refl

cOddTy :: oddTy (S Z) :~: Int
cOddTy = Refl

cEvenWrap :: forall (n :: Nat). Proxy n -> evenWrap (S (S n)) :~: Maybe (Either Int (evenWrap n))
cEvenWrap _ = Refl

cThreeWay :: aTy (S (S (S Z))) :~: Maybe (Either Char (Int, Int))
cThreeWay = Refl

cAsym :: forall (n :: Nat). Proxy n -> evenStep (S n) :~: Either Bool (evenStep n)
cAsym _ = Refl

cIx :: forall (n :: Nat) (e :: EvenNat n). Proxy e -> evenIx (ES (OS e)) :~: Maybe (Either Bool (evenIx e))
cIx _ = Refl

cBox :: BoxE (S Z) -> BoxO Z
cBox (MkBoxE b) = b

cWrapE :: WrapE (S (S Z)) -> Maybe (WrapE Z)
cWrapE (MkWrapE m) = m

cStrict :: forall (n :: TagNat). Proxy n -> evenTag (TS True (TS False n)) :~: Maybe (Either Int (evenTag n))
cStrict _ = Refl

cCarried :: forall (n :: Nat) (a :: Type). Proxy n -> Proxy a -> evenC (S (S n)) a :~: evenC n (Int, Maybe a)
cCarried _ _ = Refl

-- evenWithheld reduces one step to Maybe (oddWithheld n), while oddWithheld stays opaque.
cWithheldStep :: forall (n :: Nat). Proxy n -> evenWithheld (S n) :~: Maybe (oddWithheld n)
cWithheldStep _ = Refl

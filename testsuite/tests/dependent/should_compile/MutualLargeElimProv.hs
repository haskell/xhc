{-# LANGUAGE DataKinds, DependentTypes, ExplicitNamespaces, GADTs, ListTuplePuns, ScopedTypeVariables, TypeOperators #-}
{-# OPTIONS_GHC -Wno-exported-body-uses-withheld #-}
module MutualLargeElimProv
  ( Nat(..)
  , evenTy(..), oddTy(..)
  , evenWrap(..), oddWrap(..)
  , aTy(..), bTy(..), cTy(..)
  , evenStep(..), oddStep(..)
  , EvenNat(..), OddNat(..)
  , evenIx(..), oddIx(..)
  , BoxE(..), BoxO(..), evenD(..), oddD(..)
  , WrapE(..), evenM(..), oddM(..)
  , TagNat(..), evenTag(..), oddTag(..)
  , evenC(..), oddC(..)
  , evenWithheld(..), oddWithheld
  ) where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

-- 1. Direct value-call mutual large eliminations.
evenTy :: Nat -> Type
evenTy Z     = Int
evenTy (S n) = oddTy n

oddTy :: Nat -> Type
oddTy Z     = Bool
oddTy (S n) = evenTy n

-- 2. Type-expression wrapped mutual large eliminations.
evenWrap :: Nat -> Type
evenWrap Z     = Int
evenWrap (S n) = Maybe (oddWrap n)

oddWrap :: Nat -> Type
oddWrap Z     = Bool
oddWrap (S n) = Either Int (evenWrap n)

-- 3. Three-way mutual large eliminations.
aTy :: Nat -> Type
aTy Z     = Int
aTy (S n) = Maybe (bTy n)

bTy :: Nat -> Type
bTy Z     = Bool
bTy (S n) = Either Char (cTy n)

cTy :: Nat -> Type
cTy Z     = type ()
cTy (S n) = type (Int, aTy n)

-- 4. Asymmetric 1-step decrease (proved terminating by mutual SCT).
evenStep :: Nat -> Type
evenStep Z     = Int
evenStep (S n) = oddStep n

oddStep :: Nat -> Type
oddStep n = Either Bool (evenStep n)

-- 5. Indexed GADT mutual large eliminations.
data EvenNat (n :: Nat) where
  EZ :: EvenNat Z
  ES :: OddNat n -> EvenNat (S n)

data OddNat (n :: Nat) where
  OS :: EvenNat n -> OddNat (S n)

evenIx :: forall (n :: Nat). EvenNat n -> Type
evenIx EZ     = Int
evenIx (ES o) = Maybe (oddIx o)

oddIx :: forall (n :: Nat). OddNat n -> Type
oddIx (OS e) = Either Bool (evenIx e)

-- 6. Mutual large eliminations mutual with datatypes.
type BoxE :: Nat -> Type
data BoxE n where
  MkBoxE :: evenD n -> BoxE n

type BoxO :: Nat -> Type
data BoxO n where
  MkBoxO :: oddD n -> BoxO n

evenD :: Nat -> Type
evenD Z     = Int
evenD (S n) = BoxO n

oddD :: Nat -> Type
oddD Z     = Bool
oddD (S n) = BoxE n

type WrapE :: Nat -> Type
data WrapE n where
  MkWrapE :: evenM n -> WrapE n

evenM :: Nat -> Type
evenM Z     = Int
evenM (S n) = Maybe (oddM n)

oddM :: Nat -> Type
oddM Z     = Bool
oddM (S n) = WrapE n

-- 7. Acyclic strict-field domain mutual large eliminations.
data TagNat = TZ | TS !Bool TagNat

evenTag :: TagNat -> Type
evenTag TZ       = Int
evenTag (TS _ n) = Maybe (oddTag n)

oddTag :: TagNat -> Type
oddTag TZ       = Bool
oddTag (TS _ n) = Either Int (evenTag n)

-- 8. Carried type parameter mutual large eliminations.
evenC :: Nat -> Type -> Type
evenC Z     a = a
evenC (S n) a = type (oddC n (Maybe a))

oddC :: Nat -> Type -> Type
oddC Z     a = type (Either Bool a)
oddC (S n) a = type (evenC n (Int, a))

-- 9. Withheld peer body control (evenWithheld exports equations, oddWithheld does not).
evenWithheld :: Nat -> Type
evenWithheld Z     = Int
evenWithheld (S n) = Maybe (oddWithheld n)

oddWithheld :: Nat -> Type
oddWithheld Z     = Bool
oddWithheld (S n) = Either Int (evenWithheld n)

-- Same-module open & closed proofs.
pEvenTy :: forall (n :: Nat). Proxy n -> evenTy (S (S n)) :~: evenTy n
pEvenTy _ = Refl

pEvenWrap :: forall (n :: Nat). Proxy n -> evenWrap (S (S n)) :~: Maybe (Either Int (evenWrap n))
pEvenWrap _ = Refl

pThreeWay :: aTy (S (S (S Z))) :~: Maybe (Either Char (Int, Int))
pThreeWay = Refl

pAsym :: forall (n :: Nat). Proxy n -> evenStep (S n) :~: Either Bool (evenStep n)
pAsym _ = Refl

pIx :: forall (n :: Nat) (e :: EvenNat n). Proxy e -> evenIx (ES (OS e)) :~: Maybe (Either Bool (evenIx e))
pIx _ = Refl

pBox :: forall (n :: Nat). Proxy n -> evenD (S n) :~: BoxO n
pBox _ = Refl

pWrapE :: forall (n :: Nat). Proxy n -> evenM (S (S n)) :~: Maybe (WrapE n)
pWrapE _ = Refl

pStrict :: forall (n :: TagNat). Proxy n -> evenTag (TS True (TS False n)) :~: Maybe (Either Int (evenTag n))
pStrict _ = Refl

pCarried :: forall (n :: Nat) (a :: Type). Proxy n -> Proxy a -> evenC (S (S n)) a :~: evenC n (Int, Maybe a)
pCarried _ _ = Refl

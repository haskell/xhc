{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
-- Regression test: local unwrappers whose types mention an imported algebraic
-- datatype (PSh) or a local synonym over an open family (EObj -> FObj) still
-- enter early batch B0 when no local family instance can fire on their
-- transitive references, so they reduce inside same-module type instances.
module UnShUnKleisliEarlyTable
  ( EObj
  , Kleisli(..)
  , unKleisli(..)
  , KleisliForgetF
  , Sh(..)
  , unSh(..)
  , SheafInclF
  , shCompSpec
  , checkShComp
  , checkSheafIncl
  , checkKleisliComp
  ) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))
import UnShUnKleisliEarlyTableLib

type EObj :: forall {obj}. Type -> obj -> obj
type EObj (t :: Type) (a :: obj) = FObj @obj @obj t a

data Kleisli (hom :: obj -> obj -> Type) (t :: Type) (a :: obj) (b :: obj)
  = MkKleisli (hom a (EObj t b))

unKleisli :: forall {obj} {hom :: obj -> obj -> Type} {t :: Type} {a :: obj} {b :: obj}.
             Kleisli hom t a b -> hom a (EObj t b)
unKleisli (MkKleisli m) = m

data KleisliForgetF (hom :: obj -> obj -> Type) (t :: Type)
type instance FObj (KleisliForgetF hom t) a = EObj t a
type instance FMap (KleisliForgetF hom t) (Kleisli hom t) hom a b k =
  CompMor hom (EObj t a) (EObj t (EObj t b)) (EObj t b)
    (MuComp hom t b)
    (FMap t hom hom a (EObj t b) (unKleisli k))
type instance CompMor (Kleisli hom t) a b c g f =
  MkKleisli
    (CompMor hom a (EObj t b) (EObj t c)
      (CompMor hom (EObj t b) (EObj t (EObj t c)) (EObj t c)
        (MuComp hom t c)
        (FMap t hom hom b (EObj t c) (unKleisli g)))
      (unKleisli f))

data Sh (homC :: objC -> objC -> Type) (p :: Type) (q :: Type) where
  MkSh :: forall {objC} {homC :: objC -> objC -> Type} {p :: Type} {q :: Type}.
          PSh homC p q -> Sh homC p q

unSh :: forall {objC} {homC :: objC -> objC -> Type} {p :: Type} {q :: Type}.
        Sh homC p q -> PSh homC p q
unSh (MkSh alpha) = alpha

type instance CompMor (Sh homC) p q r m2 m1 = MkSh (PShComp (unSh m2) (unSh m1))

data SheafInclF (homC :: objC -> objC -> Type)
type instance FObj (SheafInclF homC) p = p
type instance FMap (SheafInclF homC) (Sh homC) (PSh homC) p q m = unSh m

-- Stays in B1 because it mentions both CompMor and Sh.
shCompSpec :: forall {objC} {homC :: objC -> objC -> Type} {p :: Type} {q :: Type} {r :: Type}.
              foreach (g :: Sh homC q r) ->
              foreach (f :: Sh homC p q) ->
              Inspect (CompMor (Sh homC) p q r g f)
shCompSpec (MkSh b) (MkSh a) = Reveal (MkSh (PShComp b a)) Refl

instance HasComp (Sh homC) where
  compSpec = shCompSpec

checkShComp :: forall {objC} {homC :: objC -> objC -> Type} {p :: Type} {q :: Type} {r :: Type}
                      (b :: PSh homC q r) (a :: PSh homC p q).
               CompMor (Sh homC) p q r (MkSh b) (MkSh a) :~: MkSh (PShComp b a)
checkShComp = Refl

checkSheafIncl :: forall {objC} {homC :: objC -> objC -> Type} {p :: Type} {q :: Type}
                         (a :: PSh homC p q).
                  FMap (SheafInclF homC) (Sh homC) (PSh homC) p q (MkSh a) :~: a
checkSheafIncl = Refl

checkKleisliComp :: forall {obj} {hom :: obj -> obj -> Type} {t :: Type} {a :: obj} {b :: obj}
                           (k :: Kleisli hom t a b) (f :: hom a (EObj t b)).
                    (k ~ MkKleisli f) =>
                    FMap (KleisliForgetF hom t) (Kleisli hom t) hom a b k
                      :~: CompMor hom (EObj t a) (EObj t (EObj t b)) (EObj t b)
                            (MuComp hom t b)
                            (FMap t hom hom a (EObj t b) f)
checkKleisliComp = Refl

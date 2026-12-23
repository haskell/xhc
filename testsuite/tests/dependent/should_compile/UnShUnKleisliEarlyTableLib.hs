{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
module UnShUnKleisliEarlyTableLib
  ( FObj
  , FMap
  , MuComp
  , CompMor
  , Inspect(..)
  , HasComp(..)
  , PSh(..)
  ) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

type FObj :: forall objC objD. Type -> objC -> objD
type family FObj t a

type FMap :: forall {objC} {objD}.
             forall (t :: Type) (homC :: objC -> objC -> Type) (homD :: objD -> objD -> Type)
                    (a :: objC) (b :: objC) -> homC a b -> homD (FObj t a) (FObj t b)
type family FMap t homC homD a b m

type MuComp :: forall {obj}.
               forall (hom :: obj -> obj -> Type) (t :: Type) (a :: obj) ->
               hom (FObj @obj @obj t (FObj @obj @obj t a)) (FObj @obj @obj t a)
type family MuComp hom t a

type family CompMor (hom :: obj -> obj -> Type) (a :: obj) (b :: obj) (c :: obj)
                    (g :: hom b c) (f :: hom a b) :: hom a c

data Inspect (x :: a) where
  Reveal :: foreach (y :: a) -> (x :~: y) -> Inspect x

class HasComp (hom :: obj -> obj -> Type) where
  compSpec :: forall {a :: obj} {b :: obj} {c :: obj}.
              foreach (g :: hom b c) ->
              foreach (f :: hom a b) ->
              Inspect (CompMor hom a b c g f)

-- Algebraic datatype whose kind is family-free, while a constructor mentions
-- CompMor. Referencing PSh as a type constructor does not expose PShUseComp.
data PSh (homC :: objC -> objC -> Type) (p :: Type) (q :: Type) where
  PShId :: PSh homC p p
  PShComp :: PSh homC q r -> PSh homC p q -> PSh homC p r
  PShUseComp :: (CompMor homC a b c g f ~ h) => PSh homC p q

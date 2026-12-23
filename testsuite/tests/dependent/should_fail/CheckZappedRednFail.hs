{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-unused-matches #-}
module CheckZappedRednFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import Prelude (id (..))

newtype Hask a b = MkHask { runHask :: a -> b }

compHask :: forall a b c. Hask b c -> Hask a b -> Hask a c
compHask (MkHask g) (MkHask f) = MkHask (\x -> g (f x))

type family MorEq (hom :: Type -> Type -> Type) (a :: Type) (b :: Type) (f :: hom a b) (g :: hom a b) :: Type
type family CompMor (hom :: Type -> Type -> Type) (a :: Type) (b :: Type) (c :: Type) (g :: hom b c) (f :: hom a b) :: hom a c
type family IdMor (hom :: Type -> Type -> Type) (a :: Type) :: hom a a

type instance MorEq Hask a b f g = foreach (x :: a) -> runHask f x :~: runHask g x
type instance CompMor Hask a b c g f = compHask g f
type instance IdMor Hask a = 'MkHask id

data IsCatIso hom a b to from where
    MkIsCatIso ::
        forall {hom :: Type -> Type -> Type} {a :: Type} {b :: Type} {to :: hom a b} {from :: hom b a}.
        MorEq hom a a (CompMor hom a b a from to) (IdMor hom a) ->
        MorEq hom b b (CompMor hom b a b to from) (IdMor hom b) ->
        IsCatIso hom a b to from

data HaskCatIso a b where
    MkHaskCatIso ::
        foreach (to :: a -> b) ->
        foreach (from :: b -> a) ->
        IsCatIso Hask a b ('MkHask to) ('MkHask from) ->
        HaskCatIso a b

haskIsoRefl :: forall a. HaskCatIso a a
haskIsoRefl = MkHaskCatIso id id (MkIsCatIso (\_ -> Refl) (\_ -> Refl))

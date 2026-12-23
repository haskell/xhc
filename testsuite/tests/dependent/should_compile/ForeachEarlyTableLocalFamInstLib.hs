{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
module ForeachEarlyTableLocalFamInstLib
  ( Nat(..)
  , Inspect(..)
  , CompTag
  , WrapEq(..)
  , HasComp(..)
  ) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

data Nat = Z | S Nat

data Inspect (x :: a) where
  Reveal :: foreach (y :: a) -> (x :~: y) -> Inspect x

type family CompTag (hom :: obj -> obj -> Type) (a :: obj) (b :: obj) (c :: obj)
                    (g :: hom b c) (f :: hom a b) :: hom a c

-- Wrapper datatype whose constructor mentions CompTag indirectly (like Equalizer).
data WrapEq (hom :: obj -> obj -> Type) (a :: obj) (b :: obj) (c :: obj)
            (g :: hom b c) (f :: hom a b) (h :: hom a c) where
  MkWrapEq :: (CompTag hom a b c g f :~: h) -> WrapEq hom a b c g f h

class HasComp (hom :: obj -> obj -> Type) where
  compSpec :: forall {a :: obj} {b :: obj} {c :: obj}.
              foreach (g :: hom b c) ->
              foreach (f :: hom a b) ->
              Inspect (CompTag hom a b c g f)

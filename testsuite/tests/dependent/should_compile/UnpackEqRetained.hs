{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Werror=unusable-unpack-pragmas #-}
-- Refl exposes nominal evidence. Coercion exposes a Coercible dictionary.
module UnpackEqRetained where

import Data.Proxy (Proxy (Proxy))
import Data.Type.Coercion (Coercion (Coercion))
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

newtype EqWrap a b = EqWrap (a :~: b)

data Foo a b where
  MkFoo :: foreach (n :: Nat) -> !(a :~: b) -> Proxy n -> Foo a b

data FooExplicit a b where
  MkFooExplicit :: foreach (n :: Nat) -> {-# UNPACK #-} !(a :~: b) -> Proxy n -> FooExplicit a b

data Bar a b where
  MkBar :: foreach (n :: Nat) -> {-# UNPACK #-} !(Coercion a b) -> Proxy n -> Bar a b

data Baz a b where
  MkBaz :: foreach (n :: Nat) -> {-# UNPACK #-} !(EqWrap a b) -> Proxy n -> Baz a b

f :: Foo a b -> Int
f (MkFoo Z Refl Proxy)     = 0
f (MkFoo (S _) Refl Proxy) = 1

fExplicit :: FooExplicit a b -> Int
fExplicit (MkFooExplicit Z Refl Proxy)     = 0
fExplicit (MkFooExplicit (S _) Refl Proxy) = 1

g :: Bar a b -> Int
g (MkBar Z Coercion Proxy)     = 0
g (MkBar (S _) Coercion Proxy) = 1

h :: Baz a b -> Int
h (MkBaz Z (EqWrap Refl) Proxy)     = 0
h (MkBaz (S _) (EqWrap Refl) Proxy) = 1

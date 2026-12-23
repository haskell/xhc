{-# LANGUAGE DependentTypes, TypeFamilies #-}
module NativeRetainedFamilyProvider where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))

data family Envelope a
data instance Envelope Bool where
  Wrap :: foreach (b :: Bool) -> Envelope Bool

hold :: Bool -> Envelope Bool
hold b = Wrap b
{-# NOINLINE hold #-}

data family Parcel a
data instance Parcel Bool where
  Early :: forall (a :: Type). foreach (b :: Bool) -> Proxy a -> Parcel Bool
  Late :: foreach (b :: Bool) -> forall (a :: Type). Proxy a -> Parcel Bool
  Required :: foreach (b :: Bool) -> forall (a :: Type) -> Proxy a -> Parcel Bool

data family Evidence (n :: Bool)
data instance Evidence n where
  Equal :: foreach (b :: Bool) -> (n ~ b) => Evidence n

data Payload (a :: Type) (b :: Bool) = Payload (Proxy a) (Proxy b) {-# UNPACK #-} !Int
newtype Wrapped (a :: Type) (b :: Bool) = Wrapped (Payload a b)

data family Packed a
data instance Packed Bool where
  Before :: foreach (b :: Bool) -> {-# UNPACK #-} !(Wrapped Int b)
         -> forall (a :: Type). (a ~ Int) => a -> Packed Bool
  After :: foreach (b :: Bool) -> forall (a :: Type). (a ~ Int)
        => {-# UNPACK #-} !(Wrapped a b) -> Packed Bool
  Lazy :: foreach (b :: Bool) -> Wrapped Int b
       -> forall (a :: Type). (a ~ Int) => a -> Packed Bool

{-# NOINLINE observe #-}
observe :: Wrapped a b -> Int
observe (Wrapped (Payload Proxy Proxy n)) = n

{-# LANGUAGE DependentTypes #-}

module UnpackRetainedTelescopeProvider where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))

data Flag = Off | On

data Payload (a :: Type) (b :: Flag) = Payload (Proxy a) (Proxy b) {-# UNPACK #-} !Int
newtype Wrapped (a :: Type) (b :: Flag) = Wrapped (Payload a b)

data Before where
  Before :: foreach (b :: Flag)
         -> {-# UNPACK #-} !(Wrapped Int b)
         -> forall (a :: Type). (a ~ Int) => a -> Before

data After where
  After :: foreach (b :: Flag)
        -> forall (a :: Type). (a ~ Int) =>
           {-# UNPACK #-} !(Wrapped a b) -> After

{-# NOINLINE observe #-}
observe :: Wrapped a b -> Int
observe (Wrapped (Payload Proxy Proxy n)) = n

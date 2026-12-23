{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -O1 #-}
module NativeSourceTypeAppProv
  ( provId (..)
  , provTypeId (..)
  ) where

import Data.Kind (Type)

provId :: forall a. a -> a
provId x = x

{-# INLINABLE provTypeId #-}
provTypeId :: Type -> Type
provTypeId x = x

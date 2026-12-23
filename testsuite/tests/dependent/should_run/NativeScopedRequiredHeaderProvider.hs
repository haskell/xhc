{-# LANGUAGE AllowAmbiguousTypes, ClassMethodHeaders, FlexibleContexts #-}
module NativeScopedRequiredHeaderProvider where

import Data.Kind (Type)

data Key = On
data Label

class First (a :: Type) (b :: Type) where
  first b @a :: a -> Bool

class Last (a :: Type) (b :: Type) where
  last @a b :: a -> Bool

class First a Label => Super a

class First a Label => OtherSuper a

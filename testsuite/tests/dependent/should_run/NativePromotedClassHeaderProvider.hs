{-# LANGUAGE AllowAmbiguousTypes, ClassMethodHeaders #-}
{-# OPTIONS_GHC -fwrite-source-equations #-}
module NativePromotedClassHeaderProvider where

import Data.Kind (Type)

data Key = Off | On
data Label
data Other

class Pick (a :: Type) (b :: Type) where
  pick @b @a :: a -> Bool
  requiredFirst b @a :: a -> Bool
  requiredLast @a b :: a -> Bool

instance Pick Key Label where
  pick Off = False
  pick On = True
  requiredFirst Label Off = False
  requiredFirst Label On = True
  requiredLast Label Off = False
  requiredLast Label On = True

instance Pick Key Other where
  pick _ = False
  requiredFirst Other _ = False
  requiredLast Other _ = False

{-# LANGUAGE TypeFamilies, DataKinds, PolyKinds #-}

-- Without UnsaturatedTypeFamilies, an unsaturated family gets the arity
-- error of stock GHC, with no matchability names.
module NativeUnsaturatedFamilyNoExt where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))

type family Id a where
  Id a = a

type family Apply (f :: Type -> Type) (x :: Type) :: Type where
  Apply f x = f x

p :: Proxy (Apply Id Int)
p = Proxy

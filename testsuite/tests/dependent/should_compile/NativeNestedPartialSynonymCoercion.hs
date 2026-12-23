{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Werror=non-total -Werror=terminating-pragmas #-}

module NativeNestedPartialSynonymCoercion where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (U)

type Through (f :: Bool %U -> Bool) (g :: Bool %U -> Bool) (x :: Bool) = f (g x)

data Along (k :: Bool %U -> Bool)
type family Image (t :: Type) (f :: Bool %U -> Bool) :: Bool %U -> Bool
type instance Image (Along k) f = Through f k

-- The complete application reduces. Its two function heads differ.
-- See Note [EtaAppCo] in GHC.Core.Coercion.Opt.
{-# TOTAL transport #-}
transport :: forall (k :: Bool %U -> Bool) (l :: Bool %U -> Bool)
    (f :: Bool %U -> Bool) (i :: Bool) (j :: Bool).
    k (l j) :~: i -> Image (Along l) (Image (Along k) f) j :~: f i
transport proof = case proof of Refl -> Refl

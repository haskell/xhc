{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE EmptyCase #-}
module SubstTyInvalidNativeHead (OpBundle (..), useBundle) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (U)

data OpBundle (d :: Type) (c :: Type) (p :: (d %U -> c) -> Type) where
    MkOpBundle ::
        foreach (opFn :: d -> c) ->
        p opFn ->
        OpBundle d c p

data IsId (f :: Bool %U -> Bool) where
    MkIsId :: (foreach (b :: Bool) -> f b :~: b) -> IsId f

useBundle :: OpBundle Bool Bool IsId -> Bool
useBundle (MkOpBundle f (MkIsId law)) = case law True of
    Refl -> f True

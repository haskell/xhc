{-# LANGUAGE DependentTypes, MagicHash #-}
-- Typeable cannot represent a type application whose argument has an unlifted
-- kind such as Int# (Typeable :: forall (k :: Type). k -> Constraint).
-- GHC must report a clean missing instance instead of emitting ill-kinded
-- Typeable @Int# 0#.
module TypeableUnliftedKindFail where

import GHC.Exts (Int#)
import Type.Reflection (TypeRep, typeRep)

data ProxyInt (x :: Int#) = ProxyInt

r :: TypeRep (ProxyInt 0#)
r = typeRep

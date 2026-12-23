{-# LANGUAGE Modifiers, DataKinds, PolyKinds #-}

-- Proposal #370, item 11: a modifier of polymorphic kind is an error.
-- Nothing :: forall a. Maybe a and Proxy :: forall k. k -> Type have
-- polymorphic kinds. See NativeModifierKindVariable for a kind that only
-- mentions a kind variable in scope.
module NativeModifierPolymorphicKind where

import Data.Proxy (Proxy)

f :: Int %Nothing -> Bool
f _ = True

g :: Int %Proxy -> Bool
g _ = True
